import Combine
import CryptoKit
import Foundation
import Security
import WebKit

/// One in-memory store per app process, including replacement views after a reload.
/// Only WebKit's local storage export survives launch. Cookies, cached code and
/// service workers never get restored from the old writable website store.
@MainActor final class ACWebSession: ObservableObject {
    static let shared = ACWebSession(legacy: .default(),
        directory: FileManager.default.urls(for: .applicationSupportDirectory, in: .userDomainMask)[0],
        service: "aesthetic.computer.web")
    @Published private(set) var ready = false
    @Published private(set) var issue: String?
    private(set) var store: WKWebsiteDataStore
    private let legacy: WKWebsiteDataStore
    private let directory: URL
    private let query: [String: Any]
    private var opening = false
    private var saving = false
    private var changed = false
    private var slot: UInt8 = 0
    private var digest: SHA256.Digest?

    // Notify native code after a batch of writes. Never send a storage key
    // or value through the script message channel.
    static let changeScript = """
        (() => {
          if (location.origin !== 'https://aesthetic.computer') return;
          let timer;
          const save = () => {
            clearTimeout(timer);
            timer = null;
            window.webkit.messageHandlers.iOSApp.postMessage('{"type":"storage:changed"}');
          };
          const schedule = () => { timer ??= setTimeout(save, 250); };
          const flush = () => {
            clearTimeout(timer);
            timer = setTimeout(save, 0);
          };
          for (const name of ['setItem', 'removeItem', 'clear']) {
            const original = Storage.prototype[name];
            Storage.prototype[name] = function (...args) {
              const result = original.apply(this, args);
              if (this === localStorage) {
                if (name === 'setItem') schedule();
                else flush();
              }
              return result;
            };
          }
          addEventListener('storage', schedule);
          addEventListener('pagehide', save);
        })();
        """

    init(legacy: WKWebsiteDataStore, directory: URL, service: String) {
        self.legacy = legacy
        self.directory = directory
        query = [kSecClass as String: kSecClassGenericPassword,
                 kSecAttrService as String: service,
                 kSecAttrAccount as String: "local-storage-v1"]
        if #available(iOS 26, macOS 26, *) {
            store = .nonPersistent()
        } else {
            // Older WebKit has no export API. Do not strand existing local work.
            store = legacy
            ready = true
        }
    }

    private func file(_ slot: UInt8) -> URL {
        directory.appendingPathComponent("ac-web-\(slot).sealed")
    }

    private func ticket() throws -> Data? {
        var request = query
        request[kSecReturnData as String] = true
        var item: CFTypeRef?
        let status = SecItemCopyMatching(request as CFDictionary, &item)
        if status == errSecItemNotFound {
            guard ![0, 1].contains(where: { FileManager.default.fileExists(atPath: file($0).path) }) else {
                throw CocoaError(.fileReadCorruptFile)
            }
            // This marker lets an interrupted first export resume without
            // treating an inaccessible key as an empty profile.
            var entry = query
            entry[kSecAttrAccessible as String] = kSecAttrAccessibleWhenUnlocked
            entry[kSecValueData as String] = Data([0])
            try Self.check(SecItemAdd(entry as CFDictionary, nil))
            return nil
        }
        try Self.check(status)
        guard let data = item as? Data else { throw CocoaError(.fileReadCorruptFile) }
        if data == Data([0]) { return nil }
        guard data.count == 33, data[0] <= 1 else { throw CocoaError(.fileReadCorruptFile) }
        return data
    }

    private static func check(_ status: OSStatus) throws {
        guard status == errSecSuccess else { throw NSError(domain: NSOSStatusErrorDomain, code: Int(status)) }
    }

    private func commit(_ bytes: Data) throws {
        let nextDigest = SHA256.hash(data: bytes)
        guard digest != nextDigest else { return }
        // Commit the new file before switching the Keychain pointer. Each save
        // gets a new key so a copy from before sign-out cannot restore a login.
        let next = slot ^ 1
        let key = SymmetricKey(size: .bits256)
        guard let sealed = try AES.GCM.seal(bytes, using: key).combined else { throw CocoaError(.fileWriteUnknown) }
        #if os(iOS)
        try sealed.write(to: file(next), options: [.atomic, .completeFileProtection])
        #else
        try sealed.write(to: file(next), options: .atomic)
        #endif
        guard try Data(contentsOf: file(next)) == sealed else { throw CocoaError(.fileWriteUnknown) }
        let value = Data([next]) + key.withUnsafeBytes { Data($0) }
        let update = [kSecValueData as String: value]
        try Self.check(SecItemUpdate(query as CFDictionary, update as CFDictionary))
        let previous = file(slot)
        if (try? previous.resourceValues(forKeys: [.isRegularFileKey]))?.isRegularFile == true {
            try? FileManager.default.removeItem(at: previous)
        }
        slot = next
        digest = nextDigest
    }

    func prepare() async {
        guard #available(iOS 26, macOS 26, *), !ready, !opening else { return }
        opening = true
        defer { opening = false }
        do {
            try FileManager.default.createDirectory(at: directory, withIntermediateDirectories: true)
            let fresh = WKWebsiteDataStore.nonPersistent()
            if let record = try ticket() {
                slot = record[0]
                if FileManager.default.fileExists(atPath: file(slot).path) {
                    let box = try AES.GCM.SealedBox(combined: Data(contentsOf: file(slot)))
                    let bytes = try AES.GCM.open(box, using: SymmetricKey(data: record.dropFirst()))
                    try await fresh.restoreData(bytes)
                    digest = SHA256.hash(data: bytes)
                } else {
                    // Keychain items can outlive an uninstall. Never import
                    // untrusted legacy data a second time.
                    guard !FileManager.default.fileExists(atPath: file(slot ^ 1).path) else {
                        throw CocoaError(.fileReadCorruptFile)
                    }
                    try commit(await fresh.fetchData(of: [WKWebsiteDataTypeLocalStorage]))
                }
            } else {
                let bytes = try await legacy.fetchData(of: [WKWebsiteDataTypeLocalStorage])
                try await fresh.restoreData(bytes)
                try commit(bytes)
            }
            // A previous process may have stopped after committing the upgrade.
            await legacy.removeData(ofTypes: [WKWebsiteDataTypeLocalStorage, WKWebsiteDataTypeCookies,
                WKWebsiteDataTypeDiskCache, WKWebsiteDataTypeFetchCache, WKWebsiteDataTypeServiceWorkerRegistrations],
                modifiedSince: .distantPast)
            store = fresh
            issue = nil
            ready = true
        } catch {
            issue = "AC couldn’t open protected storage. Unlock this device and try again."
        }
    }

    func save() async {
        guard #available(iOS 26, macOS 26, *), ready else { return }
        changed = true
        guard !saving else { return }
        saving = true
        defer { saving = false }
        do {
            while changed {
                changed = false
                try commit(await store.fetchData(of: [WKWebsiteDataTypeLocalStorage]))
            }
            issue = nil
        } catch {
            issue = "AC couldn’t save the latest changes. Keep the app open and try again."
        }
    }
}
