#!/usr/bin/env bash
# install.sh — build, sign, and install Menu Band.app.
#
# Steps:
#   1. swift build -c release
#   2. Wrap binary in a proper .app bundle at ~/Applications/Menu Band.app
#   3. Sign with stable identity (Apple Developer ID if available, else
#      self-signed; configurable via SIGN_IDENTITY env)
#   4. Install + load LaunchAgent so Menu Band auto-starts at login
#
# Idempotent. Safe to re-run after edits.

set -euo pipefail

BOLD=$'\033[1m'
CYAN=$'\033[1;36m'
GREEN=$'\033[1;32m'
YELLOW=$'\033[1;33m'
RESET=$'\033[0m'

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
REPO_HOME="${HOME}"
LAUNCH_AGENTS="${REPO_HOME}/Library/LaunchAgents"
PLIST_PATH="${LAUNCH_AGENTS}/computer.aestheticcomputer.menuband.plist"
PLIST_TMPL="${SCRIPT_DIR}/computer.aestheticcomputer.menuband.plist.tmpl"
LAUNCHER_PLIST_PATH="${LAUNCH_AGENTS}/computer.aestheticcomputer.menubandlauncher.plist"
LAUNCHER_PLIST_TMPL="${SCRIPT_DIR}/computer.aestheticcomputer.menubandlauncher.plist.tmpl"
INFO_PLIST="${SCRIPT_DIR}/Info.plist"
INSTALLED_APP_DIR="${REPO_HOME}/Applications/Menu Band.app"
# Assemble and sign away from the live bundle. Replacing individual files in a
# running signed app invalidates executable pages that macOS has not faulted in
# yet (SIGKILL/CODESIGNING "Invalid Page"). A sibling staging directory keeps
# the final rename on the same filesystem and therefore atomic.
# Sweep staging dirs an earlier run left behind (a SIGKILL — the parity deploy,
# a hung codesign — skips the EXIT trap). Each one is a bundle with Menu Band's
# id sitting next to the real app, which is exactly what poisons TCC.
find "${REPO_HOME}/Applications" -maxdepth 1 -name '.menuband-install.*' -exec rm -rf {} + 2>/dev/null || true
STAGE_ROOT="$(mktemp -d "${REPO_HOME}/Applications/.menuband-install.XXXXXX")"
APP_DIR="${STAGE_ROOT}/Menu Band.app"
APP_BIN_DIR="${APP_DIR}/Contents/MacOS"
APP_BIN="${APP_BIN_DIR}/MenuBand"
APP_LAUNCHER_BIN="${APP_BIN_DIR}/MenuBandLauncher"
APP_RES="${APP_DIR}/Contents/Resources"

cleanup_stage() {
    rm -rf "${STAGE_ROOT}"
}
trap cleanup_stage EXIT INT TERM HUP

say() { printf "%s• %s%s\n" "$CYAN" "$1" "$RESET"; }
ok()  { printf "%s✓ %s%s\n" "$GREEN" "$1" "$RESET"; }
warn(){ printf "%s! %s%s\n" "$YELLOW" "$1" "$RESET"; }

# Apple's timestamp endpoint occasionally drops a signing request even when
# the identity and bundle are valid. Retry the network-dependent operation so
# one transient miss cannot leave a nested extension partially signed.
codesign_timestamped() {
    local attempt
    for attempt in 1 2 3; do
        if /usr/bin/codesign "$@" 2>&1; then
            return 0
        fi
        if (( attempt < 3 )); then
            warn "timestamped signing attempt ${attempt} failed — retrying"
            sleep 1
        fi
    done
    return 1
}

source "${SCRIPT_DIR}/../bin/build-lock.sh"
acquire_build_lock menuband

command -v swift >/dev/null 2>&1 || {
    echo "swift not found — install Xcode Command Line Tools first:"
    echo "    xcode-select --install"
    exit 1
}

# Choose signing identity. If SIGN_IDENTITY is set in env, use it. Otherwise
# look for a Developer ID Application or Mac App Distribution cert in the
# keychain. Falls back to a self-signed local identity.
SELF_SIGN_CN="MenuBand Self-Signed"

discover_identity() {
    local kc="${HOME}/Library/Keychains/login.keychain-db"
    if [[ -n "${SIGN_IDENTITY:-}" ]]; then
        echo "${SIGN_IDENTITY}"
        return
    fi
    # Prefer Apple-issued certs.
    for prefix in "Developer ID Application" "Apple Distribution" "3rd Party Mac Developer Application" "Mac Developer"; do
        local found
        found="$(security find-identity -v -p codesigning "${kc}" 2>/dev/null | awk -F\" -v p="${prefix}" '$0 ~ p {print $2; exit}')"
        if [[ -n "${found}" ]]; then
            echo "${found}"
            return
        fi
    done
    # Self-signed fallback.
    if security find-certificate -c "${SELF_SIGN_CN}" "${kc}" >/dev/null 2>&1; then
        echo "${SELF_SIGN_CN}"
        return
    fi
    echo ""
}

ensure_self_signed_identity() {
    local kc="${HOME}/Library/Keychains/login.keychain-db"
    if security find-certificate -c "${SELF_SIGN_CN}" "${kc}" >/dev/null 2>&1; then
        return 0
    fi
    say "creating self-signed code signing identity '${SELF_SIGN_CN}' (one-time)"
    local tmpdir
    tmpdir="$(mktemp -d)"
    cat > "${tmpdir}/openssl.cnf" <<EOF
[req]
distinguished_name = dn
prompt = no
[dn]
CN = ${SELF_SIGN_CN}
[v3_ext]
keyUsage = critical,digitalSignature
extendedKeyUsage = critical,codeSigning
basicConstraints = critical,CA:FALSE
EOF
    openssl req -x509 -newkey rsa:2048 -nodes -days 36500 \
        -keyout "${tmpdir}/key.pem" -out "${tmpdir}/cert.pem" \
        -config "${tmpdir}/openssl.cnf" -extensions v3_ext >/dev/null 2>&1 || {
        rm -rf "${tmpdir}"; warn "openssl req failed"; return 1; }
    local pwd="menuband-import-$$"
    openssl pkcs12 -export -macalg sha1 -keypbe PBE-SHA1-3DES -certpbe PBE-SHA1-3DES \
        -out "${tmpdir}/bundle.p12" -inkey "${tmpdir}/key.pem" -in "${tmpdir}/cert.pem" \
        -name "${SELF_SIGN_CN}" -passout "pass:${pwd}" >/dev/null 2>&1 || {
        rm -rf "${tmpdir}"; warn "pkcs12 export failed"; return 1; }
    security import "${tmpdir}/bundle.p12" -k "${kc}" -P "${pwd}" \
        -T /usr/bin/codesign -T /usr/bin/security >/dev/null 2>&1 || {
        rm -rf "${tmpdir}"; warn "keychain import failed"; return 1; }
    rm -rf "${tmpdir}"
    ok "self-signed identity created"
}

cd "${SCRIPT_DIR}"
# Build a universal binary so Intel Macs can launch the .app.
# Without this, an arm64-only build fails on Intel hardware with the
# cryptic "application can't be opened. -609" dialog (LaunchServices
# can't establish a connection to a binary it can't even load).
#
# We can't use `swift build --arch arm64 --arch x86_64` here because
# the multi-arch path requires a full Xcode toolchain (xcbuild + the
# Metal toolchain). On a CLT-only machine SwiftPM happily cross-
# compiles each slice via --triple, so we build each separately and
# lipo them together — works equally well with full Xcode or CLT.
ARM_TRIPLE="arm64-apple-macosx12.0"
X86_TRIPLE="x86_64-apple-macosx12.0"
SLICE_DIR="${SCRIPT_DIR}/.build/slices"
mkdir -p "${SLICE_DIR}"

# Build one slice and hand back a path that the NEXT slice cannot clobber.
#
# Xcode 27's SwiftPM (Swift 6.4, the .build/out/Products/Release layout)
# reports the SAME --show-bin-path for every --triple, so the second build
# overwrites the first in place and lipo is handed one file twice:
# "lipo: same architectures (x86_64) found". Copy each slice out under an
# arch-tagged name the moment it is built, and assert it really is the arch
# we asked for, so a toolchain that ignores --triple fails here and loudly
# rather than shipping a half-universal binary.
build_slice() {
    local triple="$1" arch="$2" product="$3"
    shift 3
    swift build -c release --triple "${triple}" "$@" >/dev/null
    local binpath
    binpath="$(swift build -c release --triple "${triple}" "$@" --show-bin-path)"
    local built="${binpath}/${product}"
    [[ -x "${built}" ]] || { echo "${product} ${arch} build missing at ${built}"; exit 1; }
    local out="${SLICE_DIR}/${product}-${arch}"
    cp -f "${built}" "${out}"
    local got
    got="$(lipo -archs "${out}" 2>/dev/null || echo "")"
    [[ "${got}" == *"${arch}"* ]] || {
        echo "${product} slice is '${got}', expected ${arch} — toolchain ignored --triple ${triple}"
        exit 1
    }
    printf '%s' "${out}"
}

if [[ -n "${MENUBAND_PREBUILT_DIR:-}" ]]; then
    # A compute Mac can supply its SwiftPM products when this seat lacks
    # build headroom. Signing and the atomic installation still happen here.
    PRODUCTS_DIR="${MENUBAND_PREBUILT_DIR}"
    BUILT="${PRODUCTS_DIR}/MenuBand"
    BUILT_LAUNCHER="${PRODUCTS_DIR}/MenuBandLauncher"
    for product in "${BUILT}" "${BUILT_LAUNCHER}"; do
        [[ -x "${product}" ]] || { echo "Missing prebuilt executable: ${product}" >&2; exit 1; }
        [[ "$(lipo -archs "${product}")" == *"$(uname -m)"* ]] || {
            echo "Prebuilt executable cannot run on $(uname -m): ${product}" >&2; exit 1;
        }
    done
    [[ -d "${PRODUCTS_DIR}/MenuBand_MenuBand.bundle" ]] || {
        echo "Missing prebuilt MenuBand resource bundle" >&2; exit 1;
    }
    ok "using prebuilt products (no local compile): ${PRODUCTS_DIR}"
else
say "building MenuBand arm64 slice"
ARM_BIN="$(build_slice "${ARM_TRIPLE}" arm64 MenuBand)"

if [[ "${MENUBAND_LOCAL:-}" == "1" ]]; then
# MENUBAND_LOCAL=1: this Mac only. Skips the Intel slice, which halves the
# compile. Never ship the result: it fails on Intel Macs with -609.
PRODUCTS_DIR="$(swift build -c release --triple "${ARM_TRIPLE}" --show-bin-path)"
BUILT="${ARM_BIN}"
say "building MenuBandLauncher arm64 slice"
BUILT_LAUNCHER="$(build_slice "${ARM_TRIPLE}" arm64 MenuBandLauncher --target MenuBandLauncher)"
warn "local build: arm64 only, not for release"
else
say "building MenuBand x86_64 slice (Intel Macs)"
X86_BIN="$(build_slice "${X86_TRIPLE}" x86_64 MenuBand)"

# Where SwiftPM actually leaves the build products. ARM_BIN/X86_BIN are
# arch-tagged COPIES (see build_slice), so their dirname is the slice
# staging dir, not the products dir the resource bundle lives in.
PRODUCTS_DIR="$(swift build -c release --triple "${ARM_TRIPLE}" --show-bin-path)"

say "lipo'ing slices into universal binary"
BUILT="${SCRIPT_DIR}/.build/universal/MenuBand"
mkdir -p "$(dirname "${BUILT}")"
lipo -create -output "${BUILT}" "${ARM_BIN}" "${X86_BIN}"
ARCHS="$(lipo -archs "${BUILT}" 2>/dev/null || echo "")"
if [[ "${ARCHS}" != *"arm64"* ]] || [[ "${ARCHS}" != *"x86_64"* ]]; then
    warn "binary is not universal (got: ${ARCHS}) — Intel Macs will fail with -609"
    exit 1
fi
ok "built universal (${ARCHS}): ${BUILT}"

# MenuBandLauncher — same two-slice + lipo dance for the tiny helper
# that relaunches Menu Band when the double-tap right-⌘ gesture fires
# while the main process isn't running.
say "building MenuBandLauncher arm64 slice"
ARM_LAUNCHER="$(build_slice "${ARM_TRIPLE}" arm64 MenuBandLauncher --target MenuBandLauncher)"

say "building MenuBandLauncher x86_64 slice (Intel Macs)"
X86_LAUNCHER="$(build_slice "${X86_TRIPLE}" x86_64 MenuBandLauncher --target MenuBandLauncher)"

say "lipo'ing launcher slices"
BUILT_LAUNCHER="${SCRIPT_DIR}/.build/universal/MenuBandLauncher"
lipo -create -output "${BUILT_LAUNCHER}" "${ARM_LAUNCHER}" "${X86_LAUNCHER}"
ok "built universal launcher: ${BUILT_LAUNCHER}"
fi
fi

# NOTE: we deliberately do NOT unload the launch agents here. A launchctl
# unload/load (or bootout/bootstrap) cycle re-registers the background item,
# which makes macOS re-fire the "App Background Activity — can run in the
# background" notification on every install. We build and sign a sibling bundle,
# atomically exchange it below, then restart via `launchctl kickstart -k` without
# re-registering. The old running process keeps its untouched inode until it is
# terminated, so it can never observe half-installed or newly-signed pages.
say "leaving launch agents registered (atomic bundle swap later — no macOS nag)"

say "installing app bundle → ${APP_DIR}"
mkdir -p "${APP_BIN_DIR}" "${APP_RES}"
cp "${BUILT}" "${APP_BIN}"
chmod +x "${APP_BIN}"
cp "${BUILT_LAUNCHER}" "${APP_LAUNCHER_BIN}"
chmod +x "${APP_LAUNCHER_BIN}"
# Strip DWARF off the launcher too, same rationale as the main binary.
strip -S "${APP_LAUNCHER_BIN}"
# Strip DWARF debug symbols from the shipped binary. Without this the
# release binary embeds every source file's absolute path under
# /Users/<dev>/aesthetic-computer/slab/menuband/Sources/... — harmless
# at runtime but a privacy leak in shipped DMGs and a tripwire for the
# verify-bundle.sh /Users/... scan. `-S` removes debug symbols only and
# leaves regular symbols intact for crash report symbolication.
strip -S "${APP_BIN}"
cp "${INFO_PLIST}" "${APP_DIR}/Contents/Info.plist"
# Stamp the git revision this build came from, so the running app can tell
# when it has fallen behind the served main (RevisionChecker → orange branch
# mark on the chip). Skipped silently outside a git checkout.
# A worker-built binary can come from a different revision than this checkout.
# Resolve and validate the supplied provenance before replacing the live app.
BUILD_REVISION="${MENUBAND_PREBUILT_REVISION:-HEAD}"
if [[ -n "${MENUBAND_PREBUILT_REVISION:-}" ]]; then
    [[ -n "${MENUBAND_PREBUILT_DIR:-}" ]] || { echo "A prebuilt revision requires MENUBAND_PREBUILT_DIR" >&2; exit 1; }
    git -C "${SCRIPT_DIR}" rev-parse --verify "${BUILD_REVISION}^{commit}" >/dev/null || exit 1
fi
if GIT_COMMIT="$(git -C "${SCRIPT_DIR}" rev-parse --verify "${BUILD_REVISION}^{commit}" 2>/dev/null)"; then
    GIT_COUNT="$(git -C "${SCRIPT_DIR}" rev-list --count "${GIT_COMMIT}" 2>/dev/null || echo 0)"
    GIT_BRANCH="$(git -C "${SCRIPT_DIR}" rev-parse --abbrev-ref HEAD 2>/dev/null || echo unknown)"
    for kv in "MBGitCommit string ${GIT_COMMIT}" "MBGitCommitCount integer ${GIT_COUNT}" "MBGitBranch string ${GIT_BRANCH}"; do
        set -- ${kv}
        /usr/libexec/PlistBuddy -c "Delete :$1" "${APP_DIR}/Contents/Info.plist" >/dev/null 2>&1 || true
        /usr/libexec/PlistBuddy -c "Add :$1 $2 $3" "${APP_DIR}/Contents/Info.plist"
    done
    # The repo's git dir (the main one, even from a worktree), so the app can
    # fetch main and offer to update itself (MenuBandUpdater). Quoted apart
    # from the loop above: a home path can hold spaces.
    if GIT_COMMON="$(git -C "${SCRIPT_DIR}" rev-parse --path-format=absolute --git-common-dir 2>/dev/null)"; then
        /usr/libexec/PlistBuddy -c "Delete :MBSourceGitDir" "${APP_DIR}/Contents/Info.plist" >/dev/null 2>&1 || true
        /usr/libexec/PlistBuddy -c "Add :MBSourceGitDir string ${GIT_COMMON}" "${APP_DIR}/Contents/Info.plist"
    fi
    say "stamped revision ${GIT_COMMIT:0:10} (#${GIT_COUNT}, ${GIT_BRANCH})"
fi
if [[ -f "${SCRIPT_DIR}/AppIcon.icns" ]]; then
    cp "${SCRIPT_DIR}/AppIcon.icns" "${APP_RES}/AppIcon.icns"
fi
# Copy the SwiftPM-generated module resource bundle so files
# accessed via `Bundle.module.url(forResource:)` resolve at
# runtime. SwiftPM emits a `MenuBand_MenuBand.bundle` next to
# the binary; without this the verovio toolkit / sheet harness
# never load (Bundle.module returns nil) and SheetMusicView
# silently shows an empty WKWebView.
# Resources are arch-independent — pull from the arm64 build dir
# (BUILT is the lipo'd universal binary which has no sibling
# resource bundle of its own).
PKG_BUNDLE_NAME="MenuBand_MenuBand.bundle"
PKG_BUNDLE_SRC="${PRODUCTS_DIR}/${PKG_BUNDLE_NAME}"
# Xcode 27's SwiftPM emits a REAL bundle (resources under
# Contents/Resources/); older toolchains emitted a flat directory. Flatten
# from whichever level actually holds the files, so the copy below lands
# abc-*.aiff and friends directly in the app's Resources either way.
if [[ -d "${PKG_BUNDLE_SRC}/Contents/Resources" ]]; then
    PKG_BUNDLE_SRC="${PKG_BUNDLE_SRC}/Contents/Resources"
fi
if [[ -d "${PKG_BUNDLE_SRC}" ]]; then
    # FLATTEN the SwiftPM resource bundle's contents directly into
    # Contents/Resources. The app reads them via Bundle.appResources →
    # Bundle.main (see MASBundleShim.swift), so they live in a codesign-sealable
    # location. We deliberately do NOT keep the nested .bundle: Swift 6.3's
    # generated accessor resolves it at `Bundle.main.bundleURL` = the .app ROOT,
    # and anything at the bundle root fails `codesign --strict` ("unsealed
    # contents present in the bundle root") and breaks notarization.
    rm -rf "${APP_DIR}/${PKG_BUNDLE_NAME}" "${APP_RES}/${PKG_BUNDLE_NAME}"
    cp -R "${PKG_BUNDLE_SRC}/." "${APP_RES}/"
fi

# AC grand piano sample bank (` then 1). Copied from fedac/native's piano
# anchors — the exact files AC OS plays — into Resources/acpiano/ so there is
# one source of truth and no 14 MB second copy in git. MenuBandACPianoVoice
# looks here first; a `swift run` dev build reads the repo path directly.
PIANO_BANK_SRC="${SCRIPT_DIR}/../../fedac/native/samples/piano"
if [[ -d "${PIANO_BANK_SRC}" ]]; then
    rm -rf "${APP_RES:?}/acpiano"
    mkdir -p "${APP_RES}/acpiano"
    cp "${PIANO_BANK_SRC}"/*.raw "${APP_RES}/acpiano/"
else
    warn "AC piano bank missing at ${PIANO_BANK_SRC} — \`1 will be silent"
fi

# Menu Band Juke is linked into this process and reads assets from the app's
# signed Resources/Assets directory. Copying source assets explicitly avoids
# SwiftPM's generated accessor and its embedded local build path.
JUKE_ASSETS_SRC="${SCRIPT_DIR}/../../juke-wizard/Sources/JukeWizard/Assets"
# Public mirror: the Juke package ships in Vendor/ (see Package.swift).
if [[ ! -d "${JUKE_ASSETS_SRC}" ]]; then
    JUKE_ASSETS_SRC="${SCRIPT_DIR}/Vendor/juke-wizard/Sources/JukeWizard/Assets"
fi
if [[ -d "${JUKE_ASSETS_SRC}" ]]; then
    rm -rf "${APP_RES:?}/Assets"
    cp -R "${JUKE_ASSETS_SRC}" "${APP_RES}/Assets"
else
    warn "Menu Band Juke assets missing at ${JUKE_ASSETS_SRC}"
fi

# --- Apple Help book ---
# Bundle the MenuBand.help book into Contents/Resources so the About
# window's "Manual" link (NSApp.showHelp) opens it in Help Viewer. Info.plist
# registers it via CFBundleHelpBookFolder / CFBundleHelpBookName. Signed
# inner-to-outer below (like the launcher/QuickLook appex).
HELP_SRC="${SCRIPT_DIR}/Help/MenuBand.help"
HELP_DST="${APP_RES}/MenuBand.help"
if [[ -d "${HELP_SRC}" ]]; then
    rm -rf "${HELP_DST}"
    cp -R "${HELP_SRC}" "${HELP_DST}"
    # Build the full-text search index so Help Viewer's search field works.
    # HPDBookIndexPath (search.helpindex) is relative to Contents/Resources.
    if command -v hiutil >/dev/null 2>&1; then
        if hiutil -Caf "${HELP_DST}/Contents/Resources/search.helpindex" \
             "${HELP_DST}/Contents/Resources/en.lproj" >/dev/null 2>&1; then
            ok "indexed help book"
        else
            warn "hiutil index failed — help search disabled (book still opens)"
        fi
    fi
fi

# --- QuickLook preview extension (optional; needs Xcode + xcodegen) ---
# Build ScorePreview.appex and embed it under Contents/PlugIns so ⌘-Space
# renders the animated graphic score. Signed below (inner-to-outer) and thus
# covered by the notarized outer seal. Skipped gracefully on CLT-only machines.
QL_DIR="${SCRIPT_DIR}/quicklook"
if [[ -n "${MENUBAND_PREBUILT_DIR:-}" ]]; then
    if [[ -d "${INSTALLED_APP_DIR}/Contents/PlugIns" ]]; then
        cp -R "${INSTALLED_APP_DIR}/Contents/PlugIns" "${APP_DIR}/Contents/"
        ok "preserved installed QuickLook extensions (no local compile)"
    fi
elif [[ -d "${QL_DIR}" ]] && command -v xcodegen >/dev/null 2>&1 && xcodebuild -version >/dev/null 2>&1; then
    say "building QuickLook extension"
    if ( cd "${QL_DIR}" \
         && xcodegen generate >/dev/null 2>&1 \
         && xcodebuild -project MenuBandQuickLook.xcodeproj -scheme MenuBandQuickLook \
              -configuration Release -derivedDataPath .build build \
              CODE_SIGNING_ALLOWED=NO >/dev/null 2>&1 ); then
        QL_PLUGINS="${QL_DIR}/.build/Build/Products/Release/MenuBandQuickLook.app/Contents/PlugIns"
        if [[ -d "${QL_PLUGINS}/ScorePreview.appex" ]]; then
            mkdir -p "${APP_DIR}/Contents/PlugIns"
            for ax in ScorePreview.appex ScoreThumbnail.appex; do
                if [[ -d "${QL_PLUGINS}/${ax}" ]]; then
                    rm -rf "${APP_DIR}/Contents/PlugIns/${ax}"
                    cp -R "${QL_PLUGINS}/${ax}" "${APP_DIR}/Contents/PlugIns/"
                    ok "embedded ${ax}"
                fi
            done
        else
            warn "QuickLook build produced no appex — skipping"
        fi
    else
        warn "QuickLook extension build failed — skipping (app still installs)"
    fi
else
    say "skipping QuickLook extension (needs Xcode + xcodegen)"
fi

# Sign with the best available identity.
SIGN_ID="$(discover_identity)"
if [[ -z "${SIGN_ID}" ]]; then
    ensure_self_signed_identity
    SIGN_ID="${SELF_SIGN_CN}"
fi
# Strip any custom-icon detritus before signing. The IconTinter writes an
# `Icon\r` file with a resource fork to give the bundle an accent-colored
# Finder icon at runtime; that resource fork makes codesign refuse the
# bundle ("resource fork, Finder information, or similar detritus not
# allowed"), silently leaving an ad-hoc signature behind.
rm -f "${APP_DIR}/Icon"$'\r'
xattr -cr "${APP_DIR}" 2>/dev/null || true

say "signing with: ${SIGN_ID}"
# --options runtime + --entitlements + --timestamp are all required for
# Apple's notary service to accept the bundle. Without them notarytool
# rejects with "The signature does not include a secure timestamp" or
# "The executable does not have the hardened runtime enabled."
ENTITLEMENTS="${SCRIPT_DIR}/MenuBand.entitlements"
# Sign INNER-TO-OUTER. The nested MenuBandLauncher must be signed FIRST,
# with its OWN distinct identifier, then the outer bundle sealed around
# it. Two reasons:
#   1. The launcher gets identifier computer.aestheticcomputer.menubandlauncher
#      (not the bundle's) so TCC tracks it independently — otherwise macOS
#      merges both binaries into one Accessibility entry and silently
#      revokes it on every rebuild when the bundle hash changes.
#   2. Order matters for the seal. The old flow signed the bundle with
#      --deep (which stamped the bundle identifier onto the launcher and
#      recorded THAT hash in the outer signature), then re-signed the
#      launcher with its own identifier — changing the launcher's hash and
#      leaving the outer seal pointing at a now-stale nested signature.
#      `codesign --verify --deep --strict` then reported "nested code is
#      modified or invalid" and the bundle would FAIL notarization /
#      Gatekeeper. Signing the launcher first, then the outer bundle
#      WITHOUT --deep (the launcher is already signed, so there's no
#      unsigned nested code to recurse into), seals the final launcher
#      hash correctly.
# The whole chain is one function so a failure can be retried with a
# different identity (see the ad-hoc fallback below) without duplicating
# the order.
sign_chain() {
    local id="$1"
    # An ad-hoc signature ("-") cannot carry a secure timestamp.
    local ts=(--timestamp)
    [[ "${id}" == "-" ]] && ts=()
    if ! codesign_timestamped --force --sign "${id}" \
        --identifier computer.aestheticcomputer.menubandlauncher \
        --options runtime \
        --entitlements "${ENTITLEMENTS}" \
        ${ts[@]+"${ts[@]}"} \
        "${APP_LAUNCHER_BIN}" 2>&1; then
        warn "launcher sign failed"
        return 1
    fi
    # Sign the embedded QuickLook extensions (if present) BEFORE the outer
    # bundle, each with its own identifier + hardened runtime, so the outer
    # seal covers a stable nested signature (same inner-to-outer rule as the
    # launcher above).
    local qlax QL_AX
    for qlax in ScorePreview ScoreThumbnail; do
        QL_AX="${APP_DIR}/Contents/PlugIns/${qlax}.appex"
        if [[ -d "${QL_AX}" ]]; then
            if ! codesign_timestamped --force --sign "${id}" \
                --identifier "computer.aestheticcomputer.menuband.quicklook.${qlax}" \
                --options runtime \
                ${ts[@]+"${ts[@]}"} \
                "${QL_AX}" 2>&1; then
                warn "QuickLook ${qlax} sign failed"
                return 1
            fi
        fi
    done
    # Sign the Help book (a resource bundle — no executable, so no hardened
    # runtime) before the outer seal, so --deep --strict verify covers a
    # stable nested signature.
    local HELP_BUNDLE="${APP_DIR}/Contents/Resources/MenuBand.help"
    if [[ -d "${HELP_BUNDLE}" ]]; then
        if ! codesign_timestamped --force --sign "${id}" \
            --identifier computer.aestheticcomputer.menuband.help \
            ${ts[@]+"${ts[@]}"} \
            "${HELP_BUNDLE}" 2>&1; then
            warn "help book sign failed"
            return 1
        fi
    fi
    if ! codesign_timestamped --force --sign "${id}" \
        --identifier computer.aestheticcomputer.menuband \
        --options runtime \
        --entitlements "${ENTITLEMENTS}" \
        ${ts[@]+"${ts[@]}"} \
        "${APP_DIR}" 2>&1; then
        warn "codesign failed — bundle is not signed with hardened runtime"
        return 1
    fi
}

if ! sign_chain "${SIGN_ID}"; then
    # errSecInternalComponent here means the login keychain holding the
    # Developer ID private key is locked — the normal state of a headless
    # ssh session on a lid-down Mac. Aborting is WORSE than an ad-hoc
    # bundle: it strands the fresh build in the stage while the old process
    # keeps running, and the hand-rolled swap that follows tends to restart
    # the app before the new bundle lands (blueberry, 2026-09-20: the stale
    # image whistled a payload the new code would have sung). Fall back to
    # ad-hoc so the swap + kickstart below still run, in the right order.
    # Ad-hoc changes the cdhash every build, so the TCC grants (Accessibility,
    # Input Monitoring) will need re-granting — never ship this bundle.
    if [[ "${SIGN_ID}" != "-" && ( -n "${SSH_CONNECTION:-}" || "${MENUBAND_ADHOC_FALLBACK:-0}" == "1" ) ]]; then
        warn "signing with '${SIGN_ID}' failed (locked keychain in a headless session?)"
        warn "falling back to an AD-HOC signature — local install only, do not package or ship"
        SIGN_ID="-"
        sign_chain "${SIGN_ID}" || { warn "ad-hoc signing failed too"; exit 1; }
    else
        warn "unlock the login keychain (security unlock-keychain ~/Library/Keychains/login.keychain-db)"
        warn "or re-run with MENUBAND_ADHOC_FALLBACK=1 to install an ad-hoc signed bundle"
        exit 1
    fi
fi
ok "signed"

if ! /usr/bin/codesign --verify --deep --strict --verbose=2 "${APP_DIR}" 2>&1; then
    warn "deep signature verification failed — refusing to replace the installed app"
    exit 1
fi
ok "deep signature verified"

# Verify the signed bundle BEFORE launchctl load. IconTinter.swift calls
# NSWorkspace.setIcon(forFile:) on the bundle path at startup, which
# writes a com.apple.FinderInfo xattr + Icon\r resource fork onto the
# .app — that's a known cosmetic detritus that fails codesign --strict
# but is harmless to users (Apple's notarytool already accepted the
# bundle). If we verify after launch, the strict check fails on a
# bundle we just signed cleanly. Verifying here catches the problems
# that actually matter (missing resource bundle, /Users/... runtime
# leaks) on a still-pristine signed tree.
say "verifying bundle is self-contained (no /Users/<dev>/... runtime deps)"
if "${SCRIPT_DIR}/bin/verify-bundle.sh" "${APP_DIR}"; then
    ok "bundle verification passed"
else
    warn "bundle verification failed — DO NOT package or ship this build"
    exit 1
fi

say "writing launchd plists → ${PLIST_PATH}, ${LAUNCHER_PLIST_PATH}"
mkdir -p "${LAUNCH_AGENTS}"
sed "s|@HOME@|${REPO_HOME}|g" "${PLIST_TMPL}" > "${PLIST_PATH}"
# @LAUNCHER_BIN@ is templated because the launcher also ships standalone
# (install-launcher.sh) for machines running the Xcode/App-Store fork, whose
# target excludes this helper. Here it's the embedded copy.
sed -e "s|@HOME@|${REPO_HOME}|g" \
    -e "s|@LAUNCHER_BIN@|${INSTALLED_APP_DIR}/Contents/MacOS/MenuBandLauncher|g" \
    "${LAUNCHER_PLIST_TMPL}" > "${LAUNCHER_PLIST_PATH}"
ok "plists written"

# Who is running the OLD image right now — checked again after the restart
# (see the stale-image guard below).
PRE_SWAP_PIDS="$(pgrep -x MenuBand | tr '\n' ' ' || true)"

say "atomically replacing installed bundle → ${INSTALLED_APP_DIR}"
BACKUP_APP_DIR="${REPO_HOME}/Applications/.Menu Band.app.previous-install"
rm -rf "${BACKUP_APP_DIR}"
if [[ -d "${INSTALLED_APP_DIR}" ]]; then
    mv "${INSTALLED_APP_DIR}" "${BACKUP_APP_DIR}"
fi
if ! mv "${APP_DIR}" "${INSTALLED_APP_DIR}"; then
    warn "bundle swap failed — restoring previous install"
    if [[ -d "${BACKUP_APP_DIR}" ]]; then
        mv "${BACKUP_APP_DIR}" "${INSTALLED_APP_DIR}"
    fi
    exit 1
fi
rm -rf "${BACKUP_APP_DIR}"
APP_DIR="${INSTALLED_APP_DIR}"
APP_BIN_DIR="${APP_DIR}/Contents/MacOS"
APP_BIN="${APP_BIN_DIR}/MenuBand"
APP_LAUNCHER_BIN="${APP_BIN_DIR}/MenuBandLauncher"
APP_RES="${APP_DIR}/Contents/Resources"
ok "installed bundle swapped atomically"

say "(re)starting launch agents after atomic swap (kickstart, not load — avoids the macOS background nag)"
_uid="$(id -u)"
for _svc in "computer.aestheticcomputer.menuband|${PLIST_PATH}" \
            "computer.aestheticcomputer.menubandlauncher|${LAUNCHER_PLIST_PATH}"; do
    _label="${_svc%%|*}"; _plist="${_svc#*|}"
    if launchctl print "gui/${_uid}/${_label}" >/dev/null 2>&1; then
        launchctl kickstart -k "gui/${_uid}/${_label}"       # restart in place, no re-register
    else
        launchctl bootstrap "gui/${_uid}" "${_plist}" 2>/dev/null || launchctl load "${_plist}"
    fi
done
sleep 1

# Stale-image guard. macOS keeps a running app's executable mapped after the
# bundle under it is swapped, so a Menu Band that survives the swap — one
# launchd did not own (a LaunchServices `open`), or one the KeepAlive agent
# respawned a beat before the swap landed — keeps running the OLD code while
# `pgrep -fl` swears it is the new binary, and the agent then flaps every 5 s
# as "duplicate instance". Any pre-swap survivor is terminated so the agent's
# next spawn is the build we just installed. (blueberry, 2026-09-20: process
# image UUID matched the morning's build, not the bundle on disk.)
for _pid in ${PRE_SWAP_PIDS}; do
    if kill -0 "${_pid}" 2>/dev/null; then
        warn "MenuBand pid ${_pid} survived the swap (still running the previous image) — terminating it"
        kill "${_pid}" 2>/dev/null || true
    fi
done

# Replacing a signed executable in place occasionally leaves launchd's cached
# lightweight-code-requirement (LWCR) tied to the previous signature. The job
# stays registered but exits 78 before the program starts. Keep the quiet
# kickstart path above; only refresh registration when the service is not
# actually running after that restart.
ensure_service_running() {
    local label="$1" plist="$2" log="$3" attempt=0
    while (( attempt < 10 )); do
        if launchctl print "gui/${_uid}/${label}" 2>/dev/null | grep -q 'state = running'; then
            ok "${label} is running"
            return 0
        fi
        sleep 0.2
        attempt=$((attempt + 1))
    done

    warn "${label} retained a stale launch record — refreshing it once"
    launchctl bootout "gui/${_uid}/${label}" 2>/dev/null || true
    launchctl bootstrap "gui/${_uid}" "${plist}" 2>/dev/null || launchctl load "${plist}"
    launchctl kickstart -k "gui/${_uid}/${label}" 2>/dev/null || true
    attempt=0
    while (( attempt < 20 )); do
        if launchctl print "gui/${_uid}/${label}" 2>/dev/null | grep -q 'state = running'; then
            ok "${label} is running"
            return 0
        fi
        sleep 0.2
        attempt=$((attempt + 1))
    done
    warn "${label} is registered but not running — check ${log}"
    return 1
}

ensure_service_running computer.aestheticcomputer.menuband "${PLIST_PATH}" /tmp/menuband.err
ensure_service_running computer.aestheticcomputer.menubandlauncher "${LAUNCHER_PLIST_PATH}" /tmp/menubandlauncher.err

printf "\n%sdone.%s\n" "${BOLD}" "${RESET}"
echo "  bundle:       ${APP_DIR}"
echo "  binary:       ${APP_BIN}"
echo "  plist:        ${PLIST_PATH}"
echo "  signed by:    $([[ "${SIGN_ID}" == "-" ]] && echo "AD-HOC (local install only)" || echo "${SIGN_ID}")"
echo "  stdout:       /tmp/menuband.out"
echo "  stderr:       /tmp/menuband.err"
echo
echo "  rebuild+reload after edits:  ./install.sh"
echo "  override signing identity:   SIGN_IDENTITY=\"...\" ./install.sh"
echo "  tail logs:                   tail -f /tmp/menuband.err"
