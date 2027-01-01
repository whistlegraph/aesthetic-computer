// AC's Chromium window. CEF creates the accelerated NSView and owns its
// message pump. No off-screen pixel copies, remote debugging or JS bridge.
#import <AppKit/AppKit.h>
#include <atomic>
#include "include/cef_application_mac.h"
#include "include/cef_sandbox_mac.h"
#include "include/wrapper/cef_library_loader.h"
#include "include/capi/cef_app_capi.h"
#include "include/capi/cef_client_capi.h"

namespace {
// Every callback object owns one CEF interface as its first member.
template <typename T> struct Handler {
    T api{};
    std::atomic<int> refs{1};
    Handler() {
        api.base.size = sizeof(T);
        api.base.add_ref = [](cef_base_ref_counted_t* p) { ++reinterpret_cast<Handler*>(p)->refs; };
        api.base.release = [](cef_base_ref_counted_t* p) {
            auto* h = reinterpret_cast<Handler*>(p);
            if (--h->refs) return 0;
            delete h;
            return 1;
        };
        api.base.has_one_ref = [](cef_base_ref_counted_t* p) -> int { return reinterpret_cast<Handler*>(p)->refs == 1; };
        api.base.has_at_least_one_ref = [](cef_base_ref_counted_t* p) -> int { return reinterpret_cast<Handler*>(p)->refs > 0; };
    }
};
template <typename T> void releaseAPI(T* value) { value->base.release(&value->base); }
static cef_browser_t* browser;
static bool test;
static NSWindow* window;
static NSURL* target;

void closePage() {
    if (!browser) return;
    auto* host = browser->get_host(browser);
    host->close_browser(host, 0);
    releaseAPI(host);
}

cef_life_span_handler_t* life(cef_client_t*) {
    auto* h = &(new Handler<cef_life_span_handler_t>)->api;
    h->on_before_popup = [](cef_life_span_handler_t*, cef_browser_t*, cef_frame_t*, int,
        const cef_string_t*, const cef_string_t*, cef_window_open_disposition_t, int,
        const cef_popup_features_t*, cef_window_info_t*, cef_client_t**, cef_browser_settings_t*,
        cef_dictionary_value_t**, int*) { return 1; };
    h->on_before_close = [](cef_life_span_handler_t*, cef_browser_t*) {
        if (browser) releaseAPI(browser);
        browser = nullptr;
        cef_quit_message_loop();
    };
    return h;
}

cef_display_handler_t* display(cef_client_t*) {
    auto* h = &(new Handler<cef_display_handler_t>)->api;
    h->on_title_change = [](cef_display_handler_t*, cef_browser_t*, const cef_string_t* text) {
        if (!test || !text) return;
        NSString* title = [NSString stringWithCharacters:(const unichar*)text->str length:text->length];
        if ([title isEqualToString:@"AC · Bowl complete"]) closePage();
    };
    return h;
}

struct String {
    cef_string_t value{};
    explicit String(NSString* string) {
        const char* utf8 = string.UTF8String;
        cef_string_utf8_to_utf16(utf8, strlen(utf8), &value);
    }
    ~String() { cef_string_utf16_clear(&value); }
};

bool loadCEF(CefScopedLibraryLoader& loader, bool helper) {
    if (!(helper ? loader.LoadInHelper() : loader.LoadInMain())) return false;
    const char* hash = cef_api_hash(CEF_API_VERSION, 0);
    return hash && strcmp(hash, CEF_API_HASH_PLATFORM) == 0;
}
}

@interface ACChromiumApplication : NSApplication <CefAppProtocol>
@property(nonatomic, getter=isHandlingSendEvent) BOOL handlingSendEvent;
@end
@implementation ACChromiumApplication
- (void)sendEvent:(NSEvent*)event {
    CefScopedSendingEvent sending;
    [super sendEvent:event];
}
- (void)terminate:(id)sender { closePage(); }
- (void)reload:(id)sender { if (browser) browser->reload(browser); }
@end

@interface ACWindowDelegate : NSObject <NSWindowDelegate>
@end
@implementation ACWindowDelegate
- (void)windowWillClose:(NSNotification*)notification {
    // The window is retained through shutdown. Detach its NSView now so CEF
    // can destroy the browser and invoke on_before_close.
    window.contentView = nil;
}
- (BOOL)windowShouldClose:(NSWindow*)sender {
    if (!browser) return YES;
    auto* host = browser->get_host(browser);
    BOOL ready = host->try_close_browser(host);
    releaseAPI(host);
    return ready;
}
@end

static void openPage(ACWindowDelegate* delegate) {
    NSRect screen = NSScreen.mainScreen.visibleFrame;
    BOOL small = test && [NSProcessInfo.processInfo.environment[@"AC_BOWL_SMALL"] isEqualToString:@"1"];
    NSRect bounds = NSMakeRect(0, 0, MIN(small ? 480 : 1408, screen.size.width),
                               MIN(small ? 300 : 881, screen.size.height - 36));
    window = [[NSWindow alloc] initWithContentRect:bounds styleMask:NSWindowStyleMaskTitled |
        NSWindowStyleMaskClosable | NSWindowStyleMaskMiniaturizable | NSWindowStyleMaskResizable
        backing:NSBackingStoreBuffered defer:NO];
    window.releasedWhenClosed = NO;
    window.delegate = delegate;
    window.title = @"Aesthetic.Computer · Chromium";
    if (small) [window setFrameTopLeftPoint:NSMakePoint(NSMaxX(screen) - bounds.size.width, NSMaxY(screen))];
    else [window center];

    NSMenu* menu = [[NSMenu alloc] initWithTitle:@"AC"];
    [menu addItemWithTitle:@"Reload" action:@selector(reload:) keyEquivalent:@"r"];
    [menu addItemWithTitle:@"Close" action:@selector(performClose:) keyEquivalent:@"w"];
    [menu addItemWithTitle:@"Quit AC Chromium" action:@selector(terminate:) keyEquivalent:@"q"];
    NSMenu* bar = [[NSMenu alloc] initWithTitle:@"AC"];
    [bar addItem:[NSMenuItem new]];
    [bar setSubmenu:menu forItem:bar.itemArray.firstObject];
    NSApp.mainMenu = bar;
    if (small) [window orderFront:nil];
    else {
        [window makeKeyAndOrderFront:nil];
        [NSApp activateIgnoringOtherApps:YES];
    }

    cef_window_info_t info{};
    info.size = sizeof(info);
    info.runtime_style = CEF_RUNTIME_STYLE_ALLOY;
    info.parent_view = (__bridge void*)window.contentView;
    info.bounds = {0, 0, (int)bounds.size.width, (int)bounds.size.height};
    auto* client = &(new Handler<cef_client_t>)->api;
    client->get_life_span_handler = life;
    client->get_display_handler = display;
    cef_browser_settings_t options{};
    options.size = sizeof(options);
    String address(target.absoluteString);
    // Creation takes the client's initial reference. Releasing it here would
    // drop the focus and lifecycle callbacks while the browser is still alive.
    browser = cef_browser_host_create_browser_sync(&info, client, &address.value, &options, nullptr, nullptr);
    if (!browser) { cef_quit_message_loop(); return; }
    auto* host = browser->get_host(browser);
    NSView* view = (__bridge NSView*)host->get_window_handle(host);
    view.autoresizingMask = NSViewWidthSizable | NSViewHeightSizable;
    [window makeFirstResponder:view];
    host->set_focus(host, 1);
    releaseAPI(host);
}

static bool acceptPage(NSString* address) {
    target = [NSURL URLWithString:address];
    if (!target || target.user || target.password || target.query || target.fragment || address.length > 8192) return false;
    if ([address hasPrefix:@"https://aesthetic.computer/"] && [target.host isEqualToString:@"aesthetic.computer"]) return true;
    NSUUID* token = [[NSUUID alloc] initWithUUIDString:target.lastPathComponent];
    NSString* expected = [NSString stringWithFormat:@"http://127.0.0.1:%@/%@/", target.port, token.UUIDString];
    test = token && target.port.intValue >= 1024 && target.port.intValue <= 65535 && [address isEqualToString:expected];
    return test;
}

int main(int argc, char** argv) {
    cef_main_args_t args{argc, argv};
#ifdef AC_CEF_HELPER
    // Initialize the real Chromium sandbox before loading the framework.
    CefScopedSandboxContext sandbox;
    if (!sandbox.Initialize(argc, argv)) return 2;
    CefScopedLibraryLoader loader;
    if (!loadCEF(loader, true)) return 3;
    return cef_execute_process(&args, nullptr, nullptr);
#else
    @autoreleasepool {
        if ((argc != 2 && argc != 3) || !acceptPage([NSString stringWithUTF8String:argv[1]])) return 2;
        if (argc == 3 && (!test || strcmp(argv[2], "--ac-test-60hz") != 0)) return 2;
        CefScopedLibraryLoader loader;
        if (!loadCEF(loader, false)) return 3;
        [ACChromiumApplication sharedApplication];
        [NSApp setActivationPolicy:NSApplicationActivationPolicyRegular];
        NSURL* support = [NSFileManager.defaultManager URLsForDirectory:NSApplicationSupportDirectory
                                                              inDomains:NSUserDomainMask].firstObject;
        NSString* directory = argc == 3 ? @"chromium-60-test" : test ? @"chromium-test" : @"chromium";
        NSURL* root = [[support URLByAppendingPathComponent:@"Aesthetic Computer/Runtimes"] URLByAppendingPathComponent:directory];
        cef_settings_t settings{};
        settings.size = sizeof(settings);
        settings.command_line_args_disabled = 1;
        {
            String profile(root.path);
            // This app is nested inside AC. CEF's default "outer bundle"
            // lookup would search AC's own Frameworks for Chromium helpers.
            NSBundle* app = NSBundle.mainBundle;
            NSString* frameworks = app.privateFrameworksPath;
            String bundle(app.bundlePath);
            String cef([frameworks stringByAppendingPathComponent:@"Chromium Embedded Framework.framework"]);
            String helper([frameworks stringByAppendingPathComponent:@"ACChromium Helper.app/Contents/MacOS/ACChromium Helper"]);
            settings.main_bundle_path = bundle.value;
            settings.framework_dir_path = cef.value;
            settings.browser_subprocess_path = helper.value;
            settings.root_cache_path = profile.value;
            settings.cache_path = profile.value;
            if (!cef_initialize(&args, &settings, nullptr, nullptr)) return 4;
        }
        __attribute__((objc_precise_lifetime)) ACWindowDelegate* delegate = [ACWindowDelegate new];
        dispatch_async(dispatch_get_main_queue(), ^{ openPage(delegate); });
        cef_run_message_loop();
        window.delegate = nil;
        window = nil;
        cef_shutdown();
        return 0;
    }
#endif
}
