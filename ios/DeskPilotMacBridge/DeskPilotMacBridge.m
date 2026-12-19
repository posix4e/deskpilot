#import <AppKit/AppKit.h>
#import <ColorSync/ColorSync.h>
#import <CoreGraphics/CoreGraphics.h>
#import <Foundation/Foundation.h>
#import <ServiceManagement/ServiceManagement.h>
#import <objc/runtime.h>

@interface DeskPilotMacBridge : NSObject
+ (NSString *)displayUUIDForID:(uint32_t)displayID;
+ (NSString *)displayNameForID:(uint32_t)displayID;
+ (NSDictionary *)runningApps;
+ (void)updateStatusItem:(NSDictionary *)info;
+ (NSString *)nextEventBlocking;
+ (NSDictionary *)loginItemStatus;
+ (NSDictionary *)setLoginItemEnabled:(BOOL)enabled;
+ (void)openLoginSettings;
+ (void)quitApp;
@end

static BOOL dp_is_main_catalyst_window(NSWindow *win) {
    if (!win) return NO;
    NSString *cls = NSStringFromClass(win.class);
    if ([cls containsString:@"StatusBar"] || [cls containsString:@"Menu"] || [cls containsString:@"Popover"]) {
        return NO;
    }
    return (win.styleMask & NSWindowStyleMaskClosable) != 0;
}

static void dp_swizzle_perform_close(Class winClass) {
    static NSMutableSet<NSString *> *swizzled = nil;
    static dispatch_once_t once;
    dispatch_once(&once, ^{ swizzled = [NSMutableSet set]; });
    NSString *name = NSStringFromClass(winClass);
    if (!name || [swizzled containsObject:name]) return;
    [swizzled addObject:name];

    SEL sel = @selector(performClose:);
    Method orig = class_getInstanceMethod(winClass, sel);
    if (!orig) return;
    IMP replacement = imp_implementationWithBlock(^(id selfObj, id sender) {
        (void)sender;
        if ([selfObj isKindOfClass:NSWindow.class]) {
            [(NSWindow *)selfObj orderOut:nil];
        }
    });
    method_setImplementation(orig, replacement);
}

@interface DeskPilotStatusController : NSObject
@property (nonatomic, strong) NSStatusItem *statusItem;
@property (nonatomic, strong) NSCondition *cond;
@property (nonatomic, strong) NSMutableArray<NSString *> *queue;
@property (nonatomic, weak) NSWindow *mainAppWindow;
@property (nonatomic, assign) BOOL configuredPolicy;
// The menu the cup opens: a status line, the Caffeine switch, the runners, then the window and Quit.
@property (nonatomic, strong) NSMenuItem *statusLine;
@property (nonatomic, strong) NSMenuItem *caffeineItem;
@property (nonatomic, strong) NSMenuItem *runnersLine;
@property (nonatomic, strong) NSMenuItem *runnersSeparator;
@property (nonatomic, strong) NSDate *lastPanelShown;
+ (instancetype)shared;
- (void)enqueueEvent:(NSString *)event;
- (NSString *)dequeueEventBlocking;
- (void)updateWithInfo:(NSDictionary *)info;
@end

@implementation DeskPilotStatusController

+ (instancetype)shared {
    static DeskPilotStatusController *inst = nil;
    static dispatch_once_t once;
    dispatch_once(&once, ^{
        inst = [[DeskPilotStatusController alloc] init];
    });
    return inst;
}

- (instancetype)init {
    self = [super init];
    if (self) {
        _cond = [[NSCondition alloc] init];
        _queue = [NSMutableArray array];
        NSNotificationCenter *ws = NSWorkspace.sharedWorkspace.notificationCenter;
        [ws addObserver:self selector:@selector(handleSystemWake:) name:NSWorkspaceDidWakeNotification object:nil];
        [ws addObserver:self selector:@selector(handleSystemWake:) name:NSWorkspaceScreensDidWakeNotification object:nil];
        NSNotificationCenter *nc = NSNotificationCenter.defaultCenter;
        [nc addObserver:self selector:@selector(handleDisplayChange:) name:NSApplicationDidChangeScreenParametersNotification object:nil];
        [nc addObserver:self selector:@selector(handleWindowUpdate:) name:NSWindowDidBecomeKeyNotification object:nil];
        [nc addObserver:self selector:@selector(handleWindowUpdate:) name:NSWindowDidExposeNotification object:nil];
    }
    return self;
}

- (void)handleSystemWake:(NSNotification *)note {
    (void)note;
    [self enqueueEvent:@"wake"];
}

- (void)handleDisplayChange:(NSNotification *)note {
    (void)note;
    [self enqueueEvent:@"refresh"];
}

- (void)handleWindowUpdate:(NSNotification *)note {
    NSWindow *w = [note.object isKindOfClass:NSWindow.class] ? (NSWindow *)note.object : nil;
    if (dp_is_main_catalyst_window(w)) {
        [self attachHideOnCloseToWindow:w];
        if ([note.name isEqualToString:NSWindowDidBecomeKeyNotification]) {
            [self notePanelShown];
        }
    }
}

// The panel came to the front: ask for fresh state, at most once every 20 s, since the answer
// costs several GitHub calls and a window becomes key every time it is clicked back into.
- (void)notePanelShown {
    NSDate *now = [NSDate date];
    if (self.lastPanelShown && [now timeIntervalSinceDate:self.lastPanelShown] < 20.0) return;
    self.lastPanelShown = now;
    [self enqueueEvent:@"panelShown"];
}

- (NSWindow *)resolveMainWindowOnMain {
    if (self.mainAppWindow && dp_is_main_catalyst_window(self.mainAppWindow)) {
        return self.mainAppWindow;
    }
    for (NSWindow *w in NSApp.windows) {
        if (dp_is_main_catalyst_window(w)) {
            [self attachHideOnCloseToWindow:w];
            return w;
        }
    }
    return nil;
}

- (void)attachHideOnCloseToWindow:(NSWindow *)win {
    if (!win) return;
    self.mainAppWindow = win;
    // Clicking the red close button (x) or pressing Cmd+W hides the panel into the
    // menu bar instead of destroying the Catalyst scene and terminating DeskPilot.
    dp_swizzle_perform_close(win.class);
    NSButton *closeBtn = [win standardWindowButton:NSWindowCloseButton];
    if (closeBtn) {
        closeBtn.target = self;
        closeBtn.action = @selector(hideMainWindow:);
    }
}

- (void)hideMainWindow:(id)sender {
    (void)sender;
    NSWindow *win = [self resolveMainWindowOnMain];
    if (win) {
        [win orderOut:nil];
    }
}

- (void)enqueueEvent:(NSString *)event {
    if (!event) return;
    [self.cond lock];
    [self.queue addObject:event];
    [self.cond signal];
    [self.cond unlock];
}

- (NSString *)dequeueEventBlocking {
    [self.cond lock];
    NSDate *until = [NSDate dateWithTimeIntervalSinceNow:30.0];
    while (self.queue.count == 0) {
        if (![self.cond waitUntilDate:until]) break;
    }
    NSString *ev = nil;
    if (self.queue.count > 0) {
        ev = self.queue.firstObject;
        [self.queue removeObjectAtIndex:0];
    }
    [self.cond unlock];
    return ev;
}

- (void)ensureStatusItemOnMain {
    if (!self.configuredPolicy) {
        self.configuredPolicy = YES;
        // Run as a menu-bar accessory so DeskPilot stays resident in the background
        // when its panel is closed.
        [NSApp setActivationPolicy:NSApplicationActivationPolicyAccessory];
        NSWindow *win = [self resolveMainWindowOnMain];
        if (win) {
            BOOL wantShow = [NSProcessInfo.processInfo.arguments containsObject:@"--show"];
            if (!wantShow) {
                [win orderOut:nil];
            } else {
                [NSApp activateIgnoringOtherApps:YES];
                [win makeKeyAndOrderFront:nil];
            }
        }
    } else {
        [self resolveMainWindowOnMain];
    }
    if (self.statusItem) return;
    NSStatusItem *item = [NSStatusBar.systemStatusBar statusItemWithLength:NSVariableStatusItemLength];
    // Any click opens the menu. Nothing changes until an item is chosen, so a stray click on the
    // cup can no longer switch keep-awake off on both Macs.
    NSMenu *menu = [[NSMenu alloc] initWithTitle:@"DeskPilot"];
    self.statusLine = [[NSMenuItem alloc] initWithTitle:@"DeskPilot" action:nil keyEquivalent:@""];
    [menu addItem:self.statusLine];
    self.caffeineItem = [self itemWithTitle:@"Caffeine" action:@selector(menuToggleCaffeine:)];
    [menu addItem:self.caffeineItem];
    self.runnersSeparator = [NSMenuItem separatorItem];
    [menu addItem:self.runnersSeparator];
    self.runnersLine = [[NSMenuItem alloc] initWithTitle:@"" action:nil keyEquivalent:@""];
    [menu addItem:self.runnersLine];
    self.runnersSeparator.hidden = YES;
    self.runnersLine.hidden = YES;
    [menu addItem:[NSMenuItem separatorItem]];
    [menu addItem:[self itemWithTitle:@"Open DeskPilot" action:@selector(menuOpenPanel:)]];
    [menu addItem:[self itemWithTitle:@"Refresh" action:@selector(menuRefresh:)]];
    [menu addItem:[NSMenuItem separatorItem]];
    [menu addItem:[self itemWithTitle:@"Quit DeskPilot" action:@selector(menuQuit:)]];
    item.menu = menu;
    self.statusItem = item;
}

- (NSMenuItem *)itemWithTitle:(NSString *)title action:(SEL)action {
    NSMenuItem *it = [[NSMenuItem alloc] initWithTitle:title action:action keyEquivalent:@""];
    it.target = self;
    return it;
}

- (void)menuToggleCaffeine:(id)sender {
    (void)sender;
    [self enqueueEvent:@"toggleCaffeine"];
}

- (void)menuOpenPanel:(id)sender {
    (void)sender;
    NSWindow *win = [self resolveMainWindowOnMain];
    if (win) {
        [NSApp activateIgnoringOtherApps:YES];
        [win makeKeyAndOrderFront:nil];
    }
}

- (void)menuRefresh:(id)sender {
    (void)sender;
    self.lastPanelShown = [NSDate date];
    [self enqueueEvent:@"panelShown"];
}

// Quit goes through the app's own quit, which restores a dimmed screen and releases the
// keep-awake assertion before the process ends.
- (void)menuQuit:(id)sender {
    (void)sender;
    [self enqueueEvent:@"quit"];
}

- (void)updateWithInfo:(NSDictionary *)info {
    BOOL awake = [info[@"awake"] boolValue];
    BOOL caffeineOn = [info[@"caffeineOn"] boolValue];
    NSInteger working = [info[@"working"] integerValue];
    NSInteger listening = [info[@"listening"] integerValue];
    NSInteger total = [info[@"total"] integerValue];
    NSString *title = [info[@"statusTitle"] isKindOfClass:NSString.class] ? info[@"statusTitle"] : @"DeskPilot";
    dispatch_async(dispatch_get_main_queue(), ^{
        [self ensureStatusItemOnMain];
        NSString *sym = awake ? @"cup.and.saucer.fill" : @"cup.and.saucer";
        NSImage *img = [NSImage imageWithSystemSymbolName:sym accessibilityDescription:@"DeskPilot"];
        img.template = YES;
        self.statusItem.button.image = img;
        self.statusItem.button.title = working > 0 ? [NSString stringWithFormat:@" %ld", (long)working] : @"";
        self.statusItem.button.imagePosition = NSImageLeading;
        NSString *runners = total > 0
            ? [NSString stringWithFormat:@"Runners: %ld of %ld listening · %ld on a job",
                                         (long)listening, (long)total, (long)working]
            : @"";
        self.statusLine.title = title;
        self.caffeineItem.state = caffeineOn ? NSControlStateValueOn : NSControlStateValueOff;
        self.runnersLine.title = runners;
        self.runnersLine.hidden = total <= 0;
        self.runnersSeparator.hidden = total <= 0;
        self.statusItem.button.toolTip = total > 0
            ? [NSString stringWithFormat:@"DeskPilot — %@. %@.", title, runners]
            : [NSString stringWithFormat:@"DeskPilot — %@.", title];
        [self.statusItem.button setAccessibilityLabel:[NSString stringWithFormat:@"DeskPilot — %@", title]];
    });
}

@end

@implementation DeskPilotMacBridge

+ (NSString *)displayUUIDForID:(uint32_t)displayID {
    CFUUIDRef uuid = CGDisplayCreateUUIDFromDisplayID((CGDirectDisplayID)displayID);
    if (!uuid) return nil;
    NSString *s = (__bridge_transfer NSString *)CFUUIDCreateString(kCFAllocatorDefault, uuid);
    CFRelease(uuid);
    return s;
}

+ (NSString *)displayNameForID:(uint32_t)displayID {
    for (NSScreen *screen in NSScreen.screens) {
        NSNumber *num = screen.deviceDescription[@"NSScreenNumber"];
        if (num && num.unsignedIntValue == displayID) {
            if (screen.localizedName.length > 0) return screen.localizedName;
        }
    }
    return nil;
}

+ (NSDictionary *)runningApps {
    BOOL codex = NO, claude = NO, dp = NO;
    for (NSRunningApplication *app in NSWorkspace.sharedWorkspace.runningApplications) {
        NSString *bid = app.bundleIdentifier ?: @"";
        if ([bid isEqualToString:@"com.openai.codex"] || [bid isEqualToString:@"com.openai.chat"]) codex = YES;
        if ([bid isEqualToString:@"com.anthropic.claudefordesktop"]) claude = YES;
        if ([bid isEqualToString:@"local.deskpilot.app"]) dp = YES;
    }
    return @{@"ok": @YES, @"codex": @(codex), @"claude": @(claude), @"deskpilot": @(dp)};
}

+ (void)updateStatusItem:(NSDictionary *)info {
    [[DeskPilotStatusController shared] updateWithInfo:[info isKindOfClass:NSDictionary.class] ? info : @{}];
}

+ (NSString *)nextEventBlocking {
    return [[DeskPilotStatusController shared] dequeueEventBlocking];
}

+ (NSDictionary *)loginItemStatus {
    if (@available(macOS 13.0, *)) {
        SMAppServiceStatus st = SMAppService.mainAppService.status;
        return @{
            @"ok": @YES,
            @"enabled": @(st == SMAppServiceStatusEnabled),
            @"needsApproval": @(st == SMAppServiceStatusRequiresApproval)
        };
    }
    return @{@"ok": @YES, @"enabled": @NO, @"needsApproval": @NO};
}

+ (NSDictionary *)setLoginItemEnabled:(BOOL)enabled {
    if (@available(macOS 13.0, *)) {
        SMAppService *svc = SMAppService.mainAppService;
        NSError *err = nil;
        BOOL ok = enabled ? [svc registerAndReturnError:&err] : [svc unregisterAndReturnError:&err];
        SMAppServiceStatus st = svc.status;
        NSMutableDictionary *r = [NSMutableDictionary dictionaryWithDictionary:@{
            @"ok": @(ok),
            @"enabled": @(st == SMAppServiceStatusEnabled),
            @"needsApproval": @(st == SMAppServiceStatusRequiresApproval)
        }];
        if (err) r[@"error"] = err.localizedDescription;
        return r;
    }
    return @{@"ok": @NO, @"enabled": @NO, @"needsApproval": @NO};
}

+ (void)openLoginSettings {
    if (@available(macOS 13.0, *)) {
        dispatch_async(dispatch_get_main_queue(), ^{
            [SMAppService openSystemSettingsLoginItems];
        });
    }
}

+ (void)quitApp {
    dispatch_async(dispatch_get_main_queue(), ^{
        [NSApp terminate:nil];
    });
}

@end
