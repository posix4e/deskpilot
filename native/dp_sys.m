#import <Foundation/Foundation.h>
#import <TargetConditionals.h>
#import <CommonCrypto/CommonDigest.h>
#import <arpa/inet.h>
#import <dlfcn.h>
#import <errno.h>
#import <fcntl.h>
#import <netdb.h>
#import <signal.h>
#import <spawn.h>
#import <stdlib.h>
#import <string.h>
#import <sys/file.h>
#import <sys/stat.h>
#import <sys/sysctl.h>
#import <sys/wait.h>
#import <time.h>
#import <unistd.h>
#import "dp_sys.h"

#if TARGET_OS_OSX
#import <AppKit/AppKit.h>
#import <ColorSync/ColorSync.h>
#import <CoreGraphics/CoreGraphics.h>
#import <IOKit/IOKitLib.h>
#import <IOKit/ps/IOPSKeys.h>
#import <IOKit/ps/IOPowerSources.h>
#import <IOKit/pwr_mgt/IOPMLib.h>
#import <ServiceManagement/ServiceManagement.h>
#elif TARGET_OS_MACCATALYST
#import <CoreGraphics/CoreGraphics.h>
#import <IOKit/IOKitLib.h>
#import <IOKit/ps/IOPSKeys.h>
#import <IOKit/ps/IOPowerSources.h>
#import <IOKit/pwr_mgt/IOPMLib.h>
#import <ServiceManagement/ServiceManagement.h>
#endif

extern char **environ;

// MARK: - POSIX Watchdog & Bounded Stdin

void dp_sys_alarm(uint32_t seconds) {
    alarm(seconds);
}

char *dp_sys_read_stdin_bounded(size_t max_bytes, size_t *out_len, int *out_too_large) {
    if (out_len) *out_len = 0;
    if (out_too_large) *out_too_large = 0;
    size_t cap = 4096;
    size_t len = 0;
    char *buf = (char *)malloc(cap);
    if (!buf) return NULL;
    char tmp[4096];
    for (;;) {
        ssize_t n = read(STDIN_FILENO, tmp, sizeof(tmp));
        if (n < 0) {
            if (errno == EINTR) continue;
            free(buf);
            return NULL;
        }
        if (n == 0) break;
        if (len + (size_t)n > max_bytes) {
            if (out_too_large) *out_too_large = 1;
            free(buf);
            return NULL;
        }
        if (len + (size_t)n + 1 > cap) {
            size_t next = cap * 2;
            while (next < len + (size_t)n + 1) next *= 2;
            char *nb = (char *)realloc(buf, next);
            if (!nb) { free(buf); return NULL; }
            buf = nb;
            cap = next;
        }
        memcpy(buf + len, tmp, (size_t)n);
        len += (size_t)n;
    }
    buf[len] = '\0';
    if (out_len) *out_len = len;
    return buf;
}

// MARK: - JSON & Hex Helpers

static char *dp_json_reply(NSDictionary *dict) {
    NSError *err = nil;
    NSData *data = [NSJSONSerialization dataWithJSONObject:dict ?: @{} options:0 error:&err];
    if (!data) {
        return strdup("{\"ok\":false,\"error\":\"json encode failed\"}");
    }
    char *out = (char *)malloc(data.length + 1);
    if (!out) return NULL;
    memcpy(out, data.bytes, data.length);
    out[data.length] = '\0';
    return out;
}

static NSString *dp_str(NSDictionary *d, NSString *k) {
    id v = d[k];
    return [v isKindOfClass:NSString.class] ? (NSString *)v : nil;
}

static NSNumber *dp_num(NSDictionary *d, NSString *k) {
    id v = d[k];
    return [v isKindOfClass:NSNumber.class] ? (NSNumber *)v : nil;
}

static NSString *dp_hex_of_data(NSData *data) {
    const uint8_t *b = (const uint8_t *)data.bytes;
    NSMutableString *s = [NSMutableString stringWithCapacity:data.length * 2];
    for (NSUInteger i = 0; i < data.length; i++) {
        [s appendFormat:@"%02x", b[i]];
    }
    return s;
}

static NSData *dp_data_of_hex(NSString *hex) {
    if (!hex || (hex.length % 2) != 0) return nil;
    NSUInteger n = hex.length / 2;
    NSMutableData *out = [NSMutableData dataWithLength:n];
    uint8_t *dst = (uint8_t *)out.mutableBytes;
    const char *src = hex.UTF8String;
    if (!src) return nil;
    for (NSUInteger i = 0; i < n; i++) {
        unsigned int byteVal = 0;
        if (sscanf(src + i * 2, "%2x", &byteVal) != 1) return nil;
        dst[i] = (uint8_t)byteVal;
    }
    return out;
}

#if TARGET_OS_OSX || TARGET_OS_MACCATALYST

// MARK: - Mac Catalyst AppKit Plugin Bridge Lookup

#if TARGET_OS_MACCATALYST
static Class dp_mac_bridge_class(void) {
    static Class cls = Nil;
    static dispatch_once_t once;
    dispatch_once(&once, ^{
        cls = NSClassFromString(@"DeskPilotMacBridge");
        if (!cls) {
            NSString *plugins = NSBundle.mainBundle.builtInPlugInsPath;
            if (plugins) {
                NSString *bundlePath = [plugins stringByAppendingPathComponent:@"DeskPilotMacBridge.bundle"];
                NSBundle *bundle = [NSBundle bundleWithPath:bundlePath];
                if (bundle && [bundle load]) {
                    cls = bundle.principalClass ?: NSClassFromString(@"DeskPilotMacBridge");
                }
            }
        }
    });
    return cls;
}
#endif

static NSString *dp_display_uuid(CGDirectDisplayID displayID) {
#if TARGET_OS_OSX
    CFUUIDRef uuid = CGDisplayCreateUUIDFromDisplayID(displayID);
    if (!uuid) return nil;
    NSString *str = (__bridge_transfer NSString *)CFUUIDCreateString(kCFAllocatorDefault, uuid);
    CFRelease(uuid);
    return str;
#else
    Class bridge = dp_mac_bridge_class();
    SEL sel = NSSelectorFromString(@"displayUUIDForID:");
    if (bridge && [bridge respondsToSelector:sel]) {
        NSString *(*fn)(id, SEL, uint32_t) = (NSString *(*)(id, SEL, uint32_t))[bridge methodForSelector:sel];
        return fn(bridge, sel, (uint32_t)displayID);
    }
    return nil;
#endif
}

static NSString *dp_display_name(CGDirectDisplayID displayID) {
#if TARGET_OS_OSX
    for (NSScreen *screen in NSScreen.screens) {
        NSNumber *num = screen.deviceDescription[@"NSScreenNumber"];
        if (num && num.unsignedIntValue == displayID) {
            if (screen.localizedName.length > 0) return screen.localizedName;
        }
    }
#else
    Class bridge = dp_mac_bridge_class();
    SEL sel = NSSelectorFromString(@"displayNameForID:");
    if (bridge && [bridge respondsToSelector:sel]) {
        NSString *(*fn)(id, SEL, uint32_t) = (NSString *(*)(id, SEL, uint32_t))[bridge methodForSelector:sel];
        NSString *n = fn(bridge, sel, (uint32_t)displayID);
        if (n.length > 0) return n;
    }
#endif
    return [NSString stringWithFormat:@"External display (%zu × %zu)",
            CGDisplayPixelsWide(displayID), CGDisplayPixelsHigh(displayID)];
}

// MARK: - DisplayServices Brightness (dlopen)

typedef int32_t (*dp_get_brightness_fn)(uint32_t, float *);
typedef int32_t (*dp_set_brightness_fn)(uint32_t, float);

static void dp_load_brightness_syms(dp_get_brightness_fn *outGet, dp_set_brightness_fn *outSet) {
    static dp_get_brightness_fn sGet = NULL;
    static dp_set_brightness_fn sSet = NULL;
    static dispatch_once_t once;
    dispatch_once(&once, ^{
        void *h = dlopen("/System/Library/PrivateFrameworks/DisplayServices.framework/DisplayServices",
                         RTLD_LAZY | RTLD_LOCAL);
        if (h) {
            sGet = (dp_get_brightness_fn)dlsym(h, "DisplayServicesGetBrightness");
            sSet = (dp_set_brightness_fn)dlsym(h, "DisplayServicesSetBrightness");
        }
    });
    if (outGet) *outGet = sGet;
    if (outSet) *outSet = sSet;
}

static NSNumber *dp_get_brightness_milli(CGDirectDisplayID displayID) {
    dp_get_brightness_fn getFn = NULL;
    dp_load_brightness_syms(&getFn, NULL);
    if (!getFn) return nil;
    float v = 0.0f;
    if (getFn((uint32_t)displayID, &v) != 0) return nil;
    if (!isfinite(v) || v < 0.0f || v > 1.0f) return nil;
    return @((NSInteger)llround((double)v * 1000.0));
}

// MARK: - Power & Display Snapshot

static NSNumber *dp_read_battery_percent(CFTypeRef powerInfo) {
    CFArrayRef sources = IOPSCopyPowerSourcesList(powerInfo);
    if (!sources) return nil;
    NSNumber *result = nil;
    CFIndex count = CFArrayGetCount(sources);
    for (CFIndex i = 0; i < count; i++) {
        CFTypeRef src = CFArrayGetValueAtIndex(sources, i);
        CFDictionaryRef desc = IOPSGetPowerSourceDescription(powerInfo, src);
        if (!desc) continue;
        NSDictionary *d = (__bridge NSDictionary *)desc;
        NSString *type = d[@kIOPSTypeKey];
        if (![type isEqualToString:@kIOPSInternalBatteryType]) continue;
        NSNumber *present = d[@kIOPSIsPresentKey];
        if (present && !present.boolValue) continue;
        NSNumber *cur = d[@kIOPSCurrentCapacityKey];
        NSNumber *max = d[@kIOPSMaxCapacityKey];
        if (cur && max && isfinite(cur.doubleValue) && isfinite(max.doubleValue) &&
            cur.doubleValue >= 0.0 && max.doubleValue > 0.0) {
            double pct = cur.doubleValue / max.doubleValue * 100.0;
            if (isfinite(pct)) {
                double clamped = pct > 100.0 ? 100.0 : pct;
                result = @((NSInteger)floor(clamped));
            }
        }
        break;
    }
    CFRelease(sources);
    return result;
}

// A Mac with an internal battery is a laptop: it has a built-in screen to dim and a reserve to keep.
static BOOL dp_has_internal_battery(void) {
    CFTypeRef info = IOPSCopyPowerSourcesInfo();
    if (!info) return NO;
    BOOL found = NO;
    CFArrayRef sources = IOPSCopyPowerSourcesList(info);
    if (sources) {
        CFIndex count = CFArrayGetCount(sources);
        for (CFIndex i = 0; i < count && !found; i++) {
            CFDictionaryRef desc = IOPSGetPowerSourceDescription(info, CFArrayGetValueAtIndex(sources, i));
            if (!desc) continue;
            NSDictionary *d = (__bridge NSDictionary *)desc;
            if ([d[@kIOPSTypeKey] isEqual:@kIOPSInternalBatteryType]) found = YES;
        }
        CFRelease(sources);
    }
    CFRelease(info);
    return found;
}

static NSDictionary *dp_mode_dict(CGDisplayModeRef mode) {
    if (!mode) return nil;
    double rr = CGDisplayModeGetRefreshRate(mode);
    NSInteger rrCenti = (isfinite(rr) && rr > 0.0) ? (NSInteger)llround(rr * 100.0) : 0;
    return @{
        @"width": @(CGDisplayModeGetWidth(mode)),
        @"height": @(CGDisplayModeGetHeight(mode)),
        @"pixelWidth": @(CGDisplayModeGetPixelWidth(mode)),
        @"pixelHeight": @(CGDisplayModeGetPixelHeight(mode)),
        @"refreshRateCentiHz": @(rrCenti)
    };
}

static NSDictionary *dp_op_power_snapshot(void) {
    uint64_t uptimeMs = clock_gettime_nsec_np(CLOCK_UPTIME_RAW) / 1000000ULL;
    NSString *powerStr = @"unknown";
    NSNumber *batteryPct = nil;
    BOOL powerOk = NO;

    CFTypeRef powerInfo = IOPSCopyPowerSourcesInfo();
    if (powerInfo) {
        CFStringRef sourceType = IOPSGetProvidingPowerSourceType(powerInfo);
        if (sourceType) {
            NSString *st = (__bridge NSString *)sourceType;
            if ([st isEqualToString:@kIOPSACPowerValue]) powerStr = @"ac";
            else if ([st isEqualToString:@kIOPSBatteryPowerValue]) powerStr = @"battery";
            else powerStr = @"unknown";
            powerOk = YES;
        }
        batteryPct = dp_read_battery_percent(powerInfo);
        CFRelease(powerInfo);
    }

    uint32_t count = 0;
    if (CGGetOnlineDisplayList(0, NULL, &count) != kCGErrorSuccess) {
        return @{@"ok": @NO, @"uptimeMs": @(uptimeMs), @"error": @"CGGetOnlineDisplayList failed"};
    }
    CGDirectDisplayID *ids = count > 0 ? (CGDirectDisplayID *)calloc(count, sizeof(CGDirectDisplayID)) : NULL;
    if (count > 0 && (!ids || CGGetOnlineDisplayList(count, ids, &count) != kCGErrorSuccess)) {
        free(ids);
        return @{@"ok": @NO, @"uptimeMs": @(uptimeMs), @"error": @"CGGetOnlineDisplayList read failed"};
    }

    NSMutableDictionary<NSNumber *, NSString *> *uuidMap = [NSMutableDictionary dictionary];
    NSMutableSet<NSString *> *seenUuids = [NSMutableSet set];
    BOOL uuidError = NO;
    for (uint32_t i = 0; i < count; i++) {
        NSString *u = dp_display_uuid(ids[i]);
        if (!u || [seenUuids containsObject:u]) { uuidError = YES; break; }
        [seenUuids addObject:u];
        uuidMap[@(ids[i])] = u;
    }

    NSMutableArray *extList = [NSMutableArray array];
    NSMutableArray *allDisplays = [NSMutableArray array];

    if (!uuidError) {
        for (uint32_t i = 0; i < count; i++) {
            CGDirectDisplayID did = ids[i];
            NSString *u = uuidMap[@(did)];
            BOOL builtIn = CGDisplayIsBuiltin(did) != 0;
            BOOL active = CGDisplayIsActive(did) != 0;
            BOOL asleep = CGDisplayIsAsleep(did) != 0;
            CGDirectDisplayID mirrorSrc = CGDisplayMirrorsDisplay(did);
            NSString *mirrorSrcUUID = (mirrorSrc != kCGNullDirectDisplay) ? uuidMap[@(mirrorSrc)] : nil;
            if (mirrorSrc != kCGNullDirectDisplay && !mirrorSrcUUID) {
                uuidError = YES;
                break;
            }
            CGDisplayModeRef modeRef = CGDisplayCopyDisplayMode(did);
            NSDictionary *modeDict = dp_mode_dict(modeRef);
            if (modeRef) CGDisplayModeRelease(modeRef);

            NSMutableDictionary *dev = [NSMutableDictionary dictionaryWithDictionary:@{
                @"id": u,
                @"numericID": @((uint32_t)did),
                @"builtIn": @(builtIn),
                @"active": @(active),
                @"asleep": @(asleep)
            }];
            if (mirrorSrcUUID) dev[@"mirrorSourceID"] = mirrorSrcUUID;
            if (modeDict) [dev addEntriesFromDictionary:modeDict];
            if (builtIn) {
                NSNumber *bm = dp_get_brightness_milli(did);
                if (bm) dev[@"brightnessMilli"] = bm;
            }
            [allDisplays addObject:dev];

            if (!builtIn) {
                [extList addObject:@{@"id": u, @"name": dp_display_name(did)}];
            }
        }
    }
    free(ids);

    if (uuidError || !powerOk) {
        return @{@"ok": @NO, @"uptimeMs": @(uptimeMs), @"error": @"display or power reading unavailable"};
    }
    [extList sortUsingComparator:^NSComparisonResult(NSDictionary *a, NSDictionary *b) {
        return [a[@"id"] compare:b[@"id"]];
    }];

    NSMutableDictionary *out = [NSMutableDictionary dictionaryWithDictionary:@{
        @"ok": @YES,
        @"uptimeMs": @(uptimeMs),
        @"power": powerStr,
        @"externalDisplays": extList,
        @"displays": allDisplays
    }];
    if (batteryPct) out[@"batteryPercent"] = batteryPct;
    return out;
}

// MARK: - IOPMAssertion Keep-Awake

static NSDictionary *dp_op_awake_create(NSDictionary *req) {
    NSString *reason = dp_str(req, @"reason") ?: @"DeskPilot keep awake";
    IOPMAssertionID aid = 0;
    IOReturn rc = IOPMAssertionCreateWithName(
        kIOPMAssertionTypePreventUserIdleSystemSleep,
        kIOPMAssertionLevelOn,
        (__bridge CFStringRef)reason,
        &aid
    );
    return @{@"ok": @(rc == kIOReturnSuccess), @"rc": @(rc), @"id": @((uint32_t)aid)};
}

static NSDictionary *dp_op_awake_release(NSDictionary *req) {
    NSNumber *idNum = dp_num(req, @"id");
    if (!idNum) return @{@"ok": @NO, @"rc": @(-1)};
    IOReturn rc = IOPMAssertionRelease((IOPMAssertionID)idNum.unsignedIntValue);
    return @{@"ok": @(rc == kIOReturnSuccess), @"rc": @(rc)};
}

// MARK: - Display Mirroring & Built-in Brightness

static BOOL dp_mode_matches(CGDisplayModeRef m, NSInteger w, NSInteger h, NSInteger pw, NSInteger ph, double rr) {
    if (!m) return NO;
    if ((NSInteger)CGDisplayModeGetWidth(m) != w) return NO;
    if ((NSInteger)CGDisplayModeGetHeight(m) != h) return NO;
    if ((NSInteger)CGDisplayModeGetPixelWidth(m) != pw) return NO;
    if ((NSInteger)CGDisplayModeGetPixelHeight(m) != ph) return NO;
    double actual = CGDisplayModeGetRefreshRate(m);
    return fabs(actual - rr) <= 0.5;
}

static CGDisplayModeRef dp_find_matching_mode(CGDirectDisplayID did, NSInteger w, NSInteger h, NSInteger pw, NSInteger ph, double rr) {
    NSDictionary *opts = @{(__bridge NSString *)kCGDisplayShowDuplicateLowResolutionModes: @YES};
    CFArrayRef modes = CGDisplayCopyAllDisplayModes(did, (__bridge CFDictionaryRef)opts);
    if (!modes) return NULL;
    CGDisplayModeRef found = NULL;
    CFIndex n = CFArrayGetCount(modes);
    for (CFIndex i = 0; i < n; i++) {
        CGDisplayModeRef cand = (CGDisplayModeRef)CFArrayGetValueAtIndex(modes, i);
        if (dp_mode_matches(cand, w, h, pw, ph, rr)) {
            found = CGDisplayModeRetain(cand);
            break;
        }
    }
    CFRelease(modes);
    return found;
}

static NSDictionary *dp_op_display_mirror(NSDictionary *req) {
    NSString *internalID = dp_str(req, @"internalID");
    NSString *externalID = dp_str(req, @"externalID");
    NSDictionary *modeObj = [req[@"mode"] isKindOfClass:NSDictionary.class] ? req[@"mode"] : nil;
    if (!internalID || !externalID || !modeObj) {
        return @{@"ok": @NO, @"error": @"Missing display mirror parameters."};
    }
    NSInteger tw = [dp_num(modeObj, @"width") integerValue];
    NSInteger th = [dp_num(modeObj, @"height") integerValue];
    NSInteger tpw = [dp_num(modeObj, @"pixelWidth") integerValue];
    NSInteger tph = [dp_num(modeObj, @"pixelHeight") integerValue];
    double trr = [dp_num(modeObj, @"refreshRate") doubleValue];
    if (tw <= 0 || th <= 0 || tpw <= 0 || tph <= 0 || !isfinite(trr)) {
        return @{@"ok": @NO, @"error": @"The saved monitor resolution is invalid. Remember the working display setup again."};
    }

    NSDictionary *before = dp_op_power_snapshot();
    if (![before[@"ok"] boolValue]) {
        return @{@"ok": @NO, @"error": @"Could not read connected displays."};
    }
    NSArray *displays = before[@"displays"];
    NSDictionary *panel = nil, *external = nil;
    for (NSDictionary *d in displays) {
        if ([d[@"id"] isEqualToString:internalID] && [d[@"builtIn"] boolValue]) panel = d;
        if ([d[@"id"] isEqualToString:externalID] && ![d[@"builtIn"] boolValue]) external = d;
    }
    if (!panel || !external || [panel[@"numericID"] unsignedIntValue] == [external[@"numericID"] unsignedIntValue]) {
        return @{@"ok": @NO, @"error": @"The remembered monitor or built-in display is no longer connected."};
    }
    if ([panel[@"asleep"] boolValue] || [external[@"asleep"] boolValue]) {
        return @{@"ok": @NO, @"error": @"The display is asleep. DeskPilot will wait until it wakes."};
    }
    BOOL extReady = [external[@"active"] boolValue] ||
        ([external[@"mirrorSourceID"] isEqualToString:internalID] && [panel[@"active"] boolValue]);
    if (!extReady) {
        return @{@"ok": @NO, @"error": @"The home monitor is not ready to show a desktop. The display was left unchanged."};
    }
    NSSet *pair = [NSSet setWithObjects:internalID, externalID, nil];
    for (NSDictionary *d in displays) {
        NSString *ms = d[@"mirrorSourceID"];
        if (!ms) continue;
        if ([pair containsObject:d[@"id"]]) {
            if (![pair containsObject:ms]) {
                return @{@"ok": @NO, @"error": @"These displays belong to another mirror group. Leave that group before enabling desk mirroring."};
            }
        } else {
            if ([pair containsObject:ms]) {
                return @{@"ok": @NO, @"error": @"These displays belong to another mirror group. Leave that group before enabling desk mirroring."};
            }
        }
    }

    CGDirectDisplayID panelID = [panel[@"numericID"] unsignedIntValue];
    CGDirectDisplayID extID = [external[@"numericID"] unsignedIntValue];
    CGDisplayModeRef targetMode = dp_find_matching_mode(extID, tw, th, tpw, tph, trr);
    if (!targetMode) {
        return @{@"ok": @NO, @"error": @"The home monitor no longer advertises its saved resolution. Save the setup again."};
    }

    CGDisplayModeRef prevPanelMode = CGDisplayCopyDisplayMode(panelID);
    CGDisplayModeRef prevExtMode = CGDisplayCopyDisplayMode(extID);
    CGDirectDisplayID prevPanelMirror = CGDisplayMirrorsDisplay(panelID);
    CGDirectDisplayID prevExtMirror = CGDisplayMirrorsDisplay(extID);

    CGDisplayConfigRef cfg = NULL;
    CGError err = CGBeginDisplayConfiguration(&cfg);
    if (err == kCGErrorSuccess && cfg) {
        err = CGConfigureDisplayMirrorOfDisplay(cfg, panelID, kCGNullDirectDisplay);
        if (err == kCGErrorSuccess) err = CGConfigureDisplayMirrorOfDisplay(cfg, extID, kCGNullDirectDisplay);
        if (err == kCGErrorSuccess) err = CGConfigureDisplayMirrorOfDisplay(cfg, panelID, extID);
        if (err == kCGErrorSuccess) err = CGConfigureDisplayWithDisplayMode(cfg, extID, targetMode, NULL);
        if (err == kCGErrorSuccess) {
            err = CGCompleteDisplayConfiguration(cfg, kCGConfigureForSession);
        } else {
            CGCancelDisplayConfiguration(cfg);
        }
    }
    CGDisplayModeRelease(targetMode);

    if (err != kCGErrorSuccess) {
        // Attempt session rollback
        CGDisplayConfigRef rb = NULL;
        if (CGBeginDisplayConfiguration(&rb) == kCGErrorSuccess && rb) {
            CGConfigureDisplayMirrorOfDisplay(rb, panelID, prevPanelMirror);
            CGConfigureDisplayMirrorOfDisplay(rb, extID, prevExtMirror);
            if (prevPanelMode) CGConfigureDisplayWithDisplayMode(rb, panelID, prevPanelMode, NULL);
            if (prevExtMode) CGConfigureDisplayWithDisplayMode(rb, extID, prevExtMode, NULL);
            CGCompleteDisplayConfiguration(rb, kCGConfigureForSession);
        }
        if (prevPanelMode) CGDisplayModeRelease(prevPanelMode);
        if (prevExtMode) CGDisplayModeRelease(prevExtMode);
        return @{@"ok": @NO, @"error": [NSString stringWithFormat:@"macOS could not configure display mirroring (error %d).", (int)err]};
    }
    if (prevPanelMode) CGDisplayModeRelease(prevPanelMode);
    if (prevExtMode) CGDisplayModeRelease(prevExtMode);
    return @{@"ok": @YES};
}

static NSDictionary *dp_op_display_brightness(NSDictionary *req) {
    NSString *displayID = dp_str(req, @"displayID");
    NSNumber *milliNum = dp_num(req, @"milli");
    if (!displayID || !milliNum) {
        return @{@"ok": @NO, @"error": @"Missing display brightness parameters."};
    }
    double target = (double)milliNum.integerValue / 1000.0;
    if (!isfinite(target) || target < 0.0 || target > 1.0) {
        return @{@"ok": @NO, @"error": @"Brightness target out of range."};
    }
    NSDictionary *snap = dp_op_power_snapshot();
    if (![snap[@"ok"] boolValue]) {
        return @{@"ok": @NO, @"error": @"Could not read connected displays."};
    }
    CGDirectDisplayID targetDid = kCGNullDirectDisplay;
    for (NSDictionary *d in snap[@"displays"]) {
        if ([d[@"id"] isEqualToString:displayID] && [d[@"builtIn"] boolValue]) {
            targetDid = [d[@"numericID"] unsignedIntValue];
            break;
        }
    }
    if (targetDid == kCGNullDirectDisplay) {
        return @{@"ok": @NO, @"error": @"Built-in laptop display is not available."};
    }
    dp_get_brightness_fn getFn = NULL;
    dp_set_brightness_fn setFn = NULL;
    dp_load_brightness_syms(&getFn, &setFn);
    if (!getFn || !setFn) {
        return @{@"ok": @NO, @"error": @"This macOS version does not provide supported brightness access for the built-in display."};
    }
    int32_t rc = setFn((uint32_t)targetDid, (float)target);
    if (rc != 0) {
        return @{@"ok": @NO, @"error": [NSString stringWithFormat:@"macOS could not change built-in display brightness (error %d).", rc]};
    }
    float actual = -1.0f;
    if (getFn((uint32_t)targetDid, &actual) != 0 || !isfinite(actual) || fabs((double)actual - target) > 0.025) {
        return @{@"ok": @NO, @"error": @"macOS did not confirm the requested built-in display brightness."};
    }
    return @{@"ok": @YES, @"actualMilli": @((NSInteger)llround((double)actual * 1000.0))};
}

// MARK: - UserDefaults (local.deskpilot.app parity)

static NSUserDefaults *dp_defaults(void) {
    if ([NSBundle.mainBundle.bundleIdentifier isEqualToString:@"local.deskpilot.app"]) {
        return NSUserDefaults.standardUserDefaults;
    }
    NSUserDefaults *ud = [[NSUserDefaults alloc] initWithSuiteName:@"local.deskpilot.app"];
    return ud ?: NSUserDefaults.standardUserDefaults;
}

static id dp_json_from_defaults_data(NSUserDefaults *ud, NSString *key) {
    NSData *data = [ud dataForKey:key];
    if (!data) return nil;
    return [NSJSONSerialization JSONObjectWithData:data options:0 error:nil];
}

static void dp_save_json_to_defaults_data(NSUserDefaults *ud, NSString *key, id obj) {
    if (!obj || obj == NSNull.null) {
        [ud removeObjectForKey:key];
        return;
    }
    NSData *data = [NSJSONSerialization dataWithJSONObject:obj options:0 error:nil];
    if (data) [ud setObject:data forKey:key];
}

static NSDictionary *dp_op_defaults_load(void) {
    NSUserDefaults *ud = dp_defaults();
    NSMutableDictionary *out = [NSMutableDictionary dictionary];
    NSString *mode = [ud stringForKey:@"awakeMode"];
    if (mode) out[@"awakeMode"] = mode;
    id hd = dp_json_from_defaults_data(ud, @"homeDisplays");
    if (hd) out[@"homeDisplays"] = hd;
    id ride = [ud objectForKey:@"rideThroughOutages"];
    out[@"rideThroughOutages"] = ride ? @([ride boolValue]) : @YES;
    out[@"batteryReserveReached"] = @([ud boolForKey:@"batteryReserveReached"]);
    out[@"automaticDisplaySetup"] = @([ud boolForKey:@"automaticDisplaySetup"]);
    id prof = dp_json_from_defaults_data(ud, @"displayProfile");
    if (prof) out[@"displayProfile"] = prof;
    id rest = dp_json_from_defaults_data(ud, @"displayBrightnessRestore");
    if (rest) out[@"displayBrightnessRestore"] = rest;
    id siloAuto = [ud objectForKey:@"siloAutoProvision"];
    out[@"siloAutoProvision"] = siloAuto ? @([siloAuto boolValue]) : @YES;
    return out;
}

static NSDictionary *dp_op_defaults_save(NSDictionary *req) {
    NSDictionary *p = [req[@"prefs"] isKindOfClass:NSDictionary.class] ? req[@"prefs"] : nil;
    if (!p) return @{@"ok": @NO, @"error": @"missing prefs"};
    NSUserDefaults *ud = dp_defaults();
    if (p[@"awakeMode"]) [ud setObject:p[@"awakeMode"] forKey:@"awakeMode"];
    dp_save_json_to_defaults_data(ud, @"homeDisplays", p[@"homeDisplays"]);
    if (p[@"rideThroughOutages"]) [ud setBool:[p[@"rideThroughOutages"] boolValue] forKey:@"rideThroughOutages"];
    if (p[@"batteryReserveReached"]) [ud setBool:[p[@"batteryReserveReached"] boolValue] forKey:@"batteryReserveReached"];
    if (p[@"automaticDisplaySetup"]) [ud setBool:[p[@"automaticDisplaySetup"] boolValue] forKey:@"automaticDisplaySetup"];
    dp_save_json_to_defaults_data(ud, @"displayProfile", p[@"displayProfile"]);
    dp_save_json_to_defaults_data(ud, @"displayBrightnessRestore", p[@"displayBrightnessRestore"]);
    if (p[@"siloAutoProvision"]) [ud setBool:[p[@"siloAutoProvision"] boolValue] forKey:@"siloAutoProvision"];
    [ud synchronize];
    return @{@"ok": @YES};
}

static NSDictionary *dp_op_defaults_save_restore(NSDictionary *req) {
    NSUserDefaults *ud = dp_defaults();
    dp_save_json_to_defaults_data(ud, @"displayBrightnessRestore", req[@"record"]);
    [ud synchronize];
    return @{@"ok": @YES};
}

static NSDictionary *dp_op_defaults_set_awake_until(NSDictionary *req) {
    NSNumber *mins = dp_num(req, @"minutes");
    if (!mins) return @{@"ok": @NO};
    NSDate *until = [NSDate dateWithTimeIntervalSinceNow:mins.doubleValue * 60.0];
    NSUserDefaults *ud = dp_defaults();
    [ud setObject:until forKey:@"bridgeAwakeUntil"];
    [ud synchronize];
    return @{@"ok": @YES};
}

static NSDictionary *dp_op_defaults_get_awake_until(void) {
    NSUserDefaults *ud = dp_defaults();
    NSDate *d = [ud objectForKey:@"bridgeAwakeUntil"];
    if (![d isKindOfClass:NSDate.class]) return @{@"ok": @YES};
    NSISO8601DateFormatter *fmt = [[NSISO8601DateFormatter alloc] init];
    return @{@"ok": @YES, @"iso": [fmt stringFromDate:d] ?: @"", @"epoch": @((long long)d.timeIntervalSince1970)};
}

// MARK: - Subprocess Runner (posix_spawn + temp files + timeout + SIGKILL)

static NSDictionary *dp_op_proc_run(NSDictionary *req) {
    NSString *path = dp_str(req, @"path");
    NSArray *args = [req[@"args"] isKindOfClass:NSArray.class] ? req[@"args"] : @[];
    NSInteger timeoutSec = [dp_num(req, @"timeoutSec") integerValue];
    if (timeoutSec <= 0) timeoutSec = 15;
    NSUInteger maxBytes = (NSUInteger)[dp_num(req, @"maxBytes") unsignedLongLongValue];
    if (maxBytes == 0) maxBytes = 4000000;
    BOOL wantHex = [dp_num(req, @"wantHex") boolValue];
    if (!path || path.length == 0) {
        return @{@"ok": @NO, @"code": @(-1), @"stdout": @"", @"stderr": @"missing executable path"};
    }

    NSData *stdinData = nil;
    NSString *stdinHex = dp_str(req, @"stdinHex");
    NSString *stdinText = dp_str(req, @"stdin");
    if (stdinHex) stdinData = dp_data_of_hex(stdinHex);
    else if (stdinText) stdinData = [stdinText dataUsingEncoding:NSUTF8StringEncoding];

    NSString *tmpDir = [NSTemporaryDirectory() stringByAppendingPathComponent:
                        [@"deskpilot-proc-" stringByAppendingString:NSUUID.UUID.UUIDString]];
    NSFileManager *fm = NSFileManager.defaultManager;
    NSError *err = nil;
    if (![fm createDirectoryAtPath:tmpDir withIntermediateDirectories:YES
                        attributes:@{NSFilePosixPermissions: @(0700)} error:&err]) {
        return @{@"ok": @NO, @"code": @(-1), @"stdout": @"", @"stderr": err.localizedDescription ?: @"tmp failed"};
    }
    NSString *outPath = [tmpDir stringByAppendingPathComponent:@"out"];
    NSString *errPath = [tmpDir stringByAppendingPathComponent:@"err"];
    int outFd = open(outPath.fileSystemRepresentation, O_CREAT | O_WRONLY | O_TRUNC, 0600);
    int errFd = open(errPath.fileSystemRepresentation, O_CREAT | O_WRONLY | O_TRUNC, 0600);
    int inPipe[2] = {-1, -1};
    if (outFd < 0 || errFd < 0 || pipe(inPipe) != 0) {
        if (outFd >= 0) close(outFd);
        if (errFd >= 0) close(errFd);
        if (inPipe[0] >= 0) close(inPipe[0]);
        if (inPipe[1] >= 0) close(inPipe[1]);
        [fm removeItemAtPath:tmpDir error:nil];
        return @{@"ok": @NO, @"code": @(-1), @"stdout": @"", @"stderr": @"pipe/fd failed"};
    }

    NSUInteger argc = 1 + args.count;
    char **argv = (char **)calloc(argc + 1, sizeof(char *));
    argv[0] = strdup(path.fileSystemRepresentation);
    for (NSUInteger i = 0; i < args.count; i++) {
        NSString *s = [args[i] isKindOfClass:NSString.class] ? args[i] : [args[i] description];
        argv[i + 1] = strdup(s.UTF8String ?: "");
    }
    argv[argc] = NULL;

    posix_spawn_file_actions_t actions;
    posix_spawn_file_actions_init(&actions);
    posix_spawn_file_actions_adddup2(&actions, inPipe[0], STDIN_FILENO);
    posix_spawn_file_actions_adddup2(&actions, outFd, STDOUT_FILENO);
    posix_spawn_file_actions_adddup2(&actions, errFd, STDERR_FILENO);
    posix_spawn_file_actions_addclose(&actions, inPipe[0]);
    posix_spawn_file_actions_addclose(&actions, inPipe[1]);
    posix_spawn_file_actions_addclose(&actions, outFd);
    posix_spawn_file_actions_addclose(&actions, errFd);

    pid_t pid = -1;
    int spawnRc = posix_spawn(&pid, path.fileSystemRepresentation, &actions, NULL, argv, environ);
    posix_spawn_file_actions_destroy(&actions);
    for (NSUInteger i = 0; i < argc; i++) free(argv[i]);
    free(argv);

    close(inPipe[0]);
    close(outFd);
    close(errFd);

    if (spawnRc != 0) {
        close(inPipe[1]);
        [fm removeItemAtPath:tmpDir error:nil];
        return @{@"ok": @NO, @"code": @(-1), @"stdout": @"", @"stderr": [NSString stringWithUTF8String:strerror(spawnRc)] ?: @"spawn failed"};
    }

    if (stdinData && stdinData.length > 0) {
        const uint8_t *p = (const uint8_t *)stdinData.bytes;
        size_t left = stdinData.length;
        while (left > 0) {
            ssize_t w = write(inPipe[1], p, left);
            if (w < 0) {
                if (errno == EINTR) continue;
                break;
            }
            p += w;
            left -= (size_t)w;
        }
    }
    close(inPipe[1]);

    uint64_t deadlineNs = clock_gettime_nsec_np(CLOCK_UPTIME_RAW) + (uint64_t)timeoutSec * 1000000000ULL;
    int status = 0;
    BOOL exited = NO;
    BOOL timedOut = NO;
    for (;;) {
        pid_t r = waitpid(pid, &status, WNOHANG);
        if (r == pid) { exited = YES; break; }
        if (r < 0) {
            if (errno == EINTR) continue;
            break;
        }
        if (clock_gettime_nsec_np(CLOCK_UPTIME_RAW) >= deadlineNs) {
            timedOut = YES;
            kill(pid, SIGTERM);
            usleep(200000);
            if (waitpid(pid, &status, WNOHANG) != pid) {
                kill(pid, SIGKILL);
                waitpid(pid, &status, 0);
            }
            break;
        }
        usleep(10000);
    }

    NSData *outData = [NSData dataWithContentsOfFile:outPath] ?: [NSData data];
    NSData *errData = [NSData dataWithContentsOfFile:errPath] ?: [NSData data];
    [fm removeItemAtPath:tmpDir error:nil];

    if (timedOut) {
        return @{@"ok": @NO, @"code": @(-1), @"stdout": @"", @"stderr": @"The computer did not answer in time."};
    }
    if (outData.length > maxBytes) {
        return @{@"ok": @NO, @"code": @(-1), @"stdout": @"", @"stderr": @"The computer returned too much output."};
    }
    if (errData.length > 8192) {
        errData = [errData subdataWithRange:NSMakeRange(0, 8192)];
    }
    int exitCode = exited ? (WIFEXITED(status) ? WEXITSTATUS(status) : (128 + WTERMSIG(status))) : -1;
    NSString *outStr = [[NSString alloc] initWithData:outData encoding:NSUTF8StringEncoding] ?: @"";
    NSString *errStr = [[NSString alloc] initWithData:errData encoding:NSUTF8StringEncoding] ?: @"";
    NSMutableDictionary *reply = [NSMutableDictionary dictionaryWithDictionary:@{
        @"ok": @(exitCode == 0),
        @"code": @(exitCode),
        @"stdout": outStr,
        @"stderr": errStr
    }];
    if (wantHex) reply[@"stdoutHex"] = dp_hex_of_data(outData);
    return reply;
}

// MARK: - libusb-1.0 USB-C Transport (dlopen)

typedef struct {
    uint8_t bLength;
    uint8_t bDescriptorType;
    uint16_t bcdUSB;
    uint8_t bDeviceClass;
    uint8_t bDeviceSubClass;
    uint8_t bDeviceProtocol;
    uint8_t bMaxPacketSize0;
    uint16_t idVendor;
    uint16_t idProduct;
    uint16_t bcdDevice;
    uint8_t iManufacturer;
    uint8_t iProduct;
    uint8_t iSerialNumber;
    uint8_t bNumConfigurations;
} dp_libusb_desc_t;

typedef int (*dp_usb_init_fn)(void **);
typedef void (*dp_usb_exit_fn)(void *);
typedef ssize_t (*dp_usb_get_list_fn)(void *, void ***);
typedef void (*dp_usb_free_list_fn)(void **, int);
typedef int (*dp_usb_get_desc_fn)(void *, dp_libusb_desc_t *);
typedef int (*dp_usb_open_fn)(void *, void **);
typedef void (*dp_usb_close_fn)(void *);
typedef int (*dp_usb_claim_fn)(void *, int);
typedef int (*dp_usb_release_fn)(void *, int);
typedef int (*dp_usb_bulk_fn)(void *, unsigned char, unsigned char *, int, int *, unsigned int);

typedef struct {
    void *handle;
    dp_usb_init_fn init;
    dp_usb_exit_fn exit;
    dp_usb_get_list_fn get_list;
    dp_usb_free_list_fn free_list;
    dp_usb_get_desc_fn get_desc;
    dp_usb_open_fn open;
    dp_usb_close_fn close;
    dp_usb_claim_fn claim;
    dp_usb_release_fn release;
    dp_usb_bulk_fn bulk;
} dp_usb_api_t;

static BOOL dp_load_usb_api(NSString *preferredPath, dp_usb_api_t *api) {
    static dp_usb_api_t cached;
    static BOOL loaded = NO;
    @synchronized (@"dp_usb_api_load") {
        if (loaded) { *api = cached; return YES; }
        NSArray *cands = @[
            preferredPath ?: @"/opt/homebrew/lib/libusb-1.0.dylib",
            @"/opt/homebrew/lib/libusb-1.0.dylib",
            @"/usr/local/lib/libusb-1.0.dylib"
        ];
        void *h = NULL;
        for (NSString *p in cands) {
            if ([NSFileManager.defaultManager fileExistsAtPath:p]) {
                h = dlopen(p.fileSystemRepresentation, RTLD_LAZY | RTLD_LOCAL);
                if (h) break;
            }
        }
        if (!h) return NO;
        cached.handle = h;
        cached.init = (dp_usb_init_fn)dlsym(h, "libusb_init");
        cached.exit = (dp_usb_exit_fn)dlsym(h, "libusb_exit");
        cached.get_list = (dp_usb_get_list_fn)dlsym(h, "libusb_get_device_list");
        cached.free_list = (dp_usb_free_list_fn)dlsym(h, "libusb_free_device_list");
        cached.get_desc = (dp_usb_get_desc_fn)dlsym(h, "libusb_get_device_descriptor");
        cached.open = (dp_usb_open_fn)dlsym(h, "libusb_open");
        cached.close = (dp_usb_close_fn)dlsym(h, "libusb_close");
        cached.claim = (dp_usb_claim_fn)dlsym(h, "libusb_claim_interface");
        cached.release = (dp_usb_release_fn)dlsym(h, "libusb_release_interface");
        cached.bulk = (dp_usb_bulk_fn)dlsym(h, "libusb_bulk_transfer");
        if (!cached.init || !cached.exit || !cached.get_list || !cached.free_list ||
            !cached.get_desc || !cached.open || !cached.close || !cached.claim ||
            !cached.release || !cached.bulk) {
            return NO;
        }
        loaded = YES;
        *api = cached;
        return YES;
    }
}

static NSDictionary *dp_op_usb_boards(NSDictionary *req) {
    dp_usb_api_t api;
    if (!dp_load_usb_api(dp_str(req, @"libusb"), &api)) {
        return @{@"ok": @YES, @"boards": @[]};
    }
    @synchronized (@"dp_usb_lock") {
        void *ctx = NULL;
        if (api.init(&ctx) != 0 || !ctx) return @{@"ok": @YES, @"boards": @[]};
        void **list = NULL;
        ssize_t count = api.get_list(ctx, &list);
        NSMutableArray *found = [NSMutableArray array];
        if (count >= 0 && list) {
            for (ssize_t i = 0; i < count; i++) {
                dp_libusb_desc_t desc;
                memset(&desc, 0, sizeof(desc));
                if (api.get_desc(list[i], &desc) == 0 && desc.idVendor == 0x18D1) {
                    NSString *name = nil;
                    if (desc.idProduct == 0x5110) name = @"komodo";
                    else if (desc.idProduct == 0x5111) name = @"stallion";
                    if (name && ![found containsObject:name]) [found addObject:name];
                }
            }
            api.free_list(list, 1);
        }
        api.exit(ctx);
        return @{@"ok": @YES, @"boards": found};
    }
}

static BOOL dp_usb_matches_stop(NSString *text, NSArray *markers) {
    if ([markers containsObject:@"<EOF>"] && [text containsString:@"<EOF>"]) return YES;
    if (![text containsString:@"\n"]) return NO;
    if (markers.count == 0 || (markers.count == 1 && [markers[0] isEqualToString:@"\n"])) return YES;
    for (NSString *m in markers) {
        if (![m isEqualToString:@"\n"] && [text containsString:m]) return YES;
    }
    return NO;
}

static NSDictionary *dp_op_usb_exchange(NSDictionary *req) {
    NSString *board = dp_str(req, @"board");
    NSString *payloadHex = dp_str(req, @"payloadHex");
    NSArray *markers = [req[@"stopMarkers"] isKindOfClass:NSArray.class] ? req[@"stopMarkers"] : @[@"\n"];
    NSInteger timeoutMs = [dp_num(req, @"timeoutMs") integerValue];
    if (timeoutMs <= 0) timeoutMs = 4000;
    uint16_t pid = [board isEqualToString:@"komodo"] ? 0x5110 : ([board isEqualToString:@"stallion"] ? 0x5111 : 0);
    NSData *payload = dp_data_of_hex(payloadHex);
    if (pid == 0 || !payload) return @{@"ok": @NO, @"error": @"Invalid USB board or payload."};

    dp_usb_api_t api;
    if (!dp_load_usb_api(dp_str(req, @"libusb"), &api)) {
        return @{@"ok": @NO, @"error": @"Could not load libusb-1.0.dylib"};
    }
    @synchronized (@"dp_usb_lock") {
        void *ctx = NULL;
        int rc = api.init(&ctx);
        if (rc != 0 || !ctx) return @{@"ok": @NO, @"error": @"libusb_init failed"};
        void **list = NULL;
        ssize_t count = api.get_list(ctx, &list);
        if (count < 0 || !list) { api.exit(ctx); return @{@"ok": @NO, @"error": @"libusb_get_device_list failed"}; }
        void *targetDev = NULL;
        for (ssize_t i = 0; i < count; i++) {
            dp_libusb_desc_t desc;
            memset(&desc, 0, sizeof(desc));
            if (api.get_desc(list[i], &desc) == 0 && desc.idVendor == 0x18D1 && desc.idProduct == pid) {
                targetDev = list[i];
                break;
            }
        }
        if (!targetDev) {
            api.free_list(list, 1);
            api.exit(ctx);
            return @{@"ok": @NO, @"error": @"USB phone not found."};
        }
        void *devHandle = NULL;
        int openRc = api.open(targetDev, &devHandle);
        api.free_list(list, 1);
        if (openRc == -6 || openRc == -3) {
            api.exit(ctx);
            return @{@"ok": @NO, @"busy": @YES, @"error": @"USB interface busy"};
        }
        if (openRc != 0 || !devHandle) {
            api.exit(ctx);
            return @{@"ok": @NO, @"error": [NSString stringWithFormat:@"USB open failed (%d)", openRc]};
        }
        int claimRc = api.claim(devHandle, 0);
        if (claimRc == -6 || claimRc == -3) {
            api.close(devHandle);
            api.exit(ctx);
            return @{@"ok": @NO, @"busy": @YES, @"error": @"USB interface busy"};
        }
        if (claimRc != 0) {
            api.close(devHandle);
            api.exit(ctx);
            return @{@"ok": @NO, @"error": [NSString stringWithFormat:@"USB claim failed (%d)", claimRc]};
        }

        // Drain stale RX bytes for up to 120ms
        unsigned char scratch[512];
        uint64_t drainEnd = clock_gettime_nsec_np(CLOCK_UPTIME_RAW) + 120000000ULL;
        while (clock_gettime_nsec_np(CLOCK_UPTIME_RAW) < drainEnd) {
            int got = 0;
            int drc = api.bulk(devHandle, 0x81, scratch, sizeof(scratch), &got, 40);
            if (drc != 0 || got == 0) break;
        }

        // Write payload in 512-byte chunks
        const unsigned char *bytes = (const unsigned char *)payload.bytes;
        NSUInteger offset = 0;
        while (offset < payload.length) {
            int chunk = (int)MIN((NSUInteger)512, payload.length - offset);
            int sent = 0;
            int wrc = api.bulk(devHandle, 0x01, (unsigned char *)(bytes + offset), chunk, &sent, 2000);
            if (wrc != 0) {
                api.release(devHandle, 0);
                api.close(devHandle);
                api.exit(ctx);
                return @{@"ok": @NO, @"error": [NSString stringWithFormat:@"USB write failed (%d)", wrc]};
            }
            offset += (NSUInteger)(sent > 0 ? sent : 1);
        }

        NSMutableData *acc = [NSMutableData data];
        uint64_t readEnd = clock_gettime_nsec_np(CLOCK_UPTIME_RAW) + (uint64_t)timeoutMs * 1000000ULL;
        while (clock_gettime_nsec_np(CLOCK_UPTIME_RAW) < readEnd) {
            int got = 0;
            int rrc = api.bulk(devHandle, 0x81, scratch, sizeof(scratch), &got, 250);
            if (rrc == 0 && got > 0) {
                [acc appendBytes:scratch length:(NSUInteger)got];
                NSString *txt = [[NSString alloc] initWithData:acc encoding:NSUTF8StringEncoding] ?: @"";
                if (dp_usb_matches_stop(txt, markers)) {
                    NSString *trimmed = [txt stringByTrimmingCharactersInSet:NSCharacterSet.whitespaceAndNewlineCharacterSet];
                    api.release(devHandle, 0);
                    api.close(devHandle);
                    api.exit(ctx);
                    return @{@"ok": @YES, @"text": trimmed};
                }
            } else if (rrc != 0 && rrc != -7) {
                api.release(devHandle, 0);
                api.close(devHandle);
                api.exit(ctx);
                return @{@"ok": @NO, @"error": [NSString stringWithFormat:@"USB read failed (%d)", rrc]};
            }
        }

        api.release(devHandle, 0);
        api.close(devHandle);
        api.exit(ctx);
        NSString *txt = [[NSString alloc] initWithData:acc encoding:NSUTF8StringEncoding] ?: @"";
        NSString *trimmed = [txt stringByTrimmingCharactersInSet:NSCharacterSet.whitespaceAndNewlineCharacterSet];
        return @{@"ok": @YES, @"text": trimmed};
    }
}

// MARK: - Network, TLS SHA-256, Host Info, Bridge Store, Apps, Login Item, Status Item

static NSDictionary *dp_op_net_resolve_ipv4(NSDictionary *req) {
    NSString *host = dp_str(req, @"host");
    if (!host || host.length == 0) return @{@"ok": @NO};
    struct addrinfo hints;
    memset(&hints, 0, sizeof(hints));
    hints.ai_family = AF_INET;
    hints.ai_socktype = SOCK_STREAM;
    struct addrinfo *res = NULL;
    if (getaddrinfo(host.UTF8String, NULL, &hints, &res) != 0 || !res) return @{@"ok": @NO};
    char buf[INET_ADDRSTRLEN];
    struct sockaddr_in *sin = (struct sockaddr_in *)res->ai_addr;
    const char *s = inet_ntop(AF_INET, &sin->sin_addr, buf, sizeof(buf));
    freeaddrinfo(res);
    if (!s) return @{@"ok": @NO};
    return @{@"ok": @YES, @"ip": [NSString stringWithUTF8String:s]};
}

static NSDictionary *dp_op_tls_sha256(NSDictionary *req) {
    NSData *d = dp_data_of_hex(dp_str(req, @"dataHex"));
    if (!d) return @{@"ok": @NO, @"error": @"bad dataHex"};
    uint8_t digest[CC_SHA256_DIGEST_LENGTH];
    CC_SHA256(d.bytes, (CC_LONG)d.length, digest);
    NSData *out = [NSData dataWithBytes:digest length:sizeof(digest)];
    return @{@"ok": @YES, @"sha256Hex": dp_hex_of_data(out)};
}

static NSString *dp_host_uuid(void) {
    io_service_t svc = IOServiceGetMatchingService(kIOMainPortDefault, IOServiceMatching("IOPlatformExpertDevice"));
    if (!svc) return @"unavailable";
    CFTypeRef prop = IORegistryEntryCreateCFProperty(svc, CFSTR("IOPlatformUUID"), kCFAllocatorDefault, 0);
    IOObjectRelease(svc);
    if (!prop) return @"unavailable";
    NSString *s = (__bridge_transfer NSString *)prop;
    return [s isKindOfClass:NSString.class] ? s : @"unavailable";
}

static NSString *dp_hw_model(void) {
    size_t sz = 0;
    if (sysctlbyname("hw.model", NULL, &sz, NULL, 0) != 0 || sz == 0) return @"Mac";
    char *buf = (char *)calloc(1, sz + 1);
    if (!buf) return @"Mac";
    NSString *model = @"Mac";
    if (sysctlbyname("hw.model", buf, &sz, NULL, 0) == 0) {
        model = [NSString stringWithUTF8String:buf] ?: @"Mac";
    }
    free(buf);
    return model;
}

static NSString *dp_bridge_dir(void) {
    NSString *envDir = NSProcessInfo.processInfo.environment[@"DESKPILOT_BRIDGE_DIR"];
    if (envDir.length > 0) return envDir;
    NSString *appSupport = NSSearchPathForDirectoriesInDomains(NSApplicationSupportDirectory, NSUserDomainMask, YES).firstObject;
    if (!appSupport) appSupport = [NSHomeDirectory() stringByAppendingPathComponent:@"Library/Application Support"];
    return [[appSupport stringByAppendingPathComponent:@"DeskPilot"] stringByAppendingPathComponent:@"bridge"];
}

static NSDictionary *dp_bridge_store_read(void) {
    NSString *dir = dp_bridge_dir();
    NSFileManager *fm = NSFileManager.defaultManager;
    [fm createDirectoryAtPath:dir withIntermediateDirectories:YES attributes:@{NSFilePosixPermissions: @(0700)} error:nil];
    NSString *lockPath = [dir stringByAppendingPathComponent:@"config.lock"];
    NSString *cfgPath = [dir stringByAppendingPathComponent:@"config.json"];
    NSString *idPath = [dir stringByAppendingPathComponent:@"id_ed25519"];
    NSString *khPath = [dir stringByAppendingPathComponent:@"known_hosts"];

    int fd = open(lockPath.fileSystemRepresentation, O_CREAT | O_RDWR | O_NOFOLLOW, 0600);
    if (fd >= 0) flock(fd, LOCK_EX);
    id cfgObj = @{@"version": @1};
    if ([fm fileExistsAtPath:cfgPath]) {
        NSData *d = [NSData dataWithContentsOfFile:cfgPath];
        if (d && d.length < 16384) {
            id parsed = [NSJSONSerialization JSONObjectWithData:d options:0 error:nil];
            if ([parsed isKindOfClass:NSDictionary.class]) cfgObj = parsed;
        }
    }
    if (fd >= 0) { flock(fd, LOCK_UN); close(fd); }
    BOOL miniPaired = [cfgObj[@"mini"] isKindOfClass:NSDictionary.class];
    return @{
        @"ok": @YES,
        @"config": cfgObj,
        @"miniPaired": @(miniPaired),
        @"identityPath": idPath,
        @"knownHostsPath": khPath
    };
}

static NSDictionary *dp_bridge_store_write(NSDictionary *req) {
    NSDictionary *cfg = [req[@"config"] isKindOfClass:NSDictionary.class] ? req[@"config"] : nil;
    if (!cfg) return @{@"ok": @NO, @"error": @"missing config"};
    NSString *dir = dp_bridge_dir();
    NSFileManager *fm = NSFileManager.defaultManager;
    [fm createDirectoryAtPath:dir withIntermediateDirectories:YES attributes:@{NSFilePosixPermissions: @(0700)} error:nil];
    NSString *lockPath = [dir stringByAppendingPathComponent:@"config.lock"];
    NSString *cfgPath = [dir stringByAppendingPathComponent:@"config.json"];

    int fd = open(lockPath.fileSystemRepresentation, O_CREAT | O_RDWR | O_NOFOLLOW, 0600);
    if (fd < 0) return @{@"ok": @NO, @"error": @"Could not open the bridge configuration lock."};
    if (flock(fd, LOCK_EX) != 0) { close(fd); return @{@"ok": @NO, @"error": @"Could not lock bridge configuration."}; }
    NSError *err = nil;
    NSData *data = [NSJSONSerialization dataWithJSONObject:cfg options:NSJSONWritingSortedKeys error:&err];
    BOOL ok = data && [data writeToFile:cfgPath options:NSDataWritingAtomic error:&err];
    if (ok) [fm setAttributes:@{NSFilePosixPermissions: @(0600)} ofItemAtPath:cfgPath error:nil];
    flock(fd, LOCK_UN);
    close(fd);
    return ok ? @{@"ok": @YES} : @{@"ok": @NO, @"error": err.localizedDescription ?: @"write failed"};
}

static NSDictionary *dp_op_apps_running(void) {
#if TARGET_OS_OSX
    BOOL codex = NO, claude = NO, dp = NO;
    for (NSRunningApplication *app in NSWorkspace.sharedWorkspace.runningApplications) {
        NSString *bid = app.bundleIdentifier ?: @"";
        if ([bid isEqualToString:@"com.openai.codex"] || [bid isEqualToString:@"com.openai.chat"]) codex = YES;
        if ([bid isEqualToString:@"com.anthropic.claudefordesktop"]) claude = YES;
        if ([bid isEqualToString:@"local.deskpilot.app"]) dp = YES;
    }
    return @{@"ok": @YES, @"codex": @(codex), @"claude": @(claude), @"deskpilot": @(dp)};
#else
    Class bridge = dp_mac_bridge_class();
    SEL sel = NSSelectorFromString(@"runningApps");
    if (bridge && [bridge respondsToSelector:sel]) {
        NSDictionary *(*fn)(id, SEL) = (NSDictionary *(*)(id, SEL))[bridge methodForSelector:sel];
        return fn(bridge, sel) ?: @{@"ok": @YES, @"codex": @NO, @"claude": @NO, @"deskpilot": @YES};
    }
    return @{@"ok": @YES, @"codex": @NO, @"claude": @NO, @"deskpilot": @YES};
#endif
}

static NSDictionary *dp_op_login_item(NSString *op, NSDictionary *req) {
#if TARGET_OS_MACCATALYST
    Class bridge = dp_mac_bridge_class();
    if ([op isEqualToString:@"loginItem.status"]) {
        SEL sel = NSSelectorFromString(@"loginItemStatus");
        if (bridge && [bridge respondsToSelector:sel]) {
            NSDictionary *(*fn)(id, SEL) = (NSDictionary *(*)(id, SEL))[bridge methodForSelector:sel];
            return fn(bridge, sel) ?: @{@"ok": @YES, @"enabled": @NO, @"needsApproval": @NO};
        }
    } else if ([op isEqualToString:@"loginItem.set"]) {
        SEL sel = NSSelectorFromString(@"setLoginItemEnabled:");
        if (bridge && [bridge respondsToSelector:sel]) {
            NSDictionary *(*fn)(id, SEL, BOOL) = (NSDictionary *(*)(id, SEL, BOOL))[bridge methodForSelector:sel];
            return fn(bridge, sel, [dp_num(req, @"enabled") boolValue]) ?: @{@"ok": @NO};
        }
    } else if ([op isEqualToString:@"loginItem.openSettings"]) {
        SEL sel = NSSelectorFromString(@"openLoginSettings");
        if (bridge && [bridge respondsToSelector:sel]) {
            void (*fn)(id, SEL) = (void (*)(id, SEL))[bridge methodForSelector:sel];
            fn(bridge, sel);
            return @{@"ok": @YES};
        }
    }
    return @{@"ok": @YES, @"enabled": @NO, @"needsApproval": @NO};
#else
    if (@available(macOS 13.0, *)) {
        SMAppService *svc = SMAppService.mainAppService;
        if ([op isEqualToString:@"loginItem.status"]) {
            SMAppServiceStatus st = svc.status;
            return @{@"ok": @YES, @"enabled": @(st == SMAppServiceStatusEnabled), @"needsApproval": @(st == SMAppServiceStatusRequiresApproval)};
        } else if ([op isEqualToString:@"loginItem.set"]) {
            BOOL en = [dp_num(req, @"enabled") boolValue];
            NSError *err = nil;
            BOOL ok = en ? [svc registerAndReturnError:&err] : [svc unregisterAndReturnError:&err];
            SMAppServiceStatus st = svc.status;
            NSMutableDictionary *r = [NSMutableDictionary dictionaryWithDictionary:@{
                @"ok": @(ok), @"enabled": @(st == SMAppServiceStatusEnabled), @"needsApproval": @(st == SMAppServiceStatusRequiresApproval)
            }];
            if (err) r[@"error"] = err.localizedDescription;
            return r;
        } else if ([op isEqualToString:@"loginItem.openSettings"]) {
            [SMAppService openSystemSettingsLoginItems];
            return @{@"ok": @YES};
        }
    }
    return @{@"ok": @NO, @"enabled": @NO, @"needsApproval": @NO};
#endif
}

// Which Mac this is: the name its owner gave it, whether it is a laptop, the Mac it is paired
// with (the first label of that Mac's address), and this app's version.
static NSDictionary *dp_op_host_info(void) {
    NSString *name = nil;
    NSDictionary *res = dp_op_proc_run(@{
        @"path": @"/usr/sbin/scutil",
        @"args": @[@"--get", @"ComputerName"],
        @"timeoutSec": @5,
        @"maxBytes": @4096
    });
    NSString *out = [res[@"stdout"] isKindOfClass:NSString.class] ? res[@"stdout"] : @"";
    out = [out stringByTrimmingCharactersInSet:NSCharacterSet.whitespaceAndNewlineCharacterSet];
    if (out.length > 0 && out.length <= 80) name = out;
    if (!name) {
        NSString *host = NSProcessInfo.processInfo.hostName ?: @"";
        NSString *first = [host componentsSeparatedByString:@"."].firstObject ?: @"";
        name = first;
    }
    NSString *other = @"";
    NSDictionary *cfg = dp_bridge_store_read()[@"config"];
    NSDictionary *mini = [cfg isKindOfClass:NSDictionary.class] ? cfg[@"mini"] : nil;
    if ([mini isKindOfClass:NSDictionary.class] && [mini[@"hostname"] isKindOfClass:NSString.class]) {
        other = [(NSString *)mini[@"hostname"] componentsSeparatedByString:@"."].firstObject ?: @"";
    }
    NSDictionary *plist = NSBundle.mainBundle.infoDictionary;
    NSString *shortVersion = [plist[@"CFBundleShortVersionString"] isKindOfClass:NSString.class] ? plist[@"CFBundleShortVersionString"] : nil;
    NSString *build = [plist[@"CFBundleVersion"] isKindOfClass:NSString.class] ? plist[@"CFBundleVersion"] : nil;
    NSString *version = shortVersion ? (build ? [NSString stringWithFormat:@"%@ (%@)", shortVersion, build] : shortVersion) : @"";
    return @{
        @"ok": @YES,
        @"name": name ?: @"",
        @"portable": @(dp_has_internal_battery()),
        @"otherName": other,
        @"version": version
    };
}

static NSDictionary *dp_op_cli_run(NSDictionary *req) {
    NSArray *args = [req[@"args"] isKindOfClass:NSArray.class] ? req[@"args"] : @[];
    NSString *cliPath = nil;
    NSString *exePath = NSBundle.mainBundle.executablePath;
    if (exePath) {
        NSString *cand = [[exePath stringByDeletingLastPathComponent] stringByAppendingPathComponent:@"deskpilot-cli"];
        if ([NSFileManager.defaultManager isExecutableFileAtPath:cand]) cliPath = cand;
    }
    if (!cliPath) {
        NSString *envCli = NSProcessInfo.processInfo.environment[@"DESKPILOT_CLI_BIN"];
        if (envCli.length > 0 && [NSFileManager.defaultManager isExecutableFileAtPath:envCli]) cliPath = envCli;
    }
    if (!cliPath) {
        return @{@"ok": @NO, @"message": @"Bundled deskpilot-cli helper is missing."};
    }
    NSDictionary *res = dp_op_proc_run(@{
        @"path": cliPath,
        @"args": args,
        @"timeoutSec": @60,
        @"maxBytes": @4000000
    });
    NSString *outStr = res[@"stdout"];
    if (outStr.length > 0) {
        NSData *d = [outStr dataUsingEncoding:NSUTF8StringEncoding];
        id parsed = [NSJSONSerialization JSONObjectWithData:d options:0 error:nil];
        if ([parsed isKindOfClass:NSDictionary.class]) return (NSDictionary *)parsed;
    }
    NSString *errStr = res[@"stderr"];
    return @{@"ok": @NO, @"message": errStr.length > 0 ? errStr : @"CLI helper did not return JSON."};
}

#endif // TARGET_OS_OSX || TARGET_OS_MACCATALYST

// MARK: - Main JSON Dispatcher

char *dp_sys_invoke_json(const char *req_json) {
    @autoreleasepool {
        if (!req_json) return dp_json_reply(@{@"ok": @NO, @"error": @"null request"});
        NSData *data = [NSData dataWithBytes:req_json length:strlen(req_json)];
        id parsed = [NSJSONSerialization JSONObjectWithData:data options:0 error:nil];
        if (![parsed isKindOfClass:NSDictionary.class]) {
            return dp_json_reply(@{@"ok": @NO, @"error": @"request must be a JSON object"});
        }
        NSDictionary *req = (NSDictionary *)parsed;
        NSString *op = dp_str(req, @"op");
        if (!op) return dp_json_reply(@{@"ok": @NO, @"error": @"missing op"});

#if !(TARGET_OS_OSX || TARGET_OS_MACCATALYST)
        if ([op isEqualToString:@"statusItem.nextEvent"]) {
            return dp_json_reply(@{@"event": @"unsupported"});
        }
        return dp_json_reply(@{@"ok": @NO, @"error": @"unsupported"});
#else
        if ([op isEqualToString:@"power.snapshot"]) {
            return dp_json_reply(dp_op_power_snapshot());
        } else if ([op isEqualToString:@"awake.create"]) {
            return dp_json_reply(dp_op_awake_create(req));
        } else if ([op isEqualToString:@"awake.release"]) {
            return dp_json_reply(dp_op_awake_release(req));
        } else if ([op isEqualToString:@"display.mirror"]) {
            return dp_json_reply(dp_op_display_mirror(req));
        } else if ([op isEqualToString:@"display.brightness"]) {
            return dp_json_reply(dp_op_display_brightness(req));
        } else if ([op isEqualToString:@"defaults.load"]) {
            return dp_json_reply(dp_op_defaults_load());
        } else if ([op isEqualToString:@"defaults.save"]) {
            return dp_json_reply(dp_op_defaults_save(req));
        } else if ([op isEqualToString:@"defaults.saveRestore"]) {
            return dp_json_reply(dp_op_defaults_save_restore(req));
        } else if ([op isEqualToString:@"defaults.setAwakeUntil"]) {
            return dp_json_reply(dp_op_defaults_set_awake_until(req));
        } else if ([op isEqualToString:@"defaults.getAwakeUntil"]) {
            return dp_json_reply(dp_op_defaults_get_awake_until());
        } else if ([op isEqualToString:@"defaults.remove"]) {
            NSString *k = dp_str(req, @"key");
            if (k) { [dp_defaults() removeObjectForKey:k]; [dp_defaults() synchronize]; }
            return dp_json_reply(@{@"ok": @YES});
        } else if ([op isEqualToString:@"proc.run"]) {
            return dp_json_reply(dp_op_proc_run(req));
        } else if ([op isEqualToString:@"usb.boards"]) {
            return dp_json_reply(dp_op_usb_boards(req));
        } else if ([op isEqualToString:@"usb.exchange"]) {
            return dp_json_reply(dp_op_usb_exchange(req));
        } else if ([op isEqualToString:@"net.resolveIPv4"]) {
            return dp_json_reply(dp_op_net_resolve_ipv4(req));
        } else if ([op isEqualToString:@"tls.sha256"]) {
            return dp_json_reply(dp_op_tls_sha256(req));
        } else if ([op isEqualToString:@"bridge.hostInfo"]) {
            return dp_json_reply(@{
                @"ok": @YES,
                @"hostID": dp_host_uuid(),
                @"hostName": NSProcessInfo.processInfo.hostName ?: @"localhost",
                @"model": dp_hw_model()
            });
        } else if ([op isEqualToString:@"host.info"]) {
            return dp_json_reply(dp_op_host_info());
        } else if ([op isEqualToString:@"time.now"]) {
            return dp_json_reply(@{@"ok": @YES, @"epoch": @((long long)NSDate.date.timeIntervalSince1970)});
        } else if ([op isEqualToString:@"bridge.storeRead"] || [op isEqualToString:@"bridge.statusMeta"]) {
            return dp_json_reply(dp_bridge_store_read());
        } else if ([op isEqualToString:@"bridge.storeWrite"]) {
            return dp_json_reply(dp_bridge_store_write(req));
        } else if ([op isEqualToString:@"apps.running"]) {
            return dp_json_reply(dp_op_apps_running());
        } else if ([op hasPrefix:@"loginItem."]) {
            return dp_json_reply(dp_op_login_item(op, req));
        } else if ([op isEqualToString:@"cli.run"]) {
            return dp_json_reply(dp_op_cli_run(req));
        } else if ([op isEqualToString:@"statusItem.update"]) {
#if TARGET_OS_MACCATALYST
            Class bridge = dp_mac_bridge_class();
            SEL sel = NSSelectorFromString(@"updateStatusItem:");
            if (bridge && [bridge respondsToSelector:sel]) {
                void (*fn)(id, SEL, NSDictionary *) =
                    (void (*)(id, SEL, NSDictionary *))[bridge methodForSelector:sel];
                fn(bridge, sel, req);
            }
#endif
            return dp_json_reply(@{@"ok": @YES});
        } else if ([op isEqualToString:@"statusItem.nextEvent"]) {
#if TARGET_OS_MACCATALYST
            Class bridge = dp_mac_bridge_class();
            SEL sel = NSSelectorFromString(@"nextEventBlocking");
            if (bridge && [bridge respondsToSelector:sel]) {
                NSString *(*fn)(id, SEL) = (NSString *(*)(id, SEL))[bridge methodForSelector:sel];
                NSString *ev = fn(bridge, sel);
                return dp_json_reply(ev ? @{@"event": ev} : @{@"event": @"none"});
            }
#endif
            return dp_json_reply(@{@"event": @"unsupported"});
        } else if ([op isEqualToString:@"app.quit"]) {
#if TARGET_OS_MACCATALYST
            Class bridge = dp_mac_bridge_class();
            SEL sel = NSSelectorFromString(@"quitApp");
            if (bridge && [bridge respondsToSelector:sel]) {
                void (*fn)(id, SEL) = (void (*)(id, SEL))[bridge methodForSelector:sel];
                fn(bridge, sel);
            }
#endif
            return dp_json_reply(@{@"ok": @YES});
        }
        return dp_json_reply(@{@"ok": @NO, @"error": [@"unknown op: " stringByAppendingString:op]});
#endif
    }
}
