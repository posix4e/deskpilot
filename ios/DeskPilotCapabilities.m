#import <Foundation/Foundation.h>
#import <TargetConditionals.h>
#import "../native/dp_sys.h"

#if TARGET_OS_MACCATALYST
#import <crt_externs.h>
#import <libgen.h>
#import <mach-o/dyld.h>
#import <string.h>
#import <unistd.h>

static const char *dp_symlink_flag(int argc, char **argv) {
    if (argc > 0 && argv[0]) {
        const char *slash = strrchr(argv[0], '/');
        const char *base = slash ? slash + 1 : argv[0];
        if (strcmp(base, "runners") == 0) return "--runners";
        if (strcmp(base, "silo") == 0) return "--silo";
    }
    return NULL;
}

static int dp_should_dispatch_cli(int argc, char **argv) {
    if (dp_symlink_flag(argc, argv) != NULL) return 1;
    for (int i = 1; i < argc; i++) {
        const char *a = argv[i];
        if (!a) continue;
        if (strcmp(a, "--bridge") == 0 ||
            strcmp(a, "--runners") == 0 ||
            strcmp(a, "--silo") == 0 ||
            strcmp(a, "--diagnose") == 0 ||
            strcmp(a, "--host-serve") == 0 ||
            strcmp(a, "--bridge-awake-lease") == 0) {
            return 1;
        }
    }
    return 0;
}

/// Trampoline executed before `UIApplicationMain`: when DeskPilot.app/Contents/MacOS/DeskPilot
/// is invoked via `runners`, `silo`, or CLI flags (`--bridge`, `--runners`, `--silo`, `--diagnose`,
/// `--host-serve`, `--bridge-awake-lease`), hand off directly to sibling `deskpilot-cli`.
__attribute__((constructor))
static void dp_cli_trampoline(void) {
    int *argcp = _NSGetArgc();
    char ***argvp = _NSGetArgv();
    if (!argcp || !argvp) return;
    int argc = *argcp;
    char **argv = *argvp;
    if (!dp_should_dispatch_cli(argc, argv)) return;

    char exeBuf[4096];
    uint32_t sz = sizeof(exeBuf);
    if (_NSGetExecutablePath(exeBuf, &sz) != 0) return;
    char *dir = dirname(exeBuf);
    if (!dir) return;
    char cliPath[4096];
    snprintf(cliPath, sizeof(cliPath), "%s/deskpilot-cli", dir);
    if (access(cliPath, X_OK) != 0) return;

    const char *symFlag = dp_symlink_flag(argc, argv);
    if (symFlag != NULL) {
        char **newArgv = (char **)calloc((size_t)argc + 2, sizeof(char *));
        if (!newArgv) return;
        newArgv[0] = cliPath;
        newArgv[1] = (char *)symFlag;
        for (int i = 1; i < argc; i++) newArgv[i + 1] = argv[i];
        newArgv[argc + 1] = NULL;
        execv(cliPath, newArgv);
    } else {
        execv(cliPath, argv);
    }
}
#endif

@interface LeanNativeAppCapabilities : NSObject
+ (void)run:(NSDictionary *)args answer:(void (^)(NSDictionary *))answer;
@end

@implementation LeanNativeAppCapabilities

+ (void)run:(NSDictionary *)args answer:(void (^)(NSDictionary *))answer {
    NSDictionary *payload = [args isKindOfClass:NSDictionary.class] ? args : @{};
    dispatch_async(dispatch_get_global_queue(QOS_CLASS_USER_INITIATED, 0), ^{
        NSError *err = nil;
        NSData *reqData = [NSJSONSerialization dataWithJSONObject:payload options:0 error:&err];
        NSDictionary *reply = nil;
        if (reqData) {
            NSString *reqStr = [[NSString alloc] initWithData:reqData encoding:NSUTF8StringEncoding];
            char *raw = dp_sys_invoke_json(reqStr.UTF8String ?: "{}");
            if (raw) {
                NSData *repData = [NSData dataWithBytes:raw length:strlen(raw)];
                free(raw);
                id parsed = [NSJSONSerialization JSONObjectWithData:repData options:0 error:nil];
                if ([parsed isKindOfClass:NSDictionary.class]) {
                    reply = (NSDictionary *)parsed;
                }
            }
        }
        if (!reply) {
            reply = @{@"ok": @NO, @"error": @"capability bridge error"};
        }
        dispatch_async(dispatch_get_main_queue(), ^{
            answer(reply);
        });
    });
}

@end
