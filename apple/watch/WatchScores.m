#import "WatchScores.h"
#import "quickjs.h"

static JSModuleDef *loadModule(JSContext *ctx, const char *path, void *opaque) {
    NSString *name = @(path).lastPathComponent;
    NSURL *url = [NSBundle.mainBundle URLForResource:name withExtension:nil];
    NSString *source = url ? [NSString stringWithContentsOfURL:url encoding:NSUTF8StringEncoding error:nil] : nil;
    if (!source) {
        JS_ThrowReferenceError(ctx, "Missing score module %s", path);
        return NULL;
    }
    JSValue compiled = JS_Eval(ctx, source.UTF8String, strlen(source.UTF8String), path,
                               JS_EVAL_TYPE_MODULE | JS_EVAL_FLAG_COMPILE_ONLY);
    if (JS_IsException(compiled)) return NULL;
    JSModuleDef *module = JS_VALUE_GET_PTR(compiled);
    JS_FreeValue(ctx, compiled);
    return module;
}

static int timedOut(JSRuntime *rt, void *deadline) {
    return CFAbsoluteTimeGetCurrent() > *(CFAbsoluteTime *)deadline;
}

NSData *ACReadScore(NSString *reader, NSString *input, NSError **error) {
    JSRuntime *rt = JS_NewRuntime();
    if (!rt) return nil;
    JS_SetMemoryLimit(rt, 16 * 1024 * 1024);
    CFAbsoluteTime deadline = CFAbsoluteTimeGetCurrent() + 2;
    JS_SetInterruptHandler(rt, timedOut, &deadline);
    JS_SetModuleLoaderFunc(rt, NULL, loadModule, NULL);
    JSContext *ctx = JS_NewContext(rt);
    if (!ctx) { JS_FreeRuntime(rt); return nil; }
    const char *entry = "import './watch-scores.mjs';";
    JSValue init = JS_Eval(ctx, entry, strlen(entry), "main.mjs", JS_EVAL_TYPE_MODULE);
    JSValue global = JS_GetGlobalObject(ctx);
    JSValue function = JS_GetPropertyStr(ctx, global, reader.UTF8String);
    JSValue arg = JS_NewString(ctx, input.UTF8String);
    JSValue result = JS_Call(ctx, function, JS_UNDEFINED, 1, &arg);
    NSData *data = nil;
    if (!JS_IsException(result)) {
        JSValue json = JS_JSONStringify(ctx, result, JS_UNDEFINED, JS_UNDEFINED);
        size_t length = 0;
        const char *bytes = JS_ToCStringLen(ctx, &length, json);
        if (bytes) data = [NSData dataWithBytes:bytes length:length];
        JS_FreeCString(ctx, bytes);
        JS_FreeValue(ctx, json);
    }
    if (!data && error) {
        JSValue exception = JS_GetException(ctx);
        const char *message = JS_ToCString(ctx, exception);
        NSString *description = message ? @(message) : @"Unable to read score.";
        *error = [NSError errorWithDomain:@"ACScore" code:1 userInfo:@{NSLocalizedDescriptionKey:description}];
        JS_FreeCString(ctx, message);
        JS_FreeValue(ctx, exception);
    }
    JS_FreeValue(ctx, result);
    JS_FreeValue(ctx, arg);
    JS_FreeValue(ctx, function);
    JS_FreeValue(ctx, global);
    JS_FreeValue(ctx, init);
    JS_FreeContext(ctx);
    JS_FreeRuntime(rt);
    return data;
}
