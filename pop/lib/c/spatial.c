// The inner loop of spatial-master. The host still picks the two directions
// and applies the window. Accumulate in double, round once per source frame.
#include <node_api.h>
#include <math.h>
#include <stdint.h>

static void add(float *restrict l, float *restrict r, size_t n, const float *bl, const float *br,
                int start, size_t block, double wet, const float *ll, const float *lr,
                const float *rl, const float *rr, size_t taps) {
    for (int i = start < 0 ? -start : 0; i < (int)block; i++) {
        size_t j = start + i;
        if (j >= n) break;
        double a = bl[i] * wet, b = br[i] * wet;
        if (a == 0 && b == 0) continue;
        size_t count = n - j < taps ? n - j : taps;
        for (size_t k = 0; k < count; k++) {
            l[j + k] += a * ll[k] + b * rl[k];
            r[j + k] += a * lr[k] + b * rr[k];
        }
    }
}

static napi_value block(napi_env env, napi_callback_info info) {
    napi_value args[10];
    size_t count = 10, len[8];
    const float *x[8];
    double wet;
    int32_t start;
    if (napi_get_cb_info(env, info, &count, args, NULL, NULL) != napi_ok || count != 10) goto bad;
    for (int i = 0; i < 8; i++) {
        napi_typedarray_type type;
        void *p;
        if (napi_get_typedarray_info(env, args[i], &type, &len[i], &p, NULL, NULL) != napi_ok ||
            type != napi_float32_array || !p) goto bad;
        x[i] = p;
    }
    if (len[0] != len[1] || len[2] != len[3] || len[2] > 65536 ||
        len[4] != len[5] || len[4] != len[6] || len[4] != len[7] ||
        napi_get_value_int32(env, args[8], &start) != napi_ok || start < -65536 ||
        napi_get_value_double(env, args[9], &wet) != napi_ok || !isfinite(wet)) goto bad;
    add((float *)x[0], (float *)x[1], len[0], x[2], x[3], start, len[2], wet, x[4], x[5], x[6], x[7], len[4]);
    return NULL;
bad:
    napi_throw_type_error(env, NULL, "expected stereo output, stereo window, two stereo impulses, start and mix");
    return NULL;
}

NAPI_MODULE_INIT() {
    napi_value fn;
    napi_create_function(env, "add", NAPI_AUTO_LENGTH, block, NULL, &fn);
    napi_set_named_property(env, exports, "add", fn);
    return exports;
}
