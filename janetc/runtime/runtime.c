/*
* Copyright (c) 2026 Calvin Rose
*
* Permission is hereby granted, free of charge, to any person obtaining a copy
* of this software and associated documentation files (the "Software"), to
* deal in the Software without restriction, including without limitation the
* rights to use, copy, modify, merge, publish, distribute, sublicense, and/or
* sell copies of the Software, and to permit persons to whom the Software is
* furnished to do so, subject to the following conditions:
*
* The above copyright notice and this permission notice shall be included in
* all copies or substantial portions of the Software.
*
* THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
* IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
* FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
* AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
* LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING
* FROM, OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS
* IN THE SOFTWARE.
*/

/* Linked into every executable from janetc */

#include <janetc.h>
#include "core/util.h"
#include <stdio.h>

int32_t janetc_length_of_other(Janet ds) {
    switch (janet_type(ds)) {
        default:
            return -1;
        case JANET_STRING:
        case JANET_SYMBOL:
        case JANET_KEYWORD:
            return janet_string_length(janet_unwrap_string(ds));
        case JANET_BUFFER:
            return janet_unwrap_buffer(ds)->count;
        case JANET_STRUCT:
            return janet_struct_length(janet_unwrap_struct(ds));
        case JANET_TABLE:
            return janet_unwrap_table(ds)->count;
    }
}

static void attach(JanetFuncDef **defs, int32_t def_count, const JanetNativeCode *functions, int32_t function_count) {
    if (def_count != function_count) {
        fprintf(stderr, "janetc: expected %d functions, got %d\n", function_count, def_count);
        exit(1);
    }
    for (int32_t i = 0; i < def_count; i++) defs[i]->native = functions[i];
}

void janetc_attach_core(void) {
    attach(janet_vm.core_defs, janet_vm.core_def_count, janetc_core_functions, janetc_core_function_count);
}

int janetc_main(int argc, char **argv, const unsigned char *image, size_t image_size,
                const JanetNativeCode *functions, int32_t function_count) {
    janet_init();
    JanetTable *core = janet_core_env(NULL);
    janetc_attach_core();

    JanetFuncDef **defs;
    int32_t def_count;
    Janet main = janet_unmarshal_defs(image, image_size, 0, janet_env_lookup(core), NULL, &defs, &def_count);
    janet_gcroot(main);
    attach(defs, def_count, functions, function_count);
    janet_free(defs);

    JanetArray *args = janet_array(argc);
    for (int i = 0; i < argc; i++) janet_array_push(args, janet_cstringv(argv[i]));
    JanetTable *env = janet_table(0);
    env->proto = core;
    janet_table_put(env, janet_ckeywordv("args"), janet_wrap_array(args));
    janet_gcroot(janet_wrap_table(env));
    janet_table_put(env, janet_ckeywordv("executable"), janet_cstringv(argv[0]));

    JanetFiber *fiber = janet_fiber(janet_unwrap_function(main), 64, argc, args->data);
    int status = 1;
    if (fiber) {
        fiber->env = env;
        status = janet_loop_fiber(fiber);
    } else {
        fprintf(stderr, "error: main does not take %d arguments\n", argc);
    }
    janet_deinit();
    return status;
}
