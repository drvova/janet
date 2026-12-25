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

/* The part of janetc that needs Janet itself: runs the top level of a program, which expands
 * all macros, and writes its main function as an image, along with the bytecode of all
 * functions in it. The format is described in dump.ml. */

#include "core/features.h"
#include <janet.h>
#include "core/state.h"
#include "core/util.h"
#include <stdio.h>
#include <string.h>

static const char load_main[] =
    "(fn load-main [path]"
    "  (when-let [dir (os/getenv `JANET_PATH`)] (setdyn *syspath* dir))"
    "  (def main (module/value (dofile path) 'main true))"
    "  (unless (function? main) (errorf `%s has no main function` path))"
    "  (marshal main make-image-dict))";

static FILE *open_output(const char *path) {
    FILE *file = fopen(path, "wb");
    if (!file) {
        perror(path);
        exit(1);
    }
    return file;
}

static void close_output(FILE *file, const char *path) {
    int failed = ferror(file);
    if (fclose(file) || failed) {
        perror(path);
        exit(1);
    }
}

static void dump_name(FILE *out, const uint8_t *name) {
    int32_t len = name ? janet_string_length(name) : 0;
    if (!len) fputs("anonymous", out);
    for (int32_t i = 0; i < len; i++) fputc(name[i] > ' ' && name[i] < 127 ? name[i] : '.', out);
}

static void dump_captured(FILE *out, const JanetFuncDef *def) {
    if (!def->closure_bitset) {
        fputc('?', out);
        return;
    }
    const char *separator = "";
    for (int32_t i = 0; i < def->slotcount; i++) {
        if (def->closure_bitset[i >> 5] >> (i & 31) & 1) {
            fprintf(out, "%s%d", separator, i);
            separator = ",";
        }
    }
    if (!*separator) fputc('-', out);
}

static void dump_def(FILE *out, const JanetFuncDef *def) {
    dump_name(out, def->name);
    fprintf(out, " %d ", def->slotcount);
    dump_captured(out, def);
    fputc(' ', out);
    if (!def->constants_length) fputc('-', out);
    for (int32_t i = 0; i < def->constants_length; i++) {
        if (i) fputc(',', out);
        if (janet_checktype(def->constants[i], JANET_NUMBER)) {
            double number = janet_unwrap_number(def->constants[i]);
            uint64_t bits;
            memcpy(&bits, &number, sizeof(bits));
            fprintf(out, "%llx", (unsigned long long) bits);
        } else {
            fputc('x', out);
        }
    }
    fputc(' ', out);
    for (int32_t i = 0; i < def->bytecode_length; i++) fprintf(out, "%s%x", i ? "," : "", def->bytecode[i]);
    fputc('\n', out);
}

static void dump_defs(const char *path, JanetFuncDef **defs, int32_t count) {
    FILE *out = open_output(path);
    for (int32_t i = 0; i < count; i++) {
        janet_funcdef_load(defs[i]);
        dump_def(out, defs[i]);
    }
    close_output(out, path);
}

static int dump_program(JanetTable *env, const char *source, const char *image_path, const char *dump_path) {
    Janet loader;
    if (janet_dostring(env, load_main, "janetc", &loader)) return 1;
    Janet arg = janet_cstringv(source);
    JanetFiber *fiber = janet_fiber(janet_unwrap_function(loader), 64, 1, &arg);
    fiber->env = env;
    janet_gcroot(janet_wrap_fiber(fiber));
    if (janet_loop_fiber(fiber)) return 1;
    if (!janet_checktype(fiber->last_value, JANET_BUFFER)) return 1;
    JanetBuffer *image = janet_unwrap_buffer(fiber->last_value);

    FILE *out = open_output(image_path);
    fwrite(image->data, 1, (size_t) image->count, out);
    close_output(out, image_path);

    JanetFuncDef **defs;
    int32_t count;
    janet_gcroot(janet_unmarshal_defs(image->data, (size_t) image->count, 0, janet_env_lookup(env), NULL, &defs, &count));
    dump_defs(dump_path, defs, count);
    janet_free(defs);
    return 0;
}

int main(int argc, char **argv) {
    int is_core = argc == 3 && !strcmp(argv[1], "--core");
    if (!is_core && argc != 4) {
        fprintf(stderr, "usage: %s program.janet image dump\n       %s --core dump\n", argv[0], argv[0]);
        return 2;
    }
    janet_init();
    JanetTable *env = janet_core_env(NULL);
    int status = 0;
    if (is_core) {
        dump_defs(argv[2], janet_vm.core_defs, janet_vm.core_def_count);
    } else {
        status = dump_program(env, argv[1], argv[2], argv[3]);
    }
    janet_deinit();
    return status;
}
