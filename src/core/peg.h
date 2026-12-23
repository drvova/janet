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

#ifndef JANET_PEG_H_defined
#define JANET_PEG_H_defined

#ifndef JANET_AMALG
#include "features.h"
#include <janet.h>
#include "codegen.h"
#endif

#ifdef JANET_PEG

/* Hold captured patterns and match state */
typedef struct {
    const uint8_t *text_start;
    const uint8_t *text_end;
    /* text_end can be restricted by some rules, but
       outer_text_end will always contain the real end of
       input, which we need to generate a line mapping */
    const uint8_t *outer_text_end;
    const uint32_t *bytecode;
    const Janet *constants;
    const JanetPegCode *machine_code; /* NULL if only interpreted */
    void *vm; /* &janet_vm, for machine code */
    JanetArray *captures;
    JanetBuffer *scratch;
    int32_t scratch_start;
    JanetBuffer *tags;
    JanetArray *tagged_captures;
    const Janet *extrav;
    int32_t *linemap;
    int32_t extrac;
    int32_t depth;
    int32_t linemaplen;
    int32_t has_backref;
    enum {
        PEG_MODE_NORMAL,
        PEG_MODE_ACCUMULATE
    } mode;
} PegState;

/* Allow backtrack with captures. We need
 * to save state at branches, and then reload
 * if one branch fails and try a new branch. */
typedef struct {
    int32_t cap;
    int32_t tcap;
    int32_t scratch;
} CapState;

/* Bring a pattern to machine code. Returns 0 if it stays interpreted, which is always safe. */
int janet_codegen_compile_peg(JanetPeg *peg);

/* Free machine code along with its pattern */
void janet_codegen_free_peg(JanetPeg *peg);

#ifdef JANET_CODEGEN

/* Compile a pattern that is about to be used for a text if that seems worthwhile. Only for
 * use with automatic compilation, and if there is no machine code yet. */
void janet_codegen_peg_used(JanetPeg *peg, int32_t text_length);

/* Run the rule at an index of the bytecode in machine code, with the result of
 * janet_peg_interpret. The rule must be the first one, or belong to a rule that
 * machine code leaves to janet_peg_interpret. */
const uint8_t *janet_codegen_match(const JanetPegCode *pc, uint32_t index, PegState *s, const uint8_t *text);

/* Evaluate a rule. Rules inside of it use machine code if there is some. */
const uint8_t *janet_peg_interpret(PegState *s, const uint32_t *rule, const uint8_t *text);

/* Add a capture to the captures or to the scratch buffer, and to the tagged captures */
void janet_peg_push(PegState *s, Janet capture, uint32_t tag);

/* Finish a rule after the rule inside of it has matched from text to result, with cs
 * from before that. Creates the capture, and returns 0 if there is no match after all.
 * Indexed by opcode, and NULL for rules without such a step. */
typedef int (*JanetPegEnd)(PegState *s, const uint32_t *rule, const uint8_t *text, const uint8_t *result, CapState cs);
extern const JanetPegEnd janet_peg_ends[RULE_DEBUG + 1];

#endif

#endif

#endif
