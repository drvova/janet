(* Writes the C code. Each Janet function becomes a C function with the interface of
   JanetNativeCode in janet.h, which works on the same stack frame as the interpreter. The
   macros that the code uses are in runtime/janetc.h. *)

open Bytecode

let spf = Printf.sprintf

(* A slot, given as an int for any type of index *)
let s slot = spf "stack[%d]" slot

let arith_expression op x y =
  match op with
  | Add -> spf "%s + %s" x y
  | Subtract -> spf "%s - %s" x y
  | Multiply -> spf "%s * %s" x y
  | Divide -> spf "%s / %s" x y
  | Divide_floor -> spf "floor(%s / %s)" x y
  | Modulo -> spf "janetc_modulo(%s, %s)" x y
  | Remainder -> spf "janetc_remainder(%s, %s)" x y

let bitop_macro = function
  | Band -> "JANETC_BAND"
  | Bor -> "JANETC_BOR"
  | Bxor -> "JANETC_BXOR"
  | Shift_left -> "JANETC_SHIFT_LEFT"
  | Shift_right -> "JANETC_SHIFT_RIGHT"
  | Shift_right_unsigned -> "JANETC_SHIFT_RIGHT_UNSIGNED"

let comparison_operator = function
  | Less -> "<"
  | Less_equal -> "<="
  | Greater -> ">"
  | Greater_equal -> ">="
  | Equal -> "=="
  | Not_equal -> "!="

(* Instructions after which the interpreter, or the function that was called, hands control
   back to the next one *)
let returns_later = function Call _ | Interpreted _ | Next _ -> true | _ -> false

(* Instructions at which the code can start: the first one, those after a transfer of control,
   and jumps backwards, where the interpreter can suspend the fiber *)
let entries code =
  let is_entry pc instruction =
    pc = 0
    || returns_later code.(pc - 1)
    || match instruction with
       | Jump target | Branch (_, _, target) -> target <= pc
       | _ -> false
  in
  List.filter (fun pc -> is_entry pc code.(pc)) (List.init (Array.length code) Fun.id)

(* What comes right after an instruction, which nothing else leads to, and allows shorter code *)
type followed_by =
  | Branch_on of slot  (** Needs the variable truth *)
  | Call_with of { dst : slot; callee : slot; after : int }
  | Anything

let instruction out func ~pc ~word ~facts ~compared ~followed_by instruction =
  let line fmt = Printf.ksprintf (fun text -> Buffer.add_string out ("    " ^ text ^ "\n")) fmt in
  let known slot = Numbers.holds facts slot in
  let number slot = spf "janet_unwrap_number(%s)" (s slot) in
  let operand = function Slot slot -> number slot | Immediate n -> spf "(%d.0)" n in
  let slow = spf "JANETC_SLOW(JOP_%s, %d);" (opcode word) pc in
  (* Only run the fast code if all operands are numbers *)
  let if_numbers ?(after_slow = "") operands fast =
    let unknown =
      List.sort_uniq compare
        (List.filter_map (function Slot slot when not (known slot) -> Some slot | _ -> None) operands)
    in
    match unknown with
    | [] -> line "%s" fast
    | slots ->
        let checks = List.map (fun slot -> spf "JANETC_IS_NUMBER(%s)" (s slot)) slots in
        line "if (%s) { %s } else { %s%s }" (String.concat " && " checks) fast slow after_slow
  in
  let jump target =
    if target <= pc then line "JANETC_LOOP(%d);" pc;
    line "goto L%d;" target
  in
  match instruction with
  | Noop -> ()
  | Arith (op, dst, a, b) ->
      if_numbers [ Slot a; b ]
        (spf "%s = janet_wrap_number(%s);" (s dst) (arith_expression op (number a) (operand b)))
  | Bitop (op, dst, a, b) ->
      if_numbers [ Slot a; b ]
        (spf "%s(%s, %s, %s, %s)" (bitop_macro op) (s dst) (number a) (operand b) slow)
  | Bnot (dst, src) ->
      if_numbers [ Slot src ]
        (spf "%s = janet_wrap_integer(~janet_unwrap_integer(%s));" (s dst) (s src))
  | Compare (((Equal | Not_equal) as op), dst, a, b) ->
      let equal =
        match b with
        | Immediate _ when known a -> spf "%s == %s" (number a) (operand b)
        | Immediate _ -> spf "(JANETC_IS_NUMBER(%s) && %s == %s)" (s a) (number a) (operand b)
        | Slot b when known a && known b -> spf "%s == %s" (number a) (number b)
        | Slot b -> spf "janetc_equals(%s, %s)" (s a) (s b)
      in
      line "truth = %s(%s);" (if op = Equal then "" else "!") equal;
      line "%s = janet_wrap_boolean(truth);" (s dst)
  | Compare (op, dst, a, b) ->
      if_numbers [ Slot a; b ]
        (spf "truth = %s %s %s; %s = janet_wrap_boolean(truth);" (number a) (comparison_operator op)
           (operand b) (s dst))
        ~after_slow:(if followed_by = Branch_on dst then spf " truth = janet_truthy(%s);" (s dst) else "")
  | Move { dst; src } -> line "%s = %s;" (s dst) (s src)
  | Jump target -> jump target
  | Branch (condition, slot, target) ->
      let test =
        match condition with
        | Truthy when compared -> "truth"
        | Falsy when compared -> "!truth"
        | Truthy -> spf "janet_truthy(%s)" (s slot)
        | Falsy -> spf "!janet_truthy(%s)" (s slot)
        | Nil -> spf "janet_checktype(%s, JANET_NIL)" (s slot)
        | Not_nil -> spf "!janet_checktype(%s, JANET_NIL)" (s slot)
      in
      line "if (%s) {" test;
      jump target;
      line "}"
  | Load_nil dst -> line "%s = janet_wrap_nil();" (s dst)
  | Load_boolean (dst, value) -> line "%s = janet_wrap_%b();" (s dst) value
  | Load_integer (dst, value) -> line "%s = janet_wrap_integer(%d);" (s dst) value
  | Load_constant (dst, index) -> (
      match func.constants.(index) with
      | Number value when Float.is_finite value -> line "%s = janet_wrap_number(%h);" (s dst) value
      | Number _ | Other -> line "%s = func->def->constants[%d];" (s dst) index)
  | Load_self dst -> line "%s = janet_wrap_function(func);" (s dst)
  | Load_upvalue { dst; env; index } ->
      line "JANETC_UPVALUE(%d, %d, %d);" pc env index;
      line "%s = *upvalue;" (s dst)
  | Set_upvalue { src; env; index } ->
      line "JANETC_UPVALUE(%d, %d, %d);" pc env index;
      line "*upvalue = %s;" (s src)
  | Typecheck (slot, types) ->
      if not (types land 1 <> 0 && known slot) then
        line "if (!janet_checktypes(%s, %d)) { %s }" (s slot) types slow
  | Push slots ->
      (match (followed_by, slots) with
       | Call_with { dst; callee; after }, [ key ] ->
           (* Calling a data structure looks up the argument *)
           line "if (fiber->stacktop == fiber->stackstart && janetc_get(%s, %s, &%s)) goto L%d;"
             (s callee) (s key) (s dst) after
       | _ -> ());
      line "if (fiber->stacktop + %d <= fiber->capacity) {" (List.length slots);
      List.iter (fun slot -> line "    fiber->data[fiber->stacktop++] = %s;" (s slot)) slots;
      line "} else { %s }" slow
  | Call { callee; _ } -> line "JANETC_CALL(%d, %s);" pc (s callee)
  | Tailcall callee -> line "JANETC_TAILCALL(%d, %s);" pc (s callee)
  | Return value ->
      let value = match value with Some slot -> s slot | None -> "janet_wrap_nil()" in
      line "JANETC_RETURN(%d, %s);" pc value
  | Lookup (_, dst, ds, key) ->
      line "if (!janetc_get(%s, %s, &%s)) { %s }" (s ds) (s key) (s dst) slow
  | Get_index (dst, ds, index) ->
      line "if (!janetc_get_index(%s, %d, &%s)) { %s }" (s ds) index (s dst) slow
  | Put (ds, key, value) ->
      line "if (!janetc_put(%s, %s, %s)) { %s }" (s ds) (s key) (s value) slow
  | Put_index (ds, index, value) ->
      line "if (!janetc_put_index(%s, %d, %s)) { %s }" (s ds) index (s value) slow
  | Next (dst, ds, key) ->
      (* Only the interpreter can switch to another fiber *)
      line "if (!janetc_next(%s, %s, &%s)) {" (s ds) (s key) (s dst);
      line "    if (janet_checktype(%s, JANET_FIBER)) JANETC_INTERPRET(%d);" (s ds) pc;
      line "    %s" slow;
      line "}"
  | Length (dst, ds) -> line "if (!janetc_length(%s, &%s)) { %s }" (s ds) (s dst) slow
  | Out_of_line _ | Creates_closure _ -> line "%s" slow
  | Interpreted _ | Raise -> line "JANETC_INTERPRET(%d);" pc

(* Names in C comments only tell a reader where the code comes from *)
let comment name =
  String.map (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '?' | '!') as c -> c | _ -> '.') name

let func out index func =
  let code = Array.mapi (fun pc word -> decode ~pc word) func.words in
  let facts = Numbers.analyse func code in
  let entries = List.filter (fun pc -> facts.(pc) <> None) (entries code) in
  let targets = Array.make (Array.length code) false in
  let mark pc = targets.(pc) <- true in
  List.iter mark entries;
  Array.iter (function Jump t | Branch (_, _, t) -> mark t | _ -> ()) code;
  let followed_by pc =
    if pc + 1 >= Array.length code || targets.(pc + 1) then Anything
    else
      match code.(pc + 1) with
      | Branch ((Truthy | Falsy), slot, _) -> Branch_on slot
      | Call { dst; callee } -> Call_with { dst; callee; after = pc + 2 }
      | _ -> Anything
  in
  let compared pc =
    pc > 0
    && match (code.(pc - 1), followed_by (pc - 1)) with
       | Compare (_, dst, _, _), Branch_on slot -> dst = slot
       | _ -> false
  in
  let add fmt = Printf.bprintf out fmt in
  add "\n/* %s */\nstatic int f%d(JanetFiber *fiber, JanetFunction *func, uint32_t *pc) {\n"
    (comment func.name) index;
  let continues = function Call _ | Tailcall _ | Return _ -> true | _ -> false in
  let has_start = List.exists (fun pc -> facts.(pc) <> None && continues code.(pc)) (List.init (Array.length code) Fun.id) in
  add "    JANETC_BEGIN\n%s    switch (pc - code) {\n" (if has_start then "start:\n" else "");
  add "        default: return JANET_NATIVE_INTERPRET;\n";
  List.iter (fun pc -> add "        case %d: goto L%d;\n" pc pc) entries;
  add "    }\n";
  Array.iteri
    (fun pc word ->
      (* Instructions that nothing leads to have no facts, and need no code *)
      match facts.(pc) with
      | None -> ()
      | Some facts ->
          if targets.(pc) then add "L%d:;\n" pc;
          instruction out func ~pc ~word ~facts ~compared:(compared pc) ~followed_by:(followed_by pc)
            code.(pc))
    func.words;
  add "}\n"

let bytes out name data =
  Printf.bprintf out "\nstatic const unsigned char %s[] = {" name;
  String.iteri
    (fun i c -> Printf.bprintf out "%s%d," (if i mod 32 = 0 then "\n" else "") (Char.code c))
    data;
  Buffer.add_string out "\n};\n"

let header out =
  Buffer.add_string out "/* Generated by janetc */\n#include \"janetc.h\"\n\n";
  Array.iteri
    (fun number name -> Printf.bprintf out "JANETC_CHECK_OPCODE(JOP_%s, %d);\n" name number)
    opcode_names;
  Printf.bprintf out "JANETC_CHECK_OPCODE(JOP_INSTRUCTION_COUNT, %d);\n" (Array.length opcode_names)

(* All functions, and a table of them with the given linkage and name *)
let functions out ~table funcs =
  List.iteri (func out) funcs;
  Printf.bprintf out "\n%s[] = {\n" table;
  List.iteri (fun index _ -> Printf.bprintf out "    f%d,\n" index) funcs;
  Buffer.add_string out "};\n"

let program ~image funcs =
  let out = Buffer.create 65536 in
  header out;
  functions out ~table:"static const JanetNativeCode functions" funcs;
  bytes out "image" image;
  Printf.bprintf out
    "\nint main(int argc, char **argv) {\n\
    \    return janetc_main(argc, argv, image, sizeof(image), functions, %d);\n}\n"
    (List.length funcs);
  Buffer.contents out

let core funcs =
  let out = Buffer.create 65536 in
  header out;
  functions out ~table:"const JanetNativeCode janetc_core_functions" funcs;
  Printf.bprintf out "const int32_t janetc_core_function_count = %d;\n" (List.length funcs);
  Buffer.contents out
