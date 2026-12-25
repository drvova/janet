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

(* The C variable for a slot that is known to be a number *)
let variable slot = spf "n%d" slot

let each f slots = String.concat " " (List.map f slots)
let save = each (fun slot -> spf "%s = janet_wrap_number(%s);" (s slot) (variable slot))
let load = each (fun slot -> spf "%s = janet_unwrap_number(%s);" (variable slot) (s slot))

(* The code of a function in one or two versions. The speculative one leaves to the general one
   if an operand of arithmetic is not a number. *)
type version = {
  prefix : string;  (** Of the labels *)
  numbers : Numbers.t;
  general : Numbers.t option;  (** Where a speculative version leaves to *)
}

let general_prefix = "L"

(* Whether a comparison sets the variable truth for the branch after it. Nothing else leads to
   the branch. *)
let compared code targets pc =
  pc > 0 && (not targets.(pc))
  &&
  match (code.(pc - 1), code.(pc)) with
  | Compare (_, dst, _, _), Branch ((Truthy | Falsy), slot, _) -> dst = slot
  | _ -> false

let instruction out func code targets version ~pc ~word =
  let open Numbers in
  let line fmt = Printf.ksprintf (fun text -> if text <> "" then Buffer.add_string out ("    " ^ text ^ "\n")) fmt in
  let speculative = version.general <> None in
  let before = known_at version.numbers pc and unsaved = unsaved_at version.numbers pc in
  let after = Numbers.known_after ~speculative func code version.numbers pc in
  let known = mem before in
  let instruction = code.(pc) in
  let unsaved_after = Numbers.unsaved_after ~known_after:after unsaved instruction in
  let save_all = save (elements unsaved) in
  (* The value of a slot, and the number in one *)
  let value slot = if known slot then spf "janet_wrap_number(%s)" (variable slot) else s slot in
  let number slot = if known slot then variable slot else spf "janet_unwrap_number(%s)" (s slot) in
  let operand = function Slot slot -> number slot | Immediate n -> spf "(%d.0)" n in
  let set_number dst expression =
    if mem after dst then spf "%s = %s;" (variable dst) expression
    else spf "%s = janet_wrap_number(%s);" (s dst) expression
  in
  let out_of_line = spf "%s JANETC_SLOW(JOP_%s, %d);" save_all (opcode word) pc in
  let sets_truth = pc + 1 < Array.length code && compared code targets (pc + 1) in
  (* Go to another instruction with the given unsaved slots *)
  let go unsaved target =
    spf "%s goto %s%d;" (save (elements (lost version.numbers unsaved ~target))) version.prefix target
  in
  (* Run the instruction out of line, and go on *)
  let slow =
    let truth = match written instruction with
      | Some dst when sets_truth -> spf " truth = janet_truthy(%s);" (s dst)
      | _ -> ""
    in
    match version.general with
    | Some _ when can_leave instruction ->
        (* The variables that the general version knows have the right values already *)
        spf "%s%s goto %s%d;" out_of_line truth general_prefix (pc + 1)
    | _ ->
        let result = match written instruction with Some dst when mem after dst -> [ dst ] | _ -> [] in
        spf "%s%s %s" out_of_line truth (load result)
  in
  (* Only run the fast code if all operands are numbers *)
  let if_numbers fast =
    match List.filter (fun slot -> not (known slot)) (number_operands instruction) with
    | [] -> line "%s" fast
    | unknown ->
        let checks = List.map (fun slot -> spf "JANETC_IS_NUMBER(%s)" (s slot)) unknown in
        (* These are in variables from now on, except for one that the result replaces *)
        let learned =
          List.filter (fun slot -> mem after slot && written instruction <> Some slot) unknown
        in
        line "if (JANETC_LIKELY(%s)) { %s %s } else { %s }" (String.concat " && " checks) (load learned) fast slow
  in
  let set_truth dst expression =
    let needed = not sets_truth || read_after_branch version.numbers.live code ~pc:(pc + 1) dst in
    spf "truth = %s;%s" expression (if needed then spf " %s = janet_wrap_boolean(truth);" (s dst) else "")
  in
  let interpret = spf "{ %s JANETC_INTERPRET(%d); }" save_all pc in
  let jump target =
    if target <= pc then line "if (!JANETC_LIKELY(!JANETC_MUST_SUSPEND())) %s" interpret;
    line "%s" (go unsaved_after target)
  in
  let get ds key dst =
    if known key then spf "janetc_get_at(%s, %s, &%s)" (value ds) (variable key) (s dst)
    else spf "janetc_get(%s, %s, &%s)" (value ds) (s key) (s dst)
  in
  (match instruction with
   | Noop -> ()
   | Arith (op, dst, a, b) -> if_numbers (set_number dst (arith_expression op (number a) (operand b)))
   | Bitop (op, dst, a, b) ->
       if_numbers
         (spf "%s(%s, %s, %s, %s, %s)" (bitop_macro op)
            (if mem after dst then variable dst else s dst)
            (number a) (operand b) slow
            (if mem after dst then "JANETC_NUMBER" else "janet_wrap_number"))
   | Bnot (dst, src) ->
       if_numbers (set_number dst (spf "~janet_unwrap_integer(%s)" (value src)))
   | Compare (((Equal | Not_equal) as op), dst, a, b) ->
       let equal =
         match b with
         | Immediate _ when known a -> spf "%s == %s" (number a) (operand b)
         | Immediate _ -> spf "(JANETC_IS_NUMBER(%s) && %s == %s)" (s a) (number a) (operand b)
         | Slot b when known a && known b -> spf "%s == %s" (number a) (number b)
         | Slot b -> spf "janetc_equals(%s, %s)" (value a) (value b)
       in
       line "%s" (set_truth dst (spf "%s(%s)" (if op = Equal then "" else "!") equal))
   | Compare (op, dst, a, b) ->
       if_numbers
         (set_truth dst (spf "%s %s %s" (number a) (comparison_operator op) (operand b)))
   | Move { dst; src } ->
       if known src then line "%s" (set_number dst (variable src)) else line "%s = %s;" (s dst) (s src)
   | Jump target -> jump target
   | Branch (condition, slot, target) ->
       let compared = compared code targets pc in
       let test =
         match condition with
         | Truthy when compared -> "truth"
         | Falsy when compared -> "!truth"
         | Truthy -> spf "janet_truthy(%s)" (value slot)
         | Falsy -> spf "!janet_truthy(%s)" (value slot)
         | Nil -> spf "janet_checktype(%s, JANET_NIL)" (value slot)
         | Not_nil -> spf "!janet_checktype(%s, JANET_NIL)" (value slot)
       in
       line "if (%s) {" test;
       jump target;
       line "}"
   | Load_nil dst -> line "%s = janet_wrap_nil();" (s dst)
   | Load_boolean (dst, value) -> line "%s = janet_wrap_%b();" (s dst) value
   | Load_integer (dst, value) -> line "%s" (set_number dst (spf "%d.0" value))
   | Load_constant (dst, index) -> (
       match func.constants.(index) with
       | Number number when Float.is_finite number -> line "%s" (set_number dst (spf "%h" number))
       | Number _ ->
           line "%s" (set_number dst (spf "janet_unwrap_number(func->def->constants[%d])" index))
       | Other -> line "%s = func->def->constants[%d];" (s dst) index)
   | Load_self dst -> line "%s = janet_wrap_function(func);" (s dst)
   | Load_upvalue { dst; env; index } ->
       line "JANETC_UPVALUE(%d, %d, %s)" env index interpret;
       line "%s = *upvalue;" (s dst)
   | Set_upvalue { src; env; index } ->
       line "JANETC_UPVALUE(%d, %d, %s)" env index interpret;
       line "*upvalue = %s;" (value src)
   | Typecheck (slot, types) ->
       if not (types land 1 <> 0 && known slot) then
         line "if (!janet_checktypes(%s, %d)) { %s }" (value slot) types out_of_line;
       if mem after slot && not (known slot) then line "%s" (load [ slot ])
   | Push slots ->
       (match skipped_call code pc with
        | Some (key, dst, callee) when not targets.(pc + 1) ->
            line "if (fiber->stacktop == fiber->stackstart && %s) { %s }" (get callee key dst)
              (go (with_slot unsaved dst false) (pc + 2))
        | _ -> ());
       line "if (JANETC_LIKELY(fiber->stacktop + %d <= fiber->capacity)) {" (List.length slots);
       List.iter (fun slot -> line "    fiber->data[fiber->stacktop++] = %s;" (value slot)) slots;
       line "} else { %s }" out_of_line
   | Call { callee; _ } ->
       line "%s" save_all;
       line "JANETC_CALL(%d, %s);" pc (value callee)
   | Tailcall callee ->
       line "if (janetc_replace(fiber, %s)) JANETC_CONTINUE_FRAME();" (value callee);
       line "%s" save_all;
       line "return janet_vm_native_tailcall(fiber, code + %d);" pc
   | Return slot ->
       let result = match slot with Some slot -> value slot | None -> "janet_wrap_nil()" in
       line "if (janetc_leave(fiber, %s)) JANETC_CONTINUE_FRAME();" result;
       line "%s" save_all;
       line "return janet_vm_native_return(fiber, code + %d, %s);" pc result
   | Lookup (_, dst, ds, key) -> line "if (!JANETC_LIKELY(%s)) { %s }" (get ds key dst) out_of_line
   | Get_index (dst, ds, index) ->
       line "if (!JANETC_LIKELY(janetc_get_index(%s, %d, &%s))) { %s }" (value ds) index (s dst) out_of_line
   | Put (ds, key, item) ->
       let name, key = if known key then ("janetc_put_at", variable key) else ("janetc_put", s key) in
       line "if (!JANETC_LIKELY(%s(%s, %s, %s))) { %s }" name (value ds) key (value item) out_of_line
   | Put_index (ds, index, item) ->
       line "if (!JANETC_LIKELY(janetc_put_index(%s, %d, %s))) { %s }" (value ds) index (value item) out_of_line
   | Next (dst, ds, key) ->
       (* Only the interpreter can switch to another fiber *)
       line "if (!janetc_next(%s, %s, &%s)) {" (value ds) (value key) (s dst);
       line "    if (janet_checktype(%s, JANET_FIBER)) %s" (value ds) interpret;
       line "    %s" out_of_line;
       line "}"
   | Length (dst, ds) ->
       line "if (JANETC_LIKELY((length = janetc_length(%s)) >= 0)) { %s } else { %s }" (value ds)
         (set_number dst "length") slow
   | Out_of_line _ | Creates_closure _ -> line "%s" out_of_line
   | Interpreted _ | Raise _ -> line "%s" interpret);
  if List.mem (pc + 1) (successors ~pc instruction) then
    line "%s" (save (elements (lost version.numbers unsaved_after ~target:(pc + 1))))

(* Names in C comments only tell a reader where the code comes from *)
let comment name =
  String.map (function ('a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '?' | '!') as c -> c | _ -> '.') name

(* Whether each instruction is between a jump backwards and its target *)
let in_loop code =
  let inside = Array.make (Array.length code) false in
  Array.iteri
    (fun pc -> function
      | (Jump target | Branch (_, _, target)) when target <= pc ->
          Array.fill inside target (pc - target + 1) true
      | _ -> ())
    code;
  inside

(* The general version, and a speculative one if that saves checks of operands in a loop *)
let versions func code =
  let numbers = Numbers.analyse ~speculative:false func code in
  let general = { prefix = general_prefix; numbers; general = None } in
  let inside = in_loop code in
  if not (Array.mem true inside) then [ general ]
  else
    let speculative = Numbers.analyse ~speculative:true func code in
    let gains pc =
      inside.(pc) && numbers.known.(pc) <> None
      && List.exists
           Numbers.(fun slot -> mem (known_at speculative pc) slot && not (mem (known_at numbers pc) slot))
           (Numbers.number_operands code.(pc))
    in
    if List.exists gains (List.init (Array.length code) Fun.id) then
      [ { prefix = "S"; numbers = speculative; general = Some numbers }; general ]
    else [ general ]

(* Where to go on at an instruction: loads the variables of a version, whose speculation has to
   hold for the numbers in the frame *)
let entry versions pc =
  let one version =
    let known = Numbers.elements (Numbers.known_at version.numbers pc) in
    let enter = spf "%s goto %s%d;" (load known) version.prefix pc in
    match version.general with
    | None -> enter
    | Some general -> (
        let assumed = Numbers.(elements (diff (known_at version.numbers pc) (known_at general pc))) in
        match List.map (fun slot -> spf "JANETC_IS_NUMBER(%s)" (s slot)) assumed with
        | [] -> enter
        | checks -> spf "if (%s) { %s }" (String.concat " && " checks) enter)
  in
  (* Nothing comes after a version that can always be entered *)
  let rec all = function
    | [] -> []
    | version :: rest ->
        let text = one version in
        if String.length text > 2 && String.sub text 0 2 = "if" then text :: all rest else [ text ]
  in
  String.concat " " (all versions)

let func out index func =
  let code = Array.mapi (fun pc word -> decode ~pc word) func.words in
  let versions = versions func code in
  let reachable pc = (List.hd versions).numbers.known.(pc) <> None in
  let entries = List.filter reachable (entries code) in
  let targets = Array.make (Array.length code) false in
  let mark pc = targets.(pc) <- true in
  List.iter mark entries;
  Array.iter (function Jump t | Branch (_, _, t) -> mark t | _ -> ()) code;
  let add fmt = Printf.bprintf out fmt in
  add "\n/* %s */\nstatic int f%d(JanetFiber *fiber, JanetFunction *func, uint32_t *pc) {\n"
    (comment func.name) index;
  let continues = function Call _ | Tailcall _ | Return _ -> true | _ -> false in
  let pcs = List.init (Array.length code) Fun.id in
  let has_start = List.exists (fun pc -> reachable pc && continues code.(pc)) pcs in
  add "    JANETC_BEGIN\n";
  let variables =
    let assigned version all pc =
      let speculative = version.general <> None in
      if reachable pc then
        Numbers.(union all (union (known_at version.numbers pc)
                              (known_after ~speculative func code version.numbers pc)))
      else all
    in
    List.fold_left
      (fun all version -> List.fold_left (assigned version) all pcs)
      (Bytes.make func.slot_count '\000') versions
  in
  (match Numbers.elements variables with
   | [] -> ()
   | slots -> 
       add "    double %s;\n" (String.concat ", " (List.map (fun slot -> variable slot ^ " = 0") slots));
       (* Some are only written *)
       add "    %s\n" (each (fun slot -> spf "(void) %s;" (variable slot)) slots));
  add "%s    switch (pc - code) {\n" (if has_start then "start:\n" else "");
  add "        default: return JANET_NATIVE_INTERPRET;\n";
  List.iter (fun pc -> add "        case %d: %s\n" pc (entry versions pc)) entries;
  add "    }\n";
  let speculates = List.length versions > 1 in
  List.iter
    (fun version ->
      Array.iteri
        (fun pc word ->
          (* Instructions that nothing leads to need no code *)
          if reachable pc then begin
            let skipped_to = pc > 1 && Numbers.skipped_call code (pc - 2) <> None in
            let left_to =
              speculates && version.general = None && pc > 0
              && Numbers.can_leave code.(pc - 1)
            in
            if targets.(pc) || skipped_to || left_to then add "%s%d: JANETC_LABEL\n" version.prefix pc;
            instruction out func code targets version ~pc ~word
          end)
        func.words)
    versions;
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
