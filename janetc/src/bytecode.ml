(* Janet bytecode as OCaml values.

   One instruction word is, from the highest byte to the lowest:
     C B A op,  or  D D D op,  or  E E A op
   See enum JanetOpCode in janet.h and the interpreter in vm.c. *)

type slot = int
type operand = Slot of slot | Immediate of int
type arith = Add | Subtract | Multiply | Divide | Divide_floor | Modulo | Remainder
type bitop = Band | Bor | Bxor | Shift_left | Shift_right | Shift_right_unsigned
type comparison = Less | Less_equal | Greater | Greater_equal | Equal | Not_equal
type condition = Truthy | Falsy | Nil | Not_nil
type getter = In | Get

type instruction =
  | Noop
  | Arith of arith * slot * slot * operand
  | Bitop of bitop * slot * slot * operand
  | Bnot of slot * slot
  | Compare of comparison * slot * slot * operand
  | Move of { dst : slot; src : slot }
  | Jump of int
  | Branch of condition * slot * int  (** target if the condition holds *)
  | Load_nil of slot
  | Load_boolean of slot * bool
  | Load_integer of slot * int
  | Load_constant of slot * int
  | Load_self of slot
  | Load_upvalue of { dst : slot; env : int; index : int }
  | Set_upvalue of { src : slot; env : int; index : int }
  | Typecheck of slot * int
  | Push of slot list
  | Call of { dst : slot; callee : slot }
  | Tailcall of slot
  | Return of slot option
  | Lookup of getter * slot * slot * slot
  | Get_index of slot * slot * int
  | Put of slot * slot * slot
  | Put_index of slot * int * slot  (** data structure, index, value *)
  | Next of slot * slot * slot
  | Length of slot * slot
  | Out_of_line of { dst : slot option; reads : slot list }  (** Run by janet_vm_ops *)
  | Creates_closure of slot
  | Interpreted of { dst : slot; reads : slot list }  (** Run by the interpreter *)
  | Raise of slot  (** Run by the interpreter, never goes on *)

(* In the order of enum JanetOpCode. The generated C checks that the numbers agree. *)
let opcode_names =
  [| "NOOP"; "ERROR"; "TYPECHECK"; "RETURN"; "RETURN_NIL"; "ADD_IMMEDIATE"; "ADD";
     "SUBTRACT_IMMEDIATE"; "SUBTRACT"; "MULTIPLY_IMMEDIATE"; "MULTIPLY"; "DIVIDE_IMMEDIATE";
     "DIVIDE"; "DIVIDE_FLOOR"; "MODULO"; "REMAINDER"; "BAND"; "BOR"; "BXOR"; "BNOT";
     "SHIFT_LEFT"; "SHIFT_LEFT_IMMEDIATE"; "SHIFT_RIGHT"; "SHIFT_RIGHT_IMMEDIATE";
     "SHIFT_RIGHT_UNSIGNED"; "SHIFT_RIGHT_UNSIGNED_IMMEDIATE"; "MOVE_FAR"; "MOVE_NEAR"; "JUMP";
     "JUMP_IF"; "JUMP_IF_NOT"; "JUMP_IF_NIL"; "JUMP_IF_NOT_NIL"; "GREATER_THAN";
     "GREATER_THAN_IMMEDIATE"; "LESS_THAN"; "LESS_THAN_IMMEDIATE"; "EQUALS";
     "EQUALS_IMMEDIATE"; "COMPARE"; "LOAD_NIL"; "LOAD_TRUE"; "LOAD_FALSE"; "LOAD_INTEGER";
     "LOAD_CONSTANT"; "LOAD_UPVALUE"; "LOAD_SELF"; "SET_UPVALUE"; "CLOSURE"; "PUSH"; "PUSH_2";
     "PUSH_3"; "PUSH_ARRAY"; "CALL"; "TAILCALL"; "RESUME"; "SIGNAL"; "PROPAGATE"; "IN"; "GET";
     "PUT"; "GET_INDEX"; "PUT_INDEX"; "LENGTH"; "MAKE_ARRAY"; "MAKE_BUFFER"; "MAKE_STRING";
     "MAKE_STRUCT"; "MAKE_TABLE"; "MAKE_TUPLE"; "MAKE_BRACKET_TUPLE"; "GREATER_THAN_EQUAL";
     "LESS_THAN_EQUAL"; "NEXT"; "NOT_EQUALS"; "NOT_EQUALS_IMMEDIATE"; "CANCEL" |]

(* Sign extend the lowest bits *)
let signed bits n = if n land (1 lsl (bits - 1)) <> 0 then n - (1 lsl bits) else n

(* The breakpoint bit is part of the opcode, so a word with one is unknown here. *)
let opcode word =
  let op = word land 0xFF in
  if op >= Array.length opcode_names then failwith (Printf.sprintf "unknown instruction 0x%08x" word);
  opcode_names.(op)

let decode ~pc word =
  let a = (word lsr 8) land 0xFF
  and b = (word lsr 16) land 0xFF
  and c = word lsr 24
  and d = word lsr 8
  and e = word lsr 16 in
  let cs = Immediate (signed 8 c) and es = signed 16 e in
  let c' = Slot c in
  match opcode word with
  | "NOOP" -> Noop
  | "ERROR" -> Raise a
  | "TYPECHECK" -> Typecheck (a, e)
  | "RETURN" -> Return (Some d)
  | "RETURN_NIL" -> Return None
  | "ADD_IMMEDIATE" -> Arith (Add, a, b, cs)
  | "ADD" -> Arith (Add, a, b, c')
  | "SUBTRACT_IMMEDIATE" -> Arith (Subtract, a, b, cs)
  | "SUBTRACT" -> Arith (Subtract, a, b, c')
  | "MULTIPLY_IMMEDIATE" -> Arith (Multiply, a, b, cs)
  | "MULTIPLY" -> Arith (Multiply, a, b, c')
  | "DIVIDE_IMMEDIATE" -> Arith (Divide, a, b, cs)
  | "DIVIDE" -> Arith (Divide, a, b, c')
  | "DIVIDE_FLOOR" -> Arith (Divide_floor, a, b, c')
  | "MODULO" -> Arith (Modulo, a, b, c')
  | "REMAINDER" -> Arith (Remainder, a, b, c')
  | "BAND" -> Bitop (Band, a, b, c')
  | "BOR" -> Bitop (Bor, a, b, c')
  | "BXOR" -> Bitop (Bxor, a, b, c')
  | "BNOT" -> Bnot (a, e)
  | "SHIFT_LEFT" -> Bitop (Shift_left, a, b, c')
  | "SHIFT_LEFT_IMMEDIATE" -> Bitop (Shift_left, a, b, cs)
  | "SHIFT_RIGHT" -> Bitop (Shift_right, a, b, c')
  | "SHIFT_RIGHT_IMMEDIATE" -> Bitop (Shift_right, a, b, cs)
  | "SHIFT_RIGHT_UNSIGNED" -> Bitop (Shift_right_unsigned, a, b, c')
  | "SHIFT_RIGHT_UNSIGNED_IMMEDIATE" -> Bitop (Shift_right_unsigned, a, b, cs)
  | "MOVE_FAR" -> Move { dst = e; src = a }
  | "MOVE_NEAR" -> Move { dst = a; src = e }
  | "JUMP" -> Jump (pc + signed 24 d)
  | "JUMP_IF" -> Branch (Truthy, a, pc + es)
  | "JUMP_IF_NOT" -> Branch (Falsy, a, pc + es)
  | "JUMP_IF_NIL" -> Branch (Nil, a, pc + es)
  | "JUMP_IF_NOT_NIL" -> Branch (Not_nil, a, pc + es)
  | "GREATER_THAN" -> Compare (Greater, a, b, c')
  | "GREATER_THAN_IMMEDIATE" -> Compare (Greater, a, b, cs)
  | "GREATER_THAN_EQUAL" -> Compare (Greater_equal, a, b, c')
  | "LESS_THAN" -> Compare (Less, a, b, c')
  | "LESS_THAN_IMMEDIATE" -> Compare (Less, a, b, cs)
  | "LESS_THAN_EQUAL" -> Compare (Less_equal, a, b, c')
  | "EQUALS" -> Compare (Equal, a, b, c')
  | "EQUALS_IMMEDIATE" -> Compare (Equal, a, b, cs)
  | "NOT_EQUALS" -> Compare (Not_equal, a, b, c')
  | "NOT_EQUALS_IMMEDIATE" -> Compare (Not_equal, a, b, cs)
  | "COMPARE" -> Out_of_line { dst = Some a; reads = [ b; c ] }
  | "LOAD_NIL" -> Load_nil d
  | "LOAD_TRUE" -> Load_boolean (d, true)
  | "LOAD_FALSE" -> Load_boolean (d, false)
  | "LOAD_INTEGER" -> Load_integer (a, es)
  | "LOAD_CONSTANT" -> Load_constant (a, e)
  | "LOAD_UPVALUE" -> Load_upvalue { dst = a; env = b; index = c }
  | "LOAD_SELF" -> Load_self d
  | "SET_UPVALUE" -> Set_upvalue { src = a; env = b; index = c }
  | "CLOSURE" -> Creates_closure a
  | "PUSH" -> Push [ d ]
  | "PUSH_2" -> Push [ a; e ]
  | "PUSH_3" -> Push [ a; b; c ]
  | "PUSH_ARRAY" -> Out_of_line { dst = None; reads = [ d ] }
  | "CALL" -> Call { dst = a; callee = e }
  | "TAILCALL" -> Tailcall d
  | "RESUME" | "PROPAGATE" | "CANCEL" -> Interpreted { dst = a; reads = [ b; c ] }
  | "SIGNAL" -> Interpreted { dst = a; reads = [ b ] }
  | "IN" -> Lookup (In, a, b, c)
  | "GET" -> Lookup (Get, a, b, c)
  | "PUT" -> Put (a, b, c)
  | "GET_INDEX" -> Get_index (a, b, c)
  | "PUT_INDEX" -> Put_index (a, c, b)
  | "LENGTH" -> Length (a, e)
  | "NEXT" -> Next (a, b, c)
  | "MAKE_ARRAY" | "MAKE_BUFFER" | "MAKE_STRING" | "MAKE_STRUCT" | "MAKE_TABLE" | "MAKE_TUPLE"
  | "MAKE_BRACKET_TUPLE" ->
      Out_of_line { dst = Some d; reads = [] }
  | name -> failwith ("no translation for instruction " ^ name)

(* Where control can go from the instruction at pc *)
let successors ~pc = function
  | Jump target -> [ target ]
  | Branch (_, _, target) -> [ pc + 1; target ]
  | Return _ | Tailcall _ | Raise _ -> []
  | _ -> [ pc + 1 ]

type constant = Number of float | Other

type func = {
  name : string;
  slot_count : int;
  captured : int list option;  (** Slots that closures can change, None if not recorded *)
  constants : constant array;
  words : int array;
}
