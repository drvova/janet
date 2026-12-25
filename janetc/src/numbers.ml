(* Decides which slots are kept in C variables instead of the stack frame: those that certainly
   hold a number at an instruction. Two forward data flow analyses find them, and the ones among
   them that the frame does not have yet.

   A number stays valid when the function goes on after a call, or after another fiber ran:
   only closures can change the slots of a suspended function, and captured slots are left out. *)

open Bytecode

type slots = Bytes.t (* A set, with one byte for each slot *)

let mem slots slot = Bytes.get slots slot = '\001'
let with_slot slots slot present =
  let slots = Bytes.copy slots in
  Bytes.set slots slot (if present then '\001' else '\000');
  slots

let elements slots = List.filter (mem slots) (List.init (Bytes.length slots) Fun.id)
let combine f a b = Bytes.mapi (fun i x -> if f (x = '\001') (mem b i) then '\001' else '\000') a
let inter = combine ( && )
let union = combine ( || )
let diff = combine (fun x y -> x && not y)

type t = {
  known : slots option array;  (** Before each instruction, or None if nothing leads to it *)
  unsaved : slots option array;  (** The known slots with an outdated value in the frame *)
  live : slots array;  (** What can still be read before it is written, before each instruction *)
}

let known_at t pc = Option.get t.known.(pc)
let unsaved_at t pc = Option.get t.unsaved.(pc)

(* The slot that an instruction writes *)
let written = function
  | Arith (_, dst, _, _)
  | Bitop (_, dst, _, _)
  | Bnot (dst, _)
  | Move { dst; _ }
  | Load_integer (dst, _)
  | Load_constant (dst, _)
  | Compare (_, dst, _, _)
  | Load_nil dst
  | Load_boolean (dst, _)
  | Load_self dst
  | Load_upvalue { dst; _ }
  | Call { dst; _ }
  | Lookup (_, dst, _, _)
  | Get_index (dst, _, _)
  | Next (dst, _, _)
  | Length (dst, _)
  | Out_of_line { dst = Some dst; _ }
  | Creates_closure dst
  | Interpreted { dst; _ } ->
      Some dst
  | Noop | Jump _ | Branch _ | Set_upvalue _ | Typecheck _ | Push _ | Tailcall _ | Return _ | Put _
  | Put_index _ | Out_of_line { dst = None; _ } | Raise _ ->
      None

(* The slots that the fast path of an instruction needs to be numbers *)
let number_operands = function
  | Arith (_, _, a, b) | Bitop (_, _, a, b) | Compare ((Less | Less_equal | Greater | Greater_equal), _, a, b)
    ->
      a :: (match b with Slot b when b <> a -> [ b ] | _ -> [])
  | Bnot (_, a) -> [ a ]
  | _ -> []

(* Whether the speculative version can go on in the general one after an instruction *)
let can_leave instruction =
  number_operands instruction <> [] || match instruction with Length _ -> true | _ -> false

(* The slots that an instruction reads. Closures read captured slots, which are never known. *)
let read = function
  | Noop | Jump _ | Load_nil _ | Load_boolean _ | Load_integer _ | Load_constant _ | Load_self _
  | Load_upvalue _ | Creates_closure _ | Return None ->
      []
  | Arith (_, _, a, b) | Bitop (_, _, a, b) | Compare (_, _, a, b) ->
      a :: (match b with Slot b -> [ b ] | Immediate _ -> [])
  | Bnot (_, a) | Branch (_, a, _) | Typecheck (a, _) | Tailcall a | Raise a | Return (Some a)
  | Get_index (_, a, _) | Length (_, a) ->
      [ a ]
  | Move { src; _ } | Set_upvalue { src; _ } -> [ src ]
  | Push slots -> slots
  | Call { callee; _ } -> [ callee ]
  | Lookup (_, _, a, b) | Next (_, a, b) | Put_index (a, _, b) -> [ a; b ]
  | Put (a, b, c) -> [ a; b; c ]
  | Out_of_line { reads; _ } | Interpreted { reads; _ } -> reads

let live func code =
  let live = Array.make (Array.length code) (Bytes.make func.slot_count '\000') in
  let changed = ref true in
  while !changed do
    changed := false;
    for pc = Array.length code - 1 downto 0 do
      let after =
        List.fold_left
          (fun set next -> union set live.(next))
          (Bytes.make func.slot_count '\000')
          (successors ~pc code.(pc))
      in
      let after = match written code.(pc) with Some dst -> with_slot after dst false | None -> after in
      let before = List.fold_left (fun set slot -> with_slot set slot true) after (read code.(pc)) in
      if before <> live.(pc) then begin
        live.(pc) <- before;
        changed := true
      end
    done
  done;
  live

(* The slots to save before going on at an instruction that does not know them. Others that it
   does not know will not be read, so the frame can have an old value. *)
let lost t unsaved ~target = inter (diff unsaved (known_at t target)) t.live.(target)

(* The slots that closures can change *)
let captured func code =
  let none = Bytes.make func.slot_count '\000' in
  match func.captured with
  | Some slots -> List.fold_left (fun set slot -> with_slot set slot true) none slots
  | None ->
      if Array.exists (function Creates_closure _ -> true | _ -> false) code then
        Bytes.make func.slot_count '\001'
      else none

(* Known slots after an instruction. Speculative code goes on elsewhere if an operand is not a
   number, so afterwards all of them are. The same goes for a length, which a method can give. *)
let update_known ~speculative ~captured func known instruction =
  let known =
    match instruction with
    | Typecheck (slot, 1) -> with_slot known slot true
    | _ when speculative ->
        List.fold_left (fun known slot -> with_slot known slot true) known (number_operands instruction)
    | _ -> known
  in
  let known =
    match written instruction with
    | None -> known
    | Some dst ->
        let is_number =
          match instruction with
          | Arith (_, _, _, _) | Bitop (_, _, _, _) | Bnot _ ->
              speculative || List.for_all (mem known) (number_operands instruction)
          | Move { src; _ } -> mem known src
          | Load_integer _ -> true
          | Length _ -> speculative
          | Load_constant (_, index) -> (
              match func.constants.(index) with Number _ -> true | Other -> false)
          | _ -> false
        in
        with_slot known dst is_number
  in
  diff known captured

(* Instructions before which the generated code saves all numbers in the frame, because
   something else can look at it *)
let saves_all = function
  | Call _ | Interpreted _ | Out_of_line _ | Creates_closure _ | Raise _ -> true
  | _ -> false

let unsaved_after ~known_after unsaved instruction =
  let unsaved = if saves_all instruction then Bytes.make (Bytes.length unsaved) '\000' else unsaved in
  let unsaved =
    match written instruction with
    | None -> unsaved
    | Some dst -> with_slot unsaved dst true (* Only if known, see below *)
  in
  inter unsaved known_after

(* When a data structure is called with one argument, the generated code for the push can do the
   lookup, and skip the call *)
let skipped_call code pc =
  if pc + 1 >= Array.length code then None
  else
    match (code.(pc), code.(pc + 1)) with
    | Push [ key ], Call { dst; callee } -> Some (key, dst, callee)
    | _ -> None

(* Whether something can read the result of the comparison before the branch at pc, other than
   that branch. A jump back can suspend the fiber, and then the interpreter reads it. *)
let read_after_branch live code ~pc slot =
  match code.(pc) with
  | Branch (_, _, target) -> target <= pc || mem live.(target) slot || mem live.(pc + 1) slot
  | _ -> true

(* Solve a forward analysis: visit the instructions until the facts before them do not change *)
let solve ~length ~start ~join ~transfer =
  let before = Array.make length None in
  let work = Queue.create () in
  let reach pc facts =
    let joined = match before.(pc) with None -> facts | Some old -> join old facts in
    if before.(pc) <> Some joined then begin
      before.(pc) <- Some joined;
      Queue.add pc work
    end
  in
  reach 0 start;
  while not (Queue.is_empty work) do
    let pc = Queue.pop work in
    transfer pc (Option.get before.(pc)) reach
  done;
  before

let analyse ~speculative func code =
  let captured = captured func code in
  let length = Array.length code and start = Bytes.make func.slot_count '\000' in
  let after = update_known ~speculative ~captured func in
  let known =
    solve ~length ~start ~join:inter ~transfer:(fun pc known reach ->
        let known = after known code.(pc) in
        List.iter (fun next -> reach next known) (successors ~pc code.(pc)))
  in
  let unsaved =
    solve ~length ~start ~join:union ~transfer:(fun pc unsaved reach ->
        (* See lost for the others *)
        let reach next unsaved = reach next (inter unsaved (Option.get known.(next))) in
        let known_after = after (Option.get known.(pc)) code.(pc) in
        let after = unsaved_after ~known_after unsaved code.(pc) in
        List.iter (fun next -> reach next after) (successors ~pc code.(pc));
        match skipped_call code pc with
        | Some (_, dst, _) -> reach (pc + 2) (with_slot unsaved dst false)
        | None -> ())
  in
  { known; unsaved; live = live func code }

(* The known slots after an instruction *)
let known_after ~speculative func code t pc =
  update_known ~speculative ~captured:(captured func code) func (known_at t pc) code.(pc)
