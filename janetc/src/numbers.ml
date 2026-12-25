(* Finds the slots that certainly hold a number before each instruction, so that the generated
   code can leave out the checks. A forward data flow analysis: the facts at an instruction are
   those that hold on all paths to it.

   The facts also hold when the function goes on after a call, or after another fiber ran:
   only closures can change the slots of a suspended function, and captured slots are left out. *)

open Bytecode

type facts = Bytes.t (* One byte for each slot: '\001' for a number *)

let holds (facts : facts) slot = Bytes.get facts slot = '\001'

let analyse func code : facts option array =
  let creates_closure =
    Array.exists (function Creates_closure _ -> true | _ -> false) code
  in
  let captured = Bytes.make func.slot_count '\000' in
  (match func.captured with
   | Some slots -> List.iter (fun slot -> Bytes.set captured slot '\001') slots
   | None -> if creates_closure then Bytes.fill captured 0 func.slot_count '\001');
  let before = Array.make (Array.length code) None in
  let after facts instruction =
    let facts = Bytes.copy facts in
    let set slot is_number =
      let known = is_number && not (holds captured slot) in
      Bytes.set facts slot (if known then '\001' else '\000')
    in
    let operand = function Slot slot -> holds facts slot | Immediate _ -> true in
    (match instruction with
     | Arith (_, dst, a, b) | Bitop (_, dst, a, b) -> set dst (holds facts a && operand b)
     | Bnot (dst, src) | Move { dst; src } -> set dst (holds facts src)
     | Load_integer (dst, _) -> set dst true
     | Load_constant (dst, index) ->
         set dst (match func.constants.(index) with Number _ -> true | Other -> false)
     | Typecheck (slot, types) -> if types = 1 then set slot true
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
     | Out_of_line (Some dst)
     | Creates_closure dst
     | Interpreted dst ->
         set dst false
     | Noop | Jump _ | Branch _ | Set_upvalue _ | Push _ | Tailcall _ | Return _ | Put _
     | Put_index _ | Out_of_line None | Raise ->
         ());
    facts
  in
  let work = Queue.create () in
  let reach pc facts =
    match before.(pc) with
    | None ->
        before.(pc) <- Some facts;
        Queue.add pc work
    | Some old ->
        let both = Bytes.mapi (fun slot known -> if holds facts slot then known else '\000') old in
        if not (Bytes.equal both old) then begin
          before.(pc) <- Some both;
          Queue.add pc work
        end
  in
  reach 0 (Bytes.make func.slot_count '\000');
  while not (Queue.is_empty work) do
    let pc = Queue.pop work in
    let facts = after (Option.get before.(pc)) code.(pc) in
    List.iter (fun next -> reach next facts) (successors ~pc code.(pc))
  done;
  before
