(* Reads what the frontend writes: one function per line, with fields separated by spaces.

     name slot_count captured constants words

   Lists are separated by commas, and "-" is an empty one. Captured slots can be "?". Constants
   are the bits of a number in hexadecimal, or "x". Words are hexadecimal. *)

open Bytecode

let list_of = function "-" -> [] | text -> String.split_on_char ',' text
let word text = int_of_string ("0x" ^ text)

let constant = function
  | "x" -> Other
  | bits -> Number (Int64.float_of_bits (Int64.of_string ("0x" ^ bits)))

let func line =
  match String.split_on_char ' ' line with
  | [ name; slot_count; captured; constants; words ] ->
      { name;
        slot_count = int_of_string slot_count;
        captured =
          (if captured = "?" then None else Some (List.map int_of_string (list_of captured)));
        constants = Array.of_list (List.map constant (list_of constants));
        words = Array.of_list (List.map word (list_of words)) }
  | _ -> failwith "unexpected output of the frontend"

let read path =
  let input = open_in_bin path in
  let rec lines acc =
    match input_line input with
    | line -> lines (func line :: acc)
    | exception End_of_file -> List.rev acc
  in
  Fun.protect ~finally:(fun () -> close_in input) (fun () -> lines [])
