(* The janetc command *)

let usage =
  "Usage: janetc [options] program.janet\n\n\
   Compile a Janet program with a main function to an executable. The top level of the program\n\
   runs while compiling, as with jpm.\n\nOptions:"

let output = ref ""
let only_c = ref false
let core = ref false
let cc = ref (Option.value (Sys.getenv_opt "CC") ~default:"cc")
let cflags = ref "-O2"
let build = ref (Filename.dirname (Unix.realpath Sys.executable_name))
let source = ref None

let options =
  [ ("-o", Arg.Set_string output, "FILE  Name of the result");
    ("-c", Arg.Set only_c, "  Only write the C code");
    ("--cc", Arg.Set_string cc, "COMMAND  C compiler, by default $CC or cc");
    ("--cflags", Arg.Set_string cflags, "FLAGS  Flags for the C compiler, by default -O2");
    ("--build", Arg.Set_string build, "DIR  Build directory of Janet, by default that of janetc");
    ("--core", Arg.Set core, "  Write the C code for the functions of the core library") ]

let run command args =
  match Sys.command (Filename.quote_command command args) with
  | 0 -> ()
  | _ -> failwith (command ^ " failed")

let write path text =
  let file = open_out_bin path in
  Fun.protect ~finally:(fun () -> close_out file) (fun () -> output_string file text)

let read path =
  let file = open_in_bin path in
  Fun.protect
    ~finally:(fun () -> close_in file)
    (fun () -> really_input_string file (in_channel_length file))

(* Call f with the path of a new file, which only exists during the call *)
let with_temporary suffix f =
  let path = Filename.temp_file "janetc" suffix in
  Fun.protect ~finally:(fun () -> Sys.remove path) (fun () -> f path)

let frontend args = run (Filename.concat !build "janetc-frontend") args

let link ~c_file ~executable =
  let source_root = Filename.dirname !build in
  let words text = List.filter (( <> ) "") (String.split_on_char ' ' text) in
  let include_dir dir = "-I" ^ Filename.concat source_root dir in
  let library name = Filename.concat !build name in
  match words !cc with
  | [] -> failwith "no C compiler"
  | command :: args ->
      run command
        (args @ words !cflags
        @ List.map include_dir [ "janetc/runtime"; "src/include"; "src/conf"; "src" ]
        @ [ "-o"; executable; c_file; library "libjanetc.a"; library "libjanet.a" ]
        @ [ "-rdynamic"; "-lm"; "-lpthread"; "-ldl" ])

let compile_program source =
  let name = Filename.remove_extension (Filename.basename source) in
  let default = if !only_c then name ^ ".c" else name in
  let output = if !output = "" then default else !output in
  with_temporary ".image" @@ fun image ->
  with_temporary ".dump" @@ fun dump ->
  frontend [ source; image; dump ];
  let code = Emit.program ~image:(read image) (Dump.read dump) in
  if !only_c then write output code
  else
    with_temporary ".c" @@ fun c_file ->
    write c_file code;
    link ~c_file ~executable:output

let compile_core () =
  with_temporary ".dump" @@ fun dump ->
  frontend [ "--core"; dump ];
  write (if !output = "" then "core.c" else !output) (Emit.core (Dump.read dump))

let () =
  let anonymous path =
    if !source <> None then raise (Arg.Bad "more than one program");
    source := Some path
  in
  Arg.parse options anonymous usage;
  try
    match (!core, !source) with
    | true, None -> compile_core ()
    | false, Some path -> compile_program path
    | true, Some _ | false, None ->
        Arg.usage options usage;
        exit 2
  with Failure message | Sys_error message ->
    prerr_endline ("janetc: " ^ message);
    exit 1
