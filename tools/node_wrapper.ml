let wizard_args =
  [ "--ext:stack-switching"
  ; "--stack-size=2M"
  ; (* The default (2048) is too low for evenodd.ml, which nests 10000 stacks *)
    "--max-stacks=20000"
  ; "--dir=."
  ; "--dir=/tmp"
  ]

let wasmtime_args =
  [ (* "-C"; "collector=null"; *) "-W=all-proposals=y"; "--dir=."; "--dir=/tmp" ]

let wasmedge_args =
  [ "--enable-gc"
  ; "--enable-exception-handling"
  ; "--enable-tail-call"
  ; "--dir=."
  ; "--dir=/tmp"
  ]

let extra_args_for_wasoo = [ "--experimental-wasm-wasmfx"; "--stack-size=10000" ]

let extra_args_for_jsoo = []

(* [JSOO_ENGINE] (baked in at build time, see tools/dune) selects the engine
   that runs the generated code. [node] and [bun] are JS hosts, used to run
   both plain JavaScript and wasm; [wizard]/[wasmtime]/[wasmedge] are
   standalone wasm VMs handled below. *)
let engine = Node_wrapper_per_engine.engine

let js_host =
  match engine with
  | "bun" -> "bun"
  | _ -> "node"

let is_node = String.equal js_host "node"

(* The node-specific flags above are only understood by node, since other JS
   hosts (bun uses JavaScriptCore) do not know them. *)
let extra_args_for_wasoo = if is_node then extra_args_for_wasoo else []

let env = Unix.environment ()

let env =
  Array.map
    (fun e ->
      if String.starts_with ~prefix:"PATH=" e
      then
        let path_sep = if Sys.win32 then ';' else ':' in
        let path = String.sub e 5 (String.length e - 5) in
        match String.split_on_char path_sep path with
        | _drop :: paths ->
            let paths = String.concat (String.make 1 path_sep) paths in
            "PATH=" ^ paths
        | _ -> e
      else e)
    env

let environment_args () =
  (* Some tests need to have access to some environment variables. But
     environment variable whose value contains a comma would be
     misparsed. *)
  List.filter
    (fun e -> not (String.contains e ','))
    (Array.to_list (Array.map (fun e -> "--env=" ^ e) env))

let wasm_file file =
  Filename.concat (Filename.chop_extension file ^ ".assets") "code.wasm"

let common_args file argv = environment_args () @ (wasm_file file :: List.tl argv)

let exe, args =
  match Array.to_list Sys.argv with
  | exe :: argv ->
      let exe', argv =
        match argv with
        | file :: _ when Filename.check_suffix file ".wasm.js" -> (
            match engine with
            | "wizard" -> "wizeng.x86-linux", wizard_args @ common_args file argv
            | "wizard-fast" -> "wizeng.x86-64-linux", wizard_args @ common_args file argv
            | "wizard-spc" ->
                ( "wizeng.x86-64-linux"
                , ("--mode=jit" :: wizard_args) @ common_args file argv )
            | "wasmtime" -> "wasmtime", wasmtime_args @ common_args file argv
            | "wasmedge" -> "wasmedge", wasmedge_args @ common_args file argv
            | _ -> js_host, extra_args_for_wasoo @ argv)
        | _ when List.exists (fun arg -> Filename.check_suffix arg ".wasm.js") argv ->
            (* A script loading the program given as argument *)
            js_host, extra_args_for_wasoo @ argv
        | _ -> js_host, extra_args_for_jsoo @ argv
      in
      exe', Array.of_list (exe :: argv)
  | [] -> assert false

let () =
  if Sys.win32
  then
    let pid =
      Unix.create_process_env "node.exe" args env Unix.stdin Unix.stdout Unix.stderr
    in
    match Unix.waitpid [] pid with
    | _, WEXITED n -> exit n
    | _, WSIGNALED _ -> exit 9
    | _, WSTOPPED _ -> exit 9
  else Unix.execvpe exe args env
