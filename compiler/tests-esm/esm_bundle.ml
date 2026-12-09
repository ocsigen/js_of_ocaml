(* Js_of_ocaml tests
 * http://www.ocsigen.org/js_of_ocaml/
 *
 * This program is free software; you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation; either version 2 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
 * GNU Lesser General Public License for more details.
 *
 * You should have received a copy of the GNU Lesser General Public License
 * along with this program; if not, write to the Free Software
 * Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.
 *)

open Js_of_ocaml_compiler.Stdlib
open Js_of_ocaml_compiler

let test_dir = Filename.concat (Sys.getcwd ()) "_esm_test_files"

let ensure_dir dir = if not (Sys.file_exists dir) then Unix.mkdir dir 0o755

let write_file path content =
  let oc = open_out_bin path in
  output_string oc content;
  close_out oc

let parse_file path =
  (* Read the file contents instead of using [Lexer.of_file]: the latter keeps
     the channel open, which prevents deleting the file on Windows. *)
  let lexer = Parse_js.Lexer.of_string ~filename:path (Fs.read_file path) in
  Parse_js.parse `Module lexer

let normalize_path path =
  (* Simple path normalization: remove . and .. components.
     [Filename.concat] uses '\\' on Windows; unify separators so that the
     components are actually split apart, otherwise cyclic imports keep
     growing the path with ".\\" segments and never converge. *)
  let path =
    if Sys.win32
    then String.map path ~f:(fun c -> if Char.equal c '\\' then '/' else c)
    else path
  in
  let parts = String.split_on_char ~sep:'/' path in
  let rec normalize acc = function
    | [] -> List.rev acc
    | "." :: rest -> normalize acc rest
    | ".." :: rest -> (
        match acc with
        | _ :: acc' -> normalize acc' rest
        | [] -> normalize [] rest)
    | part :: rest -> normalize (part :: acc) rest
  in
  String.concat ~sep:"/" (normalize [] parts)

let resolve ~from specifier =
  if Filename.is_relative specifier
  then
    let dir = Filename.dirname from in
    let resolved = normalize_path (Filename.concat dir specifier) in
    if Sys.file_exists resolved then Some resolved else None
  else None

let contains_substring haystack needle =
  let needle_len = String.length needle in
  let haystack_len = String.length haystack in
  if needle_len > haystack_len
  then false
  else
    let found = ref false in
    for i = 0 to haystack_len - needle_len do
      if (not !found) && String.equal (String.sub haystack ~pos:i ~len:needle_len) needle
      then found := true
    done;
    !found

let bundle_to_string program =
  let buffer = Buffer.create 4096 in
  let pp = Pretty_print.to_buffer buffer in
  Pretty_print.set_compact pp false;
  Config.Flag.disable "debuginfo";
  Config.Flag.disable "shortvar";
  (* Assign names to unnamed variables before output *)
  let program = Js_assign.program program in
  let _ = Js_output.program pp program in
  Buffer.contents buffer

let with_test_dir f =
  ensure_dir test_dir;
  let files = ref [] in
  let write name content =
    let path = Filename.concat test_dir name in
    write_file path content;
    files := path :: !files;
    (* Return a normalized path: module ids are path strings, so entry points
       must use the same separators as the paths produced by [resolve],
       otherwise the module ordering differs between platforms. *)
    normalize_path path
  in
  Fun.protect
    ~finally:(fun () ->
      List.iter ~f:Sys.remove !files;
      Unix.rmdir test_dir)
    (fun () -> f ~write)

let%expect_test "bundle simple ES modules" =
  with_test_dir
  @@ fun ~write ->
  let entry =
    write
      "single.js"
      {|
export function hello() {
  return "Hello";
}
export const VALUE = 42;
|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let module_count = Esm.ModuleId.Map.cardinal graph.modules in
  Printf.printf "Bundled %d modules\n" module_count;
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  [%expect
    {|
    Bundled 1 modules
    function hello(){return "Hello";}
    const VALUE = 42;
    export { hello };
    export { VALUE };
    |}]

let%expect_test "bundle with imports" =
  with_test_dir
  @@ fun ~write ->
  let _ =
    write
      "lib.js"
      {|
export const VERSION = "1.0.0";
export function greet(name) {
  return "Hello, " + name;
}
|}
  in
  let entry =
    write
      "app.js"
      {|
import { VERSION, greet } from './lib.js';

export function app() {
  return greet("World") + " v" + VERSION;
}
|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let module_count = Esm.ModuleId.Map.cardinal graph.modules in
  Printf.printf "Bundled %d modules\n" module_count;
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  [%expect
    {|
    Bundled 2 modules
    const VERSION = "1.0.0";
    function greet(name){return "Hello, " + name;}
    function app(){return greet("World") + " v" + VERSION;}
    export { app };
    |}]

let%expect_test "import * as namespace" =
  with_test_dir
  @@ fun ~write ->
  let _ =
    write
      "math.js"
      {|
export const PI = 3.14159;
export function add(a, b) { return a + b; }
export function multiply(a, b) { return a * b; }
|}
  in
  let entry =
    write
      "app.js"
      {|
import * as Math from './math.js';

export function calculate() {
  return Math.add(1, 2) * Math.PI;
}
|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let module_count = Esm.ModuleId.Map.cardinal graph.modules in
  Printf.printf "Bundled %d modules\n" module_count;
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  [%expect
    {|
    Bundled 2 modules
    const PI = 3.14159;
    function add(a, b){return a + b;}
    function multiply(a, b){return a * b;}
    function calculate(){return add(1, 2) * PI;}
    export { calculate };
    |}]

let%expect_test "export * from re-exports" =
  with_test_dir
  @@ fun ~write ->
  let _ =
    write
      "utils.js"
      {|
export const UTIL_VALUE = 100;
export function utilFunc() { return "util"; }
|}
  in
  let _ =
    write "index.js" {|
export * from './utils.js';
export const INDEX_VALUE = 200;
|}
  in
  let entry =
    write
      "app.js"
      {|
import { UTIL_VALUE, utilFunc, INDEX_VALUE } from './index.js';

export function main() {
  return utilFunc() + UTIL_VALUE + INDEX_VALUE;
}
|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let module_count = Esm.ModuleId.Map.cardinal graph.modules in
  Printf.printf "Bundled %d modules\n" module_count;
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  [%expect
    {|
    Bundled 3 modules
    const UTIL_VALUE = 100;
    function utilFunc(){return "util";}
    const INDEX_VALUE = 200;
    function main(){return utilFunc() + UTIL_VALUE + INDEX_VALUE;}
    export { main };
    |}]

let%expect_test "import alias collision" =
  with_test_dir
  @@ fun ~write ->
  let _ = write "lib.js" {|export const foo = 1;|} in
  let _ = write "utils.js" {|export const bar = 2;|} in
  let entry =
    write
      "app.js"
      {|
import { foo as bar } from './lib.js';
import { bar as utilsBar } from './utils.js';

export function use() {
  return bar + utilsBar;
}
|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  [%expect
    {|
    const foo = 1;
    const bar = 2;
    function use(){return foo + bar;}
    export { use };
    |}]

let%expect_test "tree shaking removes unused exports" =
  with_test_dir
  @@ fun ~write ->
  let _ =
    write
      "lib.js"
      {|
export const USED_CONST = "I am used";
export const UNUSED_CONST = "I am not used";

export function usedFunction() {
  return USED_CONST;
}

export function unusedFunction() {
  return "This function is never called";
}

export function anotherUnused() {
  return unusedFunction();
}
|}
  in
  let entry =
    write
      "app.js"
      {|
import { usedFunction, USED_CONST } from './lib.js';

export function app() {
  return usedFunction() + " - " + USED_CONST;
}
|}
  in
  (* Bundle WITH tree shaking *)
  let output_shaken =
    Esm_bundle.bundle_modules
      ~parse:parse_file
      ~resolve
      ~entry_points:[ entry ]
      ~tree_shake:true
  in
  let output_shaken_str = bundle_to_string output_shaken in
  (* Bundle WITHOUT tree shaking for comparison *)
  let output_full =
    Esm_bundle.bundle_modules
      ~parse:parse_file
      ~resolve
      ~entry_points:[ entry ]
      ~tree_shake:false
  in
  let output_full_str = bundle_to_string output_full in
  Printf.printf
    "=== Without tree shaking (%d bytes) ===\n"
    (String.length output_full_str);
  print_endline output_full_str;
  Printf.printf "=== With tree shaking (%d bytes) ===\n" (String.length output_shaken_str);
  print_endline output_shaken_str;
  (* Verify unused code is removed *)
  let has_unused_const = contains_substring output_shaken_str "UNUSED_CONST" in
  let has_unused_func = contains_substring output_shaken_str "unusedFunction" in
  let has_another_unused = contains_substring output_shaken_str "anotherUnused" in
  Printf.printf "Tree shaking results:\n";
  Printf.printf "  UNUSED_CONST removed: %b\n" (not has_unused_const);
  Printf.printf "  unusedFunction removed: %b\n" (not has_unused_func);
  Printf.printf "  anotherUnused removed: %b\n" (not has_another_unused);
  [%expect
    {|
    === Without tree shaking (308 bytes) ===
    const USED_CONST = "I am used";
    const UNUSED_CONST = "I am not used";
    function usedFunction(){return USED_CONST;}
    function unusedFunction(){return "This function is never called";}
    function anotherUnused(){return unusedFunction();}
    function app(){return usedFunction() + " - " + USED_CONST;}
    export { app };

    === With tree shaking (152 bytes) ===
    const USED_CONST = "I am used";
    function usedFunction(){return USED_CONST;}
    function app(){return usedFunction() + " - " + USED_CONST;}
    export { app };

    Tree shaking results:
      UNUSED_CONST removed: true
      unusedFunction removed: true
      anotherUnused removed: true
    |}]

let%expect_test "nested variable shadowing" =
  with_test_dir
  @@ fun ~write ->
  let entry =
    write
      "shadow.js"
      {|
export const foo = "top-level";

export function test() {
  let foo = "shadowed";  // This should NOT be renamed
  return foo;            // This should refer to shadowed, not top-level
}

export function usesTopLevel() {
  return foo;  // This should refer to top-level foo
}
|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  [%expect
    {|
    const foo = "top-level";
    function test(){let foo = "shadowed"; return foo;}
    function usesTopLevel(){return foo;}
    export { usesTopLevel };
    export { test };
    export { foo };
    |}]

let%expect_test "bundle writes to file" =
  with_test_dir
  @@ fun ~write ->
  let entry = write "single.js" {|export function hello() { return "Hello"; }|} in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  let bundle_path = write "bundle.js" output in
  Printf.printf "Bundle written to bundle.js\n";
  Printf.printf "Bundle size: %d bytes\n" (String.length output);
  let ic = open_in_bin bundle_path in
  let file_size = in_channel_length ic in
  close_in ic;
  Printf.printf "File size on disk: %d bytes\n" file_size;
  [%expect
    {|
    Bundle written to bundle.js
    Bundle size: 52 bytes
    File size on disk: 52 bytes
    |}]

let find_runtime_dir () =
  (* Navigate from test working directory to find runtime/js *)
  let rec find dir =
    let runtime = Filename.concat dir "runtime/js" in
    if Sys.file_exists runtime && Sys.is_directory runtime
    then Some runtime
    else
      let parent = Filename.dirname dir in
      if String.equal parent dir then None else find parent
  in
  find (Sys.getcwd ())

let%expect_test "namespace optimization with bracket notation" =
  with_test_dir
  @@ fun ~write ->
  let _ = write "lib.js" {|export const foo = 1; export const bar = 2;|} in
  let entry =
    write
      "app.js"
      {|
import * as Lib from './lib.js';
export function test() { return Lib["foo"] + Lib["bar"]; }
|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  let has_object = contains_substring output "const Lib = {" in
  Printf.printf "Namespace object created: %b\n" has_object;
  [%expect
    {|
    const foo = 1;
    const bar = 2;
    function test(){return foo + bar;}
    export { test };

    Namespace object created: false
    |}]

let%expect_test "namespace not optimized when passed as value" =
  with_test_dir
  @@ fun ~write ->
  let _ = write "lib.js" {|export const foo = 1; export const bar = 2;|} in
  let entry =
    write
      "app.js"
      {|
import * as Lib from './lib.js';
function useNamespace(ns) { return ns.foo; }
export function test() { return useNamespace(Lib); }
|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  let has_object = contains_substring output "const Lib = {" in
  Printf.printf "Namespace object created: %b\n" has_object;
  [%expect
    {|
    const Lib = {get bar(){return bar;}, get foo(){return foo;}};
    const foo = 1;
    const bar = 2;
    function useNamespace(ns){return ns.foo;}
    function test(){return useNamespace(Lib);}
    export { test };

    Namespace object created: true
    |}]

let%expect_test "namespace not optimized with dynamic access" =
  with_test_dir
  @@ fun ~write ->
  let _ = write "lib.js" {|export const foo = 1; export const bar = 2;|} in
  let entry =
    write
      "app.js"
      {|
import * as Lib from './lib.js';
export function test(key) { return Lib[key]; }
|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  let has_object = contains_substring output "const Lib = {" in
  Printf.printf "Namespace object created: %b\n" has_object;
  [%expect
    {|
    const Lib = {get bar(){return bar;}, get foo(){return foo;}};
    const foo = 1;
    const bar = 2;
    function test(key){return Lib[key];}
    export { test };

    Namespace object created: true
    |}]

let%expect_test "mixed namespace and named imports" =
  with_test_dir
  @@ fun ~write ->
  let _ =
    write "lib.js" {|export const a = 1; export const b = 2; export const c = 3;|}
  in
  let entry =
    write
      "app.js"
      {|
import * as Lib from './lib.js';
import { c } from './lib.js';
export function test() { return Lib.a + Lib.b + c; }
|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  let has_namespace_object = contains_substring output "= {" in
  Printf.printf "Namespace object created: %b\n" has_namespace_object;
  [%expect
    {|
    const a = 1;
    const b = 2;
    const c = 3;
    function test(){return a + b + c;}
    export { test };

    Namespace object created: false
    |}]

let%expect_test "simple cyclic dependency" =
  with_test_dir
  @@ fun ~write ->
  let _ =
    write
      "a.js"
      {|import { b } from './b.js'; export const a = 1; export function useB() { return b + a; }|}
  in
  let _ =
    write
      "b.js"
      {|import { a } from './a.js'; export const b = 2; export function useA() { return a + b; }|}
  in
  let entry =
    write
      "main.js"
      {|import { useB } from './a.js'; import { useA } from './b.js'; export function main() { return useA() + useB(); }|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let module_count = Esm.ModuleId.Map.cardinal graph.modules in
  Printf.printf "Bundled %d modules (with cycle)\n" module_count;
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  [%expect
    {|
    Bundled 3 modules (with cycle)
    const b = 2;
    function useA(){return a + b;}
    const a = 1;
    function useB(){return b + a;}
    function main(){return useA() + useB();}
    export { main };
    |}]

let%expect_test "three-way cyclic dependency" =
  with_test_dir
  @@ fun ~write ->
  let _ =
    write
      "a.js"
      {|import { c } from './c.js'; export const a = "a"; export function fromA() { return a + c; }|}
  in
  let _ =
    write
      "b.js"
      {|import { a } from './a.js'; export const b = "b"; export function fromB() { return b + a; }|}
  in
  let _ =
    write
      "c.js"
      {|import { b } from './b.js'; export const c = "c"; export function fromC() { return c + b; }|}
  in
  let entry =
    write
      "main.js"
      {|import { fromA } from './a.js'; import { fromB } from './b.js'; import { fromC } from './c.js'; export function main() { return fromA() + fromB() + fromC(); }|}
  in
  let graph = Esm.build_graph ~parse:parse_file ~resolve ~entry_points:[ entry ] in
  let module_count = Esm.ModuleId.Map.cardinal graph.modules in
  Printf.printf "Bundled %d modules (with 3-way cycle)\n" module_count;
  let entry_id = Esm.ModuleId.of_path entry in
  let bundled = Esm_bundle.bundle graph ~entry_points:[ entry_id ] in
  let output = bundle_to_string bundled in
  print_endline output;
  [%expect
    {|
    Bundled 4 modules (with 3-way cycle)
    const b = "b";
    function fromB(){return b + a;}
    const c = "c";
    function fromC(){return c + b;}
    const a = "a";
    function fromA(){return a + c;}
    function main(){return fromA() + fromB() + fromC();}
    export { main };
    |}]

let%expect_test "tree shaking with destructuring exports" =
  with_test_dir
  @@ fun ~write ->
  let _ =
    write
      "lib.js"
      {|
const obj = { used: 1, unused: 2 };
export const { used, unused } = obj;
|}
  in
  let entry =
    write
      "app.js"
      {|
import { used } from './lib.js';
export function app() { return used; }
|}
  in
  let output_shaken =
    Esm_bundle.bundle_modules
      ~parse:parse_file
      ~resolve
      ~entry_points:[ entry ]
      ~tree_shake:true
  in
  let output_str = bundle_to_string output_shaken in
  print_endline output_str;
  let has_unused = contains_substring output_str "unused" in
  Printf.printf "unused export removed: %b\n" (not has_unused);
  [%expect
    {|
    const obj = {used: 1, unused: 2};
    const {used: used, unused: unused} = obj;
    function app(){return used;}
    export { app };

    unused export removed: false
    |}]

let%expect_test "tree shaking preserves side-effect imports" =
  with_test_dir
  @@ fun ~write ->
  let _ = write "logger.js" {|
export function log(msg) { console.log(msg); }
|} in
  let _ =
    write
      "lib.js"
      {|
import { log } from './logger.js';
log("side effect");
export const foo = 1;
|}
  in
  let entry =
    write
      "app.js"
      {|
import { foo } from './lib.js';
export function app() { return foo; }
|}
  in
  let output_shaken =
    Esm_bundle.bundle_modules
      ~parse:parse_file
      ~resolve
      ~entry_points:[ entry ]
      ~tree_shake:true
  in
  let output_str = bundle_to_string output_shaken in
  print_endline output_str;
  let has_log = contains_substring output_str "log" in
  Printf.printf "side-effect import preserved: %b\n" has_log;
  [%expect
    {|
    function log(msg){console.log(msg);}
    log("side effect");
    const foo = 1;
    function app(){return foo;}
    export { app };

    side-effect import preserved: true
    |}]

let%expect_test "tree shaking removes unused imports with side-effects" =
  with_test_dir
  @@ fun ~write ->
  let _ = write "used.js" {|export function used() { return 1; }|} in
  let _ = write "unused.js" {|export function unused() { return 2; }|} in
  let _ =
    write
      "lib.js"
      {|
import { used } from './used.js';
import { unused } from './unused.js';
used();
export const foo = 1;
|}
  in
  let entry =
    write
      "app.js"
      {|
import { foo } from './lib.js';
export function app() { return foo; }
|}
  in
  let output_shaken =
    Esm_bundle.bundle_modules
      ~parse:parse_file
      ~resolve
      ~entry_points:[ entry ]
      ~tree_shake:true
  in
  let output_str = bundle_to_string output_shaken in
  print_endline output_str;
  let has_used = contains_substring output_str "used" in
  let has_unused = contains_substring output_str "unused" in
  Printf.printf "used import preserved: %b\n" has_used;
  Printf.printf "unused import removed: %b\n" (not has_unused);
  [%expect
    {|
    function used(){return 1;}
    used();
    const foo = 1;
    function app(){return foo;}
    export { app };

    used import preserved: true
    unused import removed: true
    |}]

let%expect_test "tree shaking preserves side-effect-only imports" =
  (* Test import './module.js' style imports that have no bindings *)
  with_test_dir
  @@ fun ~write ->
  let _ = write "setup.js" {|
console.log("setup module loaded");
export {};
|} in
  let _ = write "lib.js" {|
import './setup.js';
export const foo = 1;
|} in
  let entry =
    write
      "app.js"
      {|
import { foo } from './lib.js';
export function app() { return foo; }
|}
  in
  let output_shaken =
    Esm_bundle.bundle_modules
      ~parse:parse_file
      ~resolve
      ~entry_points:[ entry ]
      ~tree_shake:true
  in
  let output_str = bundle_to_string output_shaken in
  print_endline output_str;
  let has_setup = contains_substring output_str "setup module loaded" in
  Printf.printf "side-effect-only import preserved: %b\n" has_setup;
  [%expect
    {|
    console.log("setup module loaded");
    const foo = 1;
    function app(){return foo;}
    export { app };

    side-effect-only import preserved: true
    |}]

let%expect_test "tree shaking preserves transitive side-effect imports" =
  (* Test that import './a.js' -> import './b.js' chains are preserved *)
  with_test_dir
  @@ fun ~write ->
  let _ = write "deep.js" {|
console.log("deep module");
export {};
|} in
  let _ =
    write "middle.js" {|
import './deep.js';
console.log("middle module");
export {};
|}
  in
  let _ = write "lib.js" {|
import './middle.js';
export const foo = 1;
|} in
  let entry =
    write
      "app.js"
      {|
import { foo } from './lib.js';
export function app() { return foo; }
|}
  in
  let output_shaken =
    Esm_bundle.bundle_modules
      ~parse:parse_file
      ~resolve
      ~entry_points:[ entry ]
      ~tree_shake:true
  in
  let output_str = bundle_to_string output_shaken in
  print_endline output_str;
  let has_deep = contains_substring output_str "deep module" in
  let has_middle = contains_substring output_str "middle module" in
  Printf.printf "deep side-effect preserved: %b\n" has_deep;
  Printf.printf "middle side-effect preserved: %b\n" has_middle;
  [%expect
    {|
    console.log("deep module");
    console.log("middle module");
    const foo = 1;
    function app(){return foo;}
    export { app };

    deep side-effect preserved: true
    middle side-effect preserved: true
    |}]

let%expect_test "intra-module dead code elimination" =
  with_test_dir
  @@ fun ~write ->
  let _ = write "helper.js" {|export function helper() { return 1; }|} in
  let _ =
    write
      "lib.js"
      {|
import { helper } from './helper.js';
function internal() { return helper(); }
export function used() { return 1; }
export function unused() { return internal(); }
|}
  in
  let entry =
    write
      "app.js"
      {|
import { used } from './lib.js';
export function app() { return used(); }
|}
  in
  let output_shaken =
    Esm_bundle.bundle_modules
      ~parse:parse_file
      ~resolve
      ~entry_points:[ entry ]
      ~tree_shake:true
  in
  let output_str = bundle_to_string output_shaken in
  print_endline output_str;
  let has_internal = contains_substring output_str "internal" in
  let has_helper = contains_substring output_str "helper" in
  let has_unused = contains_substring output_str "unused" in
  Printf.printf "internal function removed: %b\n" (not has_internal);
  Printf.printf "helper import removed: %b\n" (not has_helper);
  Printf.printf "unused export removed: %b\n" (not has_unused);
  [%expect
    {|
    function used(){return 1;} function app(){return used();} export { app };

    internal function removed: true
    helper import removed: true
    unused export removed: true
    |}]

let%expect_test "diamond dependency - both paths need different exports" =
  with_test_dir
  @@ fun ~write ->
  (* A exports x and z *)
  let _ =
    write
      "a.js"
      {|
export function x() { return "x"; }
export function z() { return "z"; }
export function unused() { return "unused"; }
|}
  in
  (* B depends on A.z *)
  let _ =
    write "b.js" {|
import { z } from './a.js';
export function y() { return z(); }
|}
  in
  (* root depends on A.x and B.y *)
  let entry =
    write
      "root.js"
      {|
import { x } from './a.js';
import { y } from './b.js';
export function main() { return x() + y(); }
|}
  in
  let output =
    Esm_bundle.bundle_modules
      ~parse:parse_file
      ~resolve
      ~entry_points:[ entry ]
      ~tree_shake:true
  in
  let output_str = bundle_to_string output in
  print_endline output_str;
  let has_x = contains_substring output_str "\"x\"" in
  let has_z = contains_substring output_str "\"z\"" in
  let has_unused = contains_substring output_str "unused" in
  Printf.printf "x preserved (direct): %b\n" has_x;
  Printf.printf "z preserved (via B): %b\n" has_z;
  Printf.printf "unused removed: %b\n" (not has_unused);
  [%expect
    {|
    function x(){return "x";}
    function z(){return "z";}
    function y(){return z();}
    function main(){return x() + y();}
    export { main };

    x preserved (direct): true
    z preserved (via B): true
    unused removed: true
    |}]

(* ========== merge_modules tests ========== *)

let analyze_js ~resolve name content =
  (* Parse and analyze a JS module *)
  let lexer = Parse_js.Lexer.of_string content in
  let program = Parse_js.parse `Module lexer in
  let id = Esm.ModuleId.of_path name in
  Esm.analyze_module ~resolve id program

let%expect_test "merge_modules simple" =
  (* Test merging two independent modules *)
  let resolve _ = failwith "no resolution needed" in
  let m1 =
    analyze_js
      ~resolve
      "a.js"
      {|
export const foo = 1;
export function hello() { return "hello"; }
|}
  in
  let m2 =
    analyze_js
      ~resolve
      "b.js"
      {|
export const bar = 2;
export function world() { return "world"; }
|}
  in
  let merged = Esm_bundle.merge_modules ~dest:"bundle.js" [ m1; m2 ] in
  let output = bundle_to_string merged in
  print_endline output;
  [%expect
    {|
    const foo = 1;
    function hello(){return "hello";}
    const bar = 2;
    function world(){return "world";}
    export { hello };
    export { foo };
    export { world };
    export { bar };
    |}]

let%expect_test "merge_modules removes self-imports" =
  (* Test that imports from the destination file are removed and substituted *)
  let resolve specifier =
    (* Resolve ./a.js to bundle.js to simulate self-import *)
    if String.equal specifier "./a.js"
    then Some (Esm.ModuleId.of_path "bundle.js")
    else Some (Esm.ModuleId.of_path specifier)
  in
  let m1 = analyze_js ~resolve "a.js" {|
export const foo = 42;
|} in
  let m2 =
    analyze_js
      ~resolve
      "b.js"
      {|
import { foo } from './a.js';
export function useFoo() { return foo + 1; }
|}
  in
  let merged = Esm_bundle.merge_modules ~dest:"bundle.js" [ m1; m2 ] in
  let output = bundle_to_string merged in
  print_endline output;
  (* Verify no import statement remains *)
  let has_import = contains_substring output "import" in
  Printf.printf "import removed: %b\n" (not has_import);
  [%expect
    {|
    const foo = 42;
    function useFoo(){return foo + 1;}
    export { foo };
    export { useFoo };

    import removed: true
    |}]

let%expect_test "merge_modules with default export" =
  let resolve specifier =
    if String.equal specifier "./a.js"
    then Some (Esm.ModuleId.of_path "bundle.js")
    else Some (Esm.ModuleId.of_path specifier)
  in
  let m1 =
    analyze_js ~resolve "a.js" {|
export default function greet() { return "hi"; }
|}
  in
  let m2 =
    analyze_js
      ~resolve
      "b.js"
      {|
import greet from './a.js';
export function useGreet() { return greet() + "!"; }
|}
  in
  let merged = Esm_bundle.merge_modules ~dest:"bundle.js" [ m1; m2 ] in
  let output = bundle_to_string merged in
  print_endline output;
  let has_import = contains_substring output "import" in
  Printf.printf "import removed: %b\n" (not has_import);
  [%expect
    {|
    function greet(){return "hi";}
    function useGreet(){return greet() + "!";}
    export { greet as default };
    export { useGreet };

    import removed: true
    |}]

let%expect_test "merge_modules preserves all exports" =
  let resolve _ = failwith "no resolution needed" in
  let m1 =
    analyze_js
      ~resolve
      "utils.js"
      {|
export const A = 1;
export const B = 2;
export function helper() { return A + B; }
|}
  in
  let m2 =
    analyze_js
      ~resolve
      "main.js"
      {|
export const C = 3;
export function main() { return C; }
|}
  in
  let merged = Esm_bundle.merge_modules ~dest:"bundle.js" [ m1; m2 ] in
  let output = bundle_to_string merged in
  print_endline output;
  (* Count exports *)
  let export_count =
    List.length
      (List.filter
         ~f:(fun line -> contains_substring line "export")
         (String.split_on_char ~sep:'\n' output))
  in
  Printf.printf "Total exports: %d\n" export_count;
  [%expect
    {|
    const A = 1;
    const B = 2;
    function helper(){return A + B;}
    const C = 3;
    function main(){return C;}
    export { helper };
    export { B };
    export { A };
    export { main };
    export { C };

    Total exports: 5
    |}]

let%expect_test "merge_modules preserves external imports" =
  (* Test that imports from external modules (not dest) are preserved *)
  let resolve specifier =
    if String.equal specifier "./internal.js"
    then Some (Esm.ModuleId.of_path "bundle.js")
    else Some (Esm.ModuleId.of_path specifier)
  in
  let m1 = analyze_js ~resolve "internal.js" {|
export const foo = 42;
|} in
  let m2 =
    analyze_js
      ~resolve
      "main.js"
      {|
import { foo } from './internal.js';
import { external } from './external.js';
import defaultExt from './default-ext.js';
export function useBoth() { return foo + external + defaultExt; }
|}
  in
  let merged = Esm_bundle.merge_modules ~dest:"bundle.js" [ m1; m2 ] in
  let output = bundle_to_string merged in
  print_endline output;
  (* Verify external imports are preserved *)
  let has_external_import = contains_substring output "external.js" in
  let has_default_import = contains_substring output "default-ext.js" in
  let has_internal_import = contains_substring output "internal.js" in
  Printf.printf "external.js import preserved: %b\n" has_external_import;
  Printf.printf "default-ext.js import preserved: %b\n" has_default_import;
  Printf.printf "internal.js import removed: %b\n" (not has_internal_import);
  [%expect
    {|
    import { external } from "./external.js";
    import defaultExt from "./default-ext.js";
    const foo = 42;
    function useBoth(){return foo + external + defaultExt;}
    export { foo };
    export { useBoth };

    external.js import preserved: true
    default-ext.js import preserved: true
    internal.js import removed: true
    |}]

let%expect_test "merge_modules with same-named helpers" =
  (* Test that modules with identically named functions don't collide *)
  let resolve _ = failwith "no resolution needed" in
  let m1 =
    analyze_js
      ~resolve
      "a.js"
      {|
function helper() { return "from a"; }
export function useA() { return helper(); }
|}
  in
  let m2 =
    analyze_js
      ~resolve
      "b.js"
      {|
function helper() { return "from b"; }
export function useB() { return helper(); }
|}
  in
  let merged = Esm_bundle.merge_modules ~dest:"bundle.js" [ m1; m2 ] in
  let output = bundle_to_string merged in
  print_endline output;
  (* Count helper functions - should be 2 distinct ones *)
  let helper_count =
    List.length
      (List.filter
         ~f:(fun line -> contains_substring line "function helper")
         (String.split_on_char ~sep:'\n' output))
  in
  Printf.printf "Number of helper functions: %d\n" helper_count;
  [%expect
    {|
    function helper(){return "from a";}
    function useA(){return helper();}
    function helper$0(){return "from b";}
    function useB(){return helper$0();}
    export { useA };
    export { useB };

    Number of helper functions: 2
    |}]

let replace_substring ~sub ~by s =
  (* Make error messages stable: drop temporary directory prefixes *)
  let sub_len = String.length sub in
  let len = String.length s in
  let buf = Buffer.create len in
  let i = ref 0 in
  while !i < len do
    if !i + sub_len <= len && String.equal (String.sub s ~pos:!i ~len:sub_len) sub
    then begin
      Buffer.add_string buf by;
      incr i;
      i := !i + sub_len - 1
    end
    else begin
      Buffer.add_char buf s.[!i];
      incr i
    end
  done;
  Buffer.contents buf

let print_bundle_results ~tree_shake entry_points =
  match
    bundle_to_string
      (Esm_bundle.bundle_modules ~parse:parse_file ~resolve ~entry_points ~tree_shake)
  with
  | output -> print_endline output
  | exception Assert_failure (file, _, _) ->
      Printf.printf "Assertion failed in %s\n" (Filename.basename file)
  | exception Failure msg ->
      (* Normalize separators and drop the temporary directory prefix so
         that error messages are stable across platforms *)
      let normalize_seps s =
        String.map s ~f:(function
          | '\\' -> '/'
          | c -> c)
      in
      let msg = normalize_seps msg in
      let msg = replace_substring ~sub:(normalize_seps test_dir ^ "/") ~by:"" msg in
      let msg = replace_substring ~sub:"./" ~by:"" msg in
      Printf.printf "Failure: %s\n" msg

let print_bundle_result ~tree_shake entry = print_bundle_results ~tree_shake [ entry ]

let%expect_test "export * as namespace" =
  with_test_dir
  @@ fun ~write ->
  let _a = write "a.js" {|
export const x = 1;
export function f() { return x; }
|} in
  let entry = write "star_as.js" {|export * as ns from './a.js';|} in
  print_bundle_result ~tree_shake:false entry;
  [%expect
    {|
    const ns = {get f(){return f;}, get x(){return x;}};
    const x = 1;
    function f(){return x;}
    export { ns };
    |}]

let%expect_test "re-export an imported binding" =
  with_test_dir
  @@ fun ~write ->
  let _a = write "a.js" {|export const x = 1;|} in
  let entry =
    write "reexp.js" {|
import { x } from './a.js';
export { x };
console.log(x);
|}
  in
  print_bundle_result ~tree_shake:false entry;
  [%expect {| const x = 1; console.log(x); export { x }; |}]

let%expect_test "re-export an imported binding through a middle module" =
  with_test_dir
  @@ fun ~write ->
  let _c = write "c.js" {|export const x = 1;|} in
  let _b = write "b.js" {|
import { x } from './c.js';
export { x };
|} in
  let entry =
    write "chain.js" {|
import { x } from './b.js';
export const y = x + 1;
|}
  in
  print_bundle_result ~tree_shake:true entry;
  [%expect {| const x = 1; const y = x + 1; export { y }; |}]

let%expect_test "export a missing name is an error, not a hang" =
  with_test_dir
  @@ fun ~write ->
  let _a = write "a.js" {|export const x = 1;|} in
  let entry = write "missing.js" {|export { y } from './a.js';|} in
  print_bundle_result ~tree_shake:false entry;
  [%expect {| Failure: No export 'y' in a.js |}]

let%expect_test "cyclic re-export is an error, not a hang" =
  with_test_dir
  @@ fun ~write ->
  let a = write "cyca.js" {|export { x } from './cycb.js';|} in
  let _b = write "cycb.js" {|export { x } from './cyca.js';|} in
  print_bundle_result ~tree_shake:false a;
  [%expect {| Failure: Cyclic re-export of 'x' in cycb.js |}]

let%expect_test "tree shaking keeps vars hoisted out of compound statements" =
  with_test_dir
  @@ fun ~write ->
  let entry =
    write
      "hoist.js"
      {|
var c = globalThis.flag;
if (c) var y = 1;
export function get() { return y; }
|}
  in
  print_bundle_result ~tree_shake:true entry;
  [%expect
    {|
    var c = globalThis.flag;
    if(c) var y = 1;
    function get(){return y;}
    export { get };
    |}]

let%expect_test "tree shaking keeps class expressions with side effects" =
  with_test_dir
  @@ fun ~write ->
  let entry =
    write
      "cls.js"
      {|
const unused = class extends globalThis.register() {};
export const kept = 1;
|}
  in
  print_bundle_result ~tree_shake:true entry;
  [%expect
    {|
    const unused = class extends globalThis.register() {};
    const kept = 1;
    export { kept };
    |}]

let%expect_test "namespace not optimized when exported" =
  with_test_dir
  @@ fun ~write ->
  let _a = write "a.js" {|export const x = 1;|} in
  let entry =
    write "nsexp.js" {|
import * as ns from './a.js';
console.log(ns.x);
export { ns };
|}
  in
  print_bundle_result ~tree_shake:false entry;
  [%expect
    {|
    const ns = {get x(){return x;}};
    const x = 1;
    console.log(ns.x);
    export { ns };
    |}]

let%expect_test "tree shaking preserves side effects of re-exporting modules" =
  with_test_dir
  @@ fun ~write ->
  let _c = write "c.js" {|export const x = 1;|} in
  let _barrel =
    write "barrel.js" {|
globalThis.barrelEvaluated = true;
export { x } from './c.js';
|}
  in
  let entry =
    write "usebarrel.js" {|
import { x } from './barrel.js';
export const y = x;
|}
  in
  print_bundle_result ~tree_shake:true entry;
  [%expect
    {| const x = 1; globalThis.barrelEvaluated = true; const y = x; export { y }; |}]

let%expect_test "bundle default export and import" =
  with_test_dir
  @@ fun ~write ->
  let _a = write "a.js" {|export default function f() { return 1; }|} in
  let entry = write "usedefault.js" {|
import d from './a.js';
export const r = d();
|} in
  print_bundle_result ~tree_shake:false entry;
  [%expect {| function f(){return 1;} const r = f(); export { r }; |}]

let%expect_test "merge_modules deduplicates conflicting export names" =
  let resolve _ = failwith "no resolution needed" in
  let m1 = analyze_js ~resolve "a.js" {|export function f() { return "from a"; }|} in
  let m2 = analyze_js ~resolve "b.js" {|export function f() { return "from b"; }|} in
  let merged = Esm_bundle.merge_modules ~dest:"bundle.js" [ m1; m2 ] in
  print_endline (bundle_to_string merged);
  [%expect
    {| function f(){return "from a";} function f$0(){return "from b";} export { f }; |}]

(* ========== Known issues ==========

   The tests below record the current, incorrect, behavior. *)

let print_result f =
  match bundle_to_string (f ()) with
  | output -> print_endline output
  | exception Assert_failure (file, _, _) ->
      Printf.printf "Assertion failed in %s\n" (Filename.basename file)
  | exception Failure msg -> Printf.printf "Failure: %s\n" msg

let%expect_test "tree shaking, side-effect import of a module without side effects" =
  with_test_dir
  @@ fun ~write ->
  let _consts = write "consts.js" {|export const X = 1;|} in
  let entry = write "bare.js" {|
import './consts.js';
export const y = 2;
|} in
  print_bundle_result ~tree_shake:true entry;
  [%expect {| const y = 2; export { y }; |}]

let%expect_test "tree shaking keeps bindings used inside destructuring patterns" =
  with_test_dir
  @@ fun ~write ->
  let entry =
    write
      "pattern.js"
      {|
function fallback() { return 1; }
const KEY = "k";
export const { a = fallback() } = globalThis.opts;
export const { [KEY]: b } = globalThis.opts;
|}
  in
  print_bundle_result ~tree_shake:true entry;
  [%expect
    {|
    function fallback(){return 1;}
    const KEY = "k";
    const {a: a = fallback()} = globalThis.opts;
    const {[KEY]: b} = globalThis.opts;
    export { b };
    export { a };
    |}]

let%expect_test "reading a missing property of a namespace import" =
  with_test_dir
  @@ fun ~write ->
  let _lib = write "lib.js" {|export const x = 1;|} in
  let entry =
    write
      "optional.js"
      {|
import * as lib from './lib.js';
export const r = lib.optionalHook ? lib.optionalHook() : lib.x;
|}
  in
  print_bundle_result ~tree_shake:false entry;
  [%expect {| const x = 1; const r = void 0 ? (void 0)() : x; export { r }; |}]

let%expect_test "namespace objects are live bindings" =
  with_test_dir
  @@ fun ~write ->
  let _m = write "m.js" {|
export let count = 0;
export function inc() { count++; }
|} in
  let entry =
    write
      "live.js"
      {|
import * as m from './m.js';
m.inc();
export const values = Object.values(m);
|}
  in
  print_bundle_result ~tree_shake:false entry;
  [%expect
    {|
    const m = {get count(){return count;}, get inc(){return inc;}};
    let count = 0;
    function inc(){count++;}
    m.inc();
    const values = Object.values(m);
    export { values };
    |}]

let%expect_test "namespace object used in a cycle before its importer is evaluated" =
  with_test_dir
  @@ fun ~write ->
  let _b =
    write
      "nsb.js"
      {|
import { register } from './nsa.js';
export const x = 1;
register();
|}
  in
  let entry =
    write
      "nsa.js"
      {|
import * as b from './nsb.js';
export function register() { return Object.keys(b); }
|}
  in
  print_bundle_result ~tree_shake:false entry;
  [%expect
    {|
    const b = {get x(){return x;}};
    const x = 1;
    register();
    function register(){return Object.keys(b);}
    export { register };
    |}]

let%expect_test "namespace used inside the index of a dynamic access" =
  with_test_dir
  @@ fun ~write ->
  let _h = write "h.js" {|export function go() { return 1; }|} in
  let _t = write "t.js" {|
export const KEY = "go";
export function init() {}
|} in
  let entry =
    write
      "index.js"
      {|
import * as handlers from './h.js';
import * as T from './t.js';
T.init();
export const r = handlers[T.KEY]();
|}
  in
  print_bundle_result ~tree_shake:false entry;
  [%expect
    {|
    const handlers = {get go(){return go;}};
    function go(){return 1;}
    const KEY = "go";
    function init(){}
    init();
    const r = handlers[KEY]();
    export { r };
    |}]

let%expect_test "entry points exporting the same name" =
  with_test_dir
  @@ fun ~write ->
  let a = write "entrya.js" {|export function init() { return "a"; }|} in
  let b = write "entryb.js" {|export function init() { return "b"; }|} in
  print_bundle_results ~tree_shake:false [ a; b ];
  [%expect
    {| Failure: Conflicting export 'init' in entry points entrya.js and entryb.js |}];
  let _c = write "shared.js" {|export const shared = 1;|} in
  let a = write "entryc.js" {|export { shared } from './shared.js';|} in
  let b = write "entryd.js" {|export { shared } from './shared.js';|} in
  print_bundle_results ~tree_shake:false [ a; b ];
  [%expect {| const shared = 1; export { shared }; |}]

let%expect_test "merge_modules with re-exports" =
  let resolve specifier =
    (* [./a.js] and [./b.js] are merged into [bundle.js] *)
    match specifier with
    | "./a.js" | "./b.js" -> Some (Esm.ModuleId.of_path "bundle.js")
    | _ -> Some (Esm.ModuleId.of_path specifier)
  in
  let m1 =
    analyze_js
      ~resolve
      "a.js"
      {|
export { helper } from './other.js';
export { local as renamed } from './b.js';
|}
  in
  let m2 =
    analyze_js
      ~resolve
      "b.js"
      {|
export * from './star.js';
export * from './a.js';
export const local = 1;
|}
  in
  print_result (fun () -> Esm_bundle.merge_modules ~dest:"bundle.js" [ m1; m2 ]);
  [%expect
    {|
    const local = 1;
    export { local as renamed };
    export { helper } from "./other.js";
    export { local };
    export * from "./star.js";
    |}]

let%expect_test "merge_modules with imports that cannot be substituted" =
  let resolve specifier =
    (* [./a.js] and [./b.js] are merged into [bundle.js] *)
    match specifier with
    | "./a.js" | "./b.js" -> Some (Esm.ModuleId.of_path "bundle.js")
    | _ -> Some (Esm.ModuleId.of_path specifier)
  in
  let a =
    analyze_js
      ~resolve
      "a.js"
      {|
export const foo = 42;
export { ext } from './ext.js';
|}
  in
  let b =
    analyze_js
      ~resolve
      "b.js"
      {|
import * as rt from './a.js';
import { ext } from './a.js';
export function useFoo() { return rt.foo + ext + Object.keys(rt).length; }
|}
  in
  print_result (fun () -> Esm_bundle.merge_modules ~dest:"bundle.js" [ a; b ]);
  [%expect
    {|
    import { ext as ext$0 } from "./ext.js";
    import { ext } from "./ext.js";
    const
     rt =
       {get ext(){return ext$0;},
        get foo(){return foo;},
        get useFoo(){return useFoo;}};
    const foo = 42;
    function useFoo(){return rt.foo + ext + Object.keys(rt).length;}
    export { foo };
    export { ext } from "./ext.js";
    export { useFoo };
    |}];
  let b = analyze_js ~resolve "b.js" {|
import { missing } from './a.js';
missing();
|} in
  print_result (fun () -> Esm_bundle.merge_modules ~dest:"bundle.js" [ a; b ]);
  [%expect {| Failure: No export 'missing' in bundle.js |}]

let%expect_test "script_to_module selects fragments and exports aliases" =
  let lexer =
    Parse_js.Lexer.of_string
      {|
//Provides: caml_foo
//Requires: caml_dep, caml_bar
//If: js-string
function caml_foo() { return caml_dep() + caml_bar(); }

//Provides: caml_foo
//If: !js-string
function caml_foo() { return 2; }

//Provides: caml_bar
//Requires: caml_dep
//Alias: caml_baz
function caml_bar() { return caml_dep(); }

//Provides: caml_env
function caml_env() { return "generic"; }

//Provides: caml_env
//If: browser
function caml_env() { return "browser"; }

//Provides: caml_env
//If: nodejs
function caml_env() { return "node"; }
|}
  in
  let p, toks = Parse_js.parse' `Script lexer in
  let fragments = Linker.Fragment.attach_annot p toks in
  let convert target_env =
    print_result (fun () ->
        Linker.Fragment.script_to_module
          ~target_env
          ~runtime_import:(Utf8_string.of_string_exn "./runtime.js")
          fragments)
  in
  convert Target_env.Isomorphic;
  [%expect
    {|
    import { caml_dep } from "./runtime.js";
    function caml_foo(){return caml_dep() + caml_bar();}
    export { caml_foo };
    function caml_bar(){return caml_dep();}
    export { caml_bar, caml_bar as caml_baz };
    function caml_env(){return "generic";}
    export { caml_env };
    |}];
  convert Target_env.Nodejs;
  [%expect
    {|
    import { caml_dep } from "./runtime.js";
    function caml_foo(){return caml_dep() + caml_bar();}
    export { caml_foo };
    function caml_bar(){return caml_dep();}
    export { caml_bar, caml_bar as caml_baz };
    function caml_env(){return "node";}
    export { caml_env };
    |}]
