;; Wasm_of_ocaml runtime support
;; http://www.ocsigen.org/js_of_ocaml/
;;
;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Lesser General Public License as published by
;; the Free Software Foundation, with linking exception;
;; either version 2.1 of the License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Lesser General Public License for more details.
;;
;; You should have received a copy of the GNU Lesser General Public License
;; along with this program; if not, write to the Free Software
;; Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.

(module
   (import "bigarray" "caml_uint8_array_of_string"
      (func $caml_uint8_array_of_string (param (ref eq)) (result (ref eq))))
   (import "jslib" "js_of_value"
      (func $js_of_value (param (ref eq)) (result externref)))
   (import "jslib" "value_of_js"
      (func $value_of_js (param externref) (result (ref eq))))
   (import "jslib" "caml_jsstring_of_string"
      (func $caml_jsstring_of_string (param (ref eq)) (result (ref eq))))
   ;; The loaders instantiate modules against the runtime's imports/options,
   ;; obtained through $get_link_state and passed as an extra first parameter.
   (import "bindings" "get_link_state"
      (func $get_link_state (result (ref extern))))
   (import "js" "wasm_load_module"
      (func $load_module (param (ref extern)) (param externref) (result externref)))
   (import "js" "wasm_load_wasmo"
      (func $load_wasmo (param (ref extern)) (param externref)))
   (import "js" "wasm_register_fragments"
      (func $register_fragments
         (param (ref extern)) (param externref) (param externref)))
   (import "stdlib" "link_info"
      (global $link_info (mut (ref $block))))

   (type $block (array (mut (ref eq))))

(@if (not $wasi)
(@then
   (func (export "caml_wasm_load_module")
      (param $str (ref eq)) (result (ref eq))
      (call $value_of_js
         (call $load_module (call $get_link_state)
            (call $js_of_value
               (call $caml_uint8_array_of_string (local.get $str))))))

   (func (export "caml_wasm_load_wasmo")
      (param $str (ref eq)) (result (ref eq))
      (call $load_wasmo (call $get_link_state)
         (call $js_of_value
            (call $caml_uint8_array_of_string (local.get $str))))
      (ref.i31 (i32.const 0)))

   (func (export "caml_wasm_register_fragments")
      (param $unit_name (ref eq)) (param $source (ref eq)) (result (ref eq))
      (call $register_fragments (call $get_link_state)
         (call $js_of_value
            (call $caml_jsstring_of_string (local.get $unit_name)))
         (call $js_of_value
            (call $caml_jsstring_of_string (local.get $source))))
      (ref.i31 (i32.const 0)))
))

   ;; Field index for prim_count in link_info (must match stdlib.wat)
   (global $LINK_INFO_PRIM_COUNT i32 (i32.const 3))

   ;; Standard OCaml dynlink primitives

(@if (and (>= $ocaml_version (5 1 0)) (not $oxcaml))
(@then
   (func (export "caml_dynlink_open_lib")
      (param (ref eq)) (result (ref eq))
      (ref.i31 (i32.const 0)))
)
(@else
   (func (export "caml_dynlink_open_lib")
      (param (ref eq)) (param (ref eq)) (result (ref eq))
      (ref.i31 (i32.const 0)))
))

   (func (export "caml_dynlink_close_lib")
      (param (ref eq)) (result (ref eq))
      (ref.i31 (i32.const 0)))

   (func (export "caml_dynlink_lookup_symbol")
      (param (ref eq)) (param (ref eq)) (result (ref eq))
      (ref.i31 (i32.const 0)))

   (func (export "caml_dynlink_add_primitive")
      (param (ref eq)) (result (ref eq))
      (local $idx i32)
      (local.set $idx
         (i31.get_u
            (ref.cast (ref i31)
               (array.get $block (global.get $link_info)
                  (global.get $LINK_INFO_PRIM_COUNT)))))
      (array.set $block (global.get $link_info)
         (global.get $LINK_INFO_PRIM_COUNT)
         (ref.i31 (i32.add (local.get $idx) (i32.const 1))))
      (ref.i31 (local.get $idx)))

   (func (export "caml_dynlink_get_current_libs")
      (param (ref eq)) (result (ref eq))
      (array.new_fixed $block 1 (ref.i31 (i32.const 0))))

(@if (>= $ocaml_version (5 5 0))
(@then
   (func (export "caml_dynlink_parse_ld_conf")
      (param (ref eq)) (result (ref eq))
      (ref.i31 (i32.const 0)))
))
)
