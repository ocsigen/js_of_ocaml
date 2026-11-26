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
(@if $wasi
(@then
   (type $path_op (func (param i32 i32 i32) (result i32)))
   (import "libc" "memory" (memory 2))
   (import "libc" "free" (func $free (param i32)))
   (import "wasi_memory" "checked_malloc"
      (func $checked_malloc (param i32) (result i32)))
   (import "wasi_memory" "get_buffer" (func $get_buffer (result i32)))
   (import "wasi_memory" "write_string_to_memory"
      (func $write_string_to_memory (param i32 i32 (ref eq)) (result i32)))
   (import "wasi_memory" "blit_memory_to_string"
      (func $blit_memory_to_string (param i32 i32) (result (ref $bytes))))
   (import "wasi_snapshot_preview1" "fd_prestat_get"
      (func $fd_prestat_get (param i32 i32) (result i32)))
   (import "wasi_snapshot_preview1" "fd_prestat_dir_name"
      (func $fd_prestat_dir_name (param i32 i32 i32) (result i32)))
   (import "wasi_snapshot_preview1" "path_rename"
      (func $path_rename (param i32 i32 i32 i32 i32 i32) (result i32)))
   (import "wasi_snapshot_preview1" "path_unlink_file"
      (func $path_unlink_file (type $path_op)))
   (import "wasi_snapshot_preview1" "path_create_directory"
      (func $path_create_directory (type $path_op)))
   (import "wasi_snapshot_preview1" "path_remove_directory"
      (func $path_remove_directory (type $path_op)))
   (import "wasi_snapshot_preview1" "path_filestat_get"
      (func $path_filestat_get (param i32 i32 i32 i32 i32) (result i32)))
   (import "wasi_snapshot_preview1" "path_open"
      (func $path_open (param i32 i32 i32 i32 i32 i64 i64 i32 i32) (result i32)))
   (import "wasi_snapshot_preview1" "fd_readdir"
      (func $fd_readddir (param i32 i32 i32 i64 i32) (result i32)))
   (import "wasi_snapshot_preview1" "fd_close"
      (func $fd_close (param i32) (result i32)))
   (import "sys" "caml_handle_sys_error"
      (func $caml_handle_sys_error (param (ref eq) i32)))
   (import "sys" "caml_handle_sys_error_if"
      (func $caml_handle_sys_error_if (param (ref eq) i32)))
)
(@else
   (import "js" "wasm_on_windows" (global $on_windows i32))
   (import "js" "wasm_getcwd" (func $getcwd (result externref)))
   (import "js" "wasm_tmpdir" (func $tmpdir (result externref)))
   (import "js" "wasm_chdir" (func $chdir (param externref)))
   (import "js" "wasm_mkdir" (func $mkdir (param externref) (param i32)))
   (import "js" "wasm_rmdir" (func $rmdir (param externref)))
   (import "js" "wasm_unlink" (func $unlink (param externref)))
   (import "js" "wasm_read_dir"
      (func $read_dir (param externref) (result (ref extern))))
   (import "js" "wasm_file_exists"
      (func $file_exists (param externref) (result (ref eq))))
   (import "js" "wasm_filepath_exists"
      (func $filepath_exists (param externref) (result (ref eq))))
   (import "js" "wasm_is_directory"
      (func $is_directory (param externref) (result (ref eq))))
   (import "js" "wasm_is_file"
      (func $is_file (param externref) (result (ref eq))))
   (import "js" "wasm_register_file"
      (func $register_file (param externref externref) (result i32)))
   (import "js" "wasm_read_file"
      (func $read_file (param externref) (result externref)))
   (import "js" "wasm_rename" (func $rename (param externref) (param externref)))
   (import "jslib" "value_of_js"
      (func $value_of_js (param externref) (result (ref eq))))
   (import "jslib" "js_of_value"
      (func $js_of_value (param (ref eq)) (result externref)))
   (import "jslib" "caml_string_of_jsstring"
      (func $caml_string_of_jsstring (param (ref eq)) (result (ref eq))))
   (import "jslib" "caml_jsstring_of_string"
      (func $caml_jsstring_of_string (param (ref eq)) (result (ref eq))))
   (import "jslib" "caml_js_to_string_array"
      (func $caml_js_to_string_array (param $a (ref extern)) (result (ref eq))))
   (import "fail" "javascript_exception"
      (tag $javascript_exception (param externref)))
   (import "sys" "caml_handle_sys_error"
      (func $caml_handle_sys_error (param externref)))
   (import "bigarray" "caml_uint8_array_of_string"
      (func $caml_uint8_array_of_string (param (ref eq)) (result (ref eq))))
   (import "bigarray" "caml_string_of_uint8_array"
      (func $caml_string_of_uint8_array (param (ref eq)) (result (ref eq))))
   (import "js" "wasm_create_file"
      (func $create_file (param externref externref)))
   (import "js" "wasm_fs_init" (func $fs_init))
   ;; A JavaScript function calling [caml_fs_autoload]
   (import "bindings" "fs_autoload" (global $fs_autoload (ref extern)))
   ;; A JavaScript function calling [caml_fs_load]
   (import "bindings" "fs_load" (global $fs_load (ref extern)))
   (import "js" "wasm_register_lazy_file"
      (func $register_lazy_file
         (param (ref extern) externref i32 (ref eq)) (result i32)))
   (import "js" "wasm_mount_autoload"
      (func $mount_autoload (param (ref extern) externref (ref eq))))
   (import "js" "wasm_unmount" (func $unmount (param externref)))
   (import "js" "wasm_mount_points" (func $mount_points (result (ref extern))))
   (import "jslib" "caml_js_fun_call"
      (func $caml_js_fun_call (param (ref eq)) (param (ref eq)) (result (ref eq))))
))
   (import "string" "caml_string_concat"
      (func $caml_string_concat (param (ref eq) (ref eq)) (result (ref eq))))
   (import "fail" "caml_raise_sys_error"
      (func $caml_raise_sys_error (param (ref eq))))
   (import "fail" "caml_failwith" (func $caml_failwith (param (ref eq))))

   (type $bytes (array (mut i8)))
   (type $block (array (mut (ref eq))))

(@if $wasi
(@then
   (type $preopen
      (struct
         (field $prefix (ref $bytes))
         (field $fd i32)
         (field $next (ref null $preopen))))

   (global $preopens (mut (ref null $preopen)) (ref.null $preopen))

   (global $preopens_initialized (mut i32) (i32.const 0))

   (func $normalize_prefix (param $prefix (ref $bytes)) (result (ref $bytes))
      (local $i i32) (local $len i32) (local $c i32) (local $res (ref $bytes))
      (local.set $len (array.len (local.get $prefix)))
      (loop $loop
         (if (i32.lt_u (local.get $i) (local.get $len))
            (then
               (local.set $c
                  (array.get_u $bytes (local.get $prefix) (local.get $i)))
               (if (i32.eq (local.get $c) (i32.const 47)) ;; '/'
                  (then
                     (local.set $i (i32.add (local.get $i) (i32.const 1)))
                     (br $loop)))
               (if (i32.eq (local.get $c) (i32.const 46)) ;; '.'
                  (then
                     (if (i32.eq (local.get $i)
                            (i32.sub (local.get $len) (i32.const 1)))
                        (then
                           (local.set $i (i32.add (local.get $i) (i32.const 1)))
                           (br $loop))
                        (else
                           (local.set $c
                              (array.get_u $bytes (local.get $prefix)
                                 (i32.add (local.get $i) (i32.const 1))))
                           (if (i32.eq (local.get $c) (i32.const 47)) ;; '/'
                              (then
                                 (local.set $i
                                    (i32.add (local.get $i) (i32.const 2)))
                                 (br $loop))))))))))
      (if (i32.eq (local.get $i) (local.get $len))
         (then (return (@string ""))))
      ;; [$i] points at the first non-prefix character. When some leading
      ;; component was stripped ([$i] > 1, e.g. "./x" or "//x") keep one
      ;; leading slash by copying from [$i - 1]. For a plain relative prefix
      ;; ([$i] = 0, e.g. "x") or a single leading slash ([$i] = 1) the prefix
      ;; is already normalized, so return it unchanged. Subtracting from
      ;; [$i = 0] would wrap to a huge unsigned index and trap the copy.
      (if (i32.gt_u (local.get $i) (i32.const 1))
         (then
            (local.set $i (i32.sub (local.get $i) (i32.const 1)))
            (local.set $res
               (array.new $bytes (i32.const 0)
                  (i32.sub (local.get $len) (local.get $i))))
            (array.copy $bytes $bytes
               (local.get $res) (i32.const 0)
               (local.get $prefix) (local.get $i)
               (i32.sub (local.get $len) (local.get $i)))
            (return (local.get $res))))
      (return (local.get $prefix)))

   (func $get_preopens (result (ref null $preopen))
      (local $fd i32) (local $buffer i32) (local $res i32) (local $len i32)
      (if $done (i32.eqz (global.get $preopens_initialized))
         (then
            (local.set $buffer (call $get_buffer))
            (local.set $fd (i32.const 3))
            (loop $loop
               (local.set $res
                  (call $fd_prestat_get (local.get $fd) (local.get $buffer)))
               (br_if $done (i32.eq (local.get $res) (i32.const 8))) ;; EBADF
               (block $skip
                  (br_if $skip
                     (i32.eqz
                        (i32.and (i32.eqz (local.get $res))
                           (i32.eqz (i32.load8_u (local.get $buffer))))))
                  (local.set $len (i32.load offset=4 (local.get $buffer)))
                  (local.set $res
                     (call $fd_prestat_dir_name
                        (local.get $fd) (local.get $buffer) (local.get $len)))
                  (br_if $skip (local.get $res))
                  (global.set $preopens
                     (struct.new $preopen
                        (call $normalize_prefix
                           (call $blit_memory_to_string
                              (local.get $buffer) (local.get $len)))
                        (local.get $fd)
                        (global.get $preopens))))
               (local.set $fd (i32.add (local.get $fd) (i32.const 1)))
               (br $loop))
            (global.set $preopens_initialized (i32.const 1))))
      (global.get $preopens))

   (global $current_dir (mut (ref $bytes)) (@string ""))

   (@string $root_dir "/")

   (func $make_absolute
      (param $path (ref $bytes)) (result (ref $bytes))
      (local $need_slash i32) (local $i i32) (local $abs_path (ref $bytes))
      (if (i32.eqz (array.len (local.get $path)))
         (then ;; empty path: left empty here; wasi_resolve_path rejects it
               ;; with ENOENT before resolution, like native (stat ""/open
               ;; "" etc.). It cannot be rejected from the resolved path
               ;; because "" would also match the current-directory preopen.
            (return (local.get $path))))
      (if (i32.eq (i32.const 47) ;; '/'
             (array.get_u $bytes (local.get $path) (i32.const 0)))
         (then ;; absolute path
            (return (local.get $path))))
      (if (i32.and
             (i32.eq (i32.const 46) ;; '.'
                (array.get_u $bytes (local.get $path) (i32.const 0)))
             (i32.eq (array.len (local.get $path)) (i32.const 1)))
         (then
            ;; "."
            (return (global.get $current_dir))))
      (if (i32.ge_u (array.len (local.get $path)) (i32.const 2))
         (then
            (if (i32.and
                   (i32.eq (i32.const 46) ;; '.'
                      (array.get_u $bytes (local.get $path) (i32.const 0)))
                   (i32.eq (i32.const 47) ;; '/'
                      (array.get_u $bytes (local.get $path) (i32.const 1))))
               (then ;; starts with "./"
                  (local.set $i (i32.const 2))))))
      (if (i32.eq (local.get $i) (array.len (local.get $path)))
         (then ;; "./"
            (return (global.get $current_dir))))
      (local.set $need_slash
         (if (result i32) (array.len (global.get $current_dir))
            (then
               (i32.ne (i32.const 47) ;; '/'
                  (array.get_u $bytes (global.get $current_dir)
                     (i32.sub (array.len (global.get $current_dir))
                        (i32.const 1)))))
            (else
               (i32.const 1))))
      (local.set $abs_path
         (array.new $bytes (i32.const 0)
            (i32.add (array.len (global.get $current_dir))
               (i32.add (i32.sub (local.get $need_slash) (local.get $i))
                  (array.len (local.get $path))))))
      (array.copy $bytes $bytes
         (local.get $abs_path) (i32.const 0)
         (global.get $current_dir) (i32.const 0)
         (array.len (global.get $current_dir)))
      (array.set $bytes (local.get $abs_path)
         (array.len (global.get $current_dir))
         (i32.const 47)) ;; '/'
      (array.copy $bytes $bytes
         (local.get $abs_path)
         (i32.add (array.len (global.get $current_dir))
            (local.get $need_slash))
         (local.get $path) (local.get $i)
         (i32.sub (array.len (local.get $path)) (local.get $i)))
      (local.get $abs_path))

   (func $wasi_chdir (export "wasi_chdir") (param $name (ref eq))
      (local $abs_path (ref $bytes)) (local $path (ref $bytes)) (local $i i32)
      (local.set $abs_path
         (call $make_absolute (ref.cast (ref $bytes) (local.get $name))))
      (local.set $i (i32.sub (array.len (local.get $abs_path)) (i32.const 1)))
      ;; remove trailing slashes
      (loop $loop
         (if (i32.ge_s (local.get $i) (i32.const 0))
            (then
               (if (i32.eq (i32.const 47) ;; '/'
                      (array.get_u $bytes (local.get $abs_path) (local.get $i)))
                  (then
                     (local.set $i (i32.sub (local.get $i) (i32.const 1)))
                     (br $loop))))))
      (local.set $i (i32.add (local.get $i) (i32.const 1)))
      (if (i32.lt_u (local.get $i) (array.len (local.get $abs_path)))
         (then
            (local.set $path (array.new $bytes (i32.const 0) (local.get $i)))
            (array.copy $bytes $bytes
               (local.get $path) (i32.const 0)
               (local.get $abs_path) (i32.const 0)
               (local.get $i))
            (local.set $abs_path (local.get $path))))
      (global.set $current_dir (local.get $abs_path)))

   (func $prefix_match
      (param $prefix (ref $bytes)) (param $path (ref $bytes)) (result i32)
      (local $i i32) (local $len i32)
      (local.set $len (array.len (local.get $prefix)))
      ;; A preopen prefix may carry a trailing slash (e.g. "--dir=tmp/");
      ;; ignore it so it still matches "<prefix>/<rest>". The length guard
      ;; must be an enclosing `if`: `i32.and` evaluates both operands, so
      ;; folding it in would still read $prefix[$len - 1] when $len is 0.
      (if (i32.gt_u (local.get $len) (i32.const 0))
         (then
            (if (i32.eq (array.get_u $bytes (local.get $prefix)
                           (i32.sub (local.get $len) (i32.const 1)))
                        (i32.const 47)) ;; '/'
               (then (local.set $len (i32.sub (local.get $len) (i32.const 1)))))))
      (if (i32.lt_u (array.len (local.get $path)) (local.get $len))
         (then (return (i32.const 0))))
      (if (i32.gt_u (array.len (local.get $path)) (local.get $len))
         (then
            (if (i32.ne (array.get_u $bytes (local.get $path) (local.get $len))
                   (i32.const 47))
               (then (return (i32.const 0))))))
      (loop $loop
         (if (i32.lt_u (local.get $i) (local.get $len))
            (then
               (if (i32.ne (array.get_u $bytes (local.get $path) (local.get $i))
                      (array.get_u $bytes (local.get $prefix) (local.get $i)))
                  (then (return (i32.const 0))))
               (local.set $i (i32.add (local.get $i) (i32.const 1)))
               (br $loop))))
      (return (i32.const 1)))

   (func $resolve_abs_path
      (param $path (ref $bytes)) (result i32 (ref $bytes))
      (local $fd i32) (local $len i32) (local $i i32)
      (local $preopens (ref null $preopen)) (local $current (ref $preopen))
      (local $prefix (ref $bytes)) (local $rel_path (ref $bytes))
      (local.set $preopens (call $get_preopens))
      (local.set $i (i32.const -1))
      (block $done
         (loop $loop
            (local.set $current (br_on_null $done (local.get $preopens)))
            (local.set $prefix
               (struct.get $preopen $prefix (local.get $current)))
            (if (i32.and
                   (i32.gt_s (array.len (local.get $prefix)) (local.get $i))
                   (call $prefix_match (local.get $prefix) (local.get $path)))
               (then
                  (local.set $fd (struct.get $preopen $fd (local.get $current)))
                  (local.set $i (array.len (local.get $prefix)))))
            (local.set $preopens
               (struct.get $preopen $next (local.get $current)))
            (br $loop)))
      (if (i32.eq (local.get $i) (i32.const -1))
         (then ;; not found
            (return (i32.const -1) (@string ""))))
      ;; skip leading slashes
      (local.set $len (local.get $i))
      (loop $loop
         (if (i32.lt_u (local.get $i) (array.len (local.get $path)))
            (then
               (if (i32.eq (array.get_u $bytes (local.get $path) (local.get $i))
                      (i32.const 47)) ;; 47
                  (then
                     (local.set $i (i32.add (local.get $i) (i32.const 1)))
                     (br $loop)))
               (local.set $rel_path
                  (array.new $bytes (i32.const 0)
                     (i32.sub (array.len (local.get $path)) (local.get $i))))
               (array.copy $bytes $bytes
                  (local.get $rel_path) (i32.const 0)
                  (local.get $path) (local.get $i)
                  (i32.sub (array.len (local.get $path)) (local.get $i)))
               (return
                  (local.get $fd) (local.get $rel_path)))))
      (return (local.get $fd) (@string ".")))

   (func $wasi_resolve_path (export "wasi_resolve_path")
      (param $vpath (ref eq))
      (result (;fd;) i32 (;address;) i32 (;length;) i32)
      (local $res_0 i32) (local $res_1 (ref $bytes))
      (local $p i32)
      ;; An empty path matches no entry and fails with ENOENT like native,
      ;; rather than resolving to the current directory. This is checked on
      ;; the original path: make_absolute would turn "" into current_dir,
      ;; which is indistinguishable from ".".
      (if (i32.eqz (array.len (ref.cast (ref $bytes) (local.get $vpath))))
         (then (return (i32.const -1) (i32.const 0) (i32.const 0))))
      (call $resolve_abs_path
         (call $make_absolute
            (ref.cast (ref $bytes) (local.get $vpath))))
      (local.set $res_1)
      (local.set $res_0)
      (if (i32.ge_s (local.get $res_0) (i32.const 0))
         (then
            (local.set $p
               (call $write_string_to_memory
                  (i32.const 0) (i32.const 0)
                  (local.get $res_1)))))
      (return
         (local.get $res_0)
         (local.get $p)
         (array.len (local.get $res_1))))

   (func $caml_sys_resolve_path (export "caml_sys_resolve_path")
      (param $path (ref eq)) (result i32 i32 i32)
      (local $res_0 i32) (local $res_1 i32) (local $res_2 i32)
      (call $wasi_resolve_path (local.get $path))
      (local.set $res_2)
      (local.set $res_1)
      (local.set $res_0)
      (if (i32.lt_s (local.get $res_0) (i32.const 0))
         (then ;; ENOENT
            (call $caml_handle_sys_error (local.get $path) (i32.const 44))))
      (local.get $res_0) (local.get $res_1) (local.get $res_2))
))

(@if $wasi
(@then
   ;; Resolve $name, invoke a path-based syscall $f on it, free the
   ;; resolved buffer and raise a Sys_error labelled $name on failure.
   (func $sys_path_op
      (param $name (ref eq)) (param $f (ref $path_op)) (result (ref eq))
      (local $p_fd i32) (local $p_addr i32) (local $p_len i32) (local $res i32)
      (call $caml_sys_resolve_path (local.get $name))
      (local.set $p_len)
      (local.set $p_addr)
      (local.set $p_fd)
      (local.set $res
         (call_ref $path_op
            (local.get $p_fd)
            (local.get $p_addr)
            (local.get $p_len)
            (local.get $f)))
      (call $free (local.get $p_addr))
      (call $caml_handle_sys_error_if (local.get $name) (local.get $res))
      (ref.i31 (i32.const 0)))

   (func (export "caml_sys_getcwd")
      (export "unix_getcwd") (export "caml_unix_getcwd")
      (param (ref eq)) (result (ref eq))
      (if (array.len (global.get $current_dir))
         (then (return (global.get $current_dir))))
      (global.get $root_dir))
)
(@else
   (func (export "caml_sys_getcwd")
      (param (ref eq)) (result (ref eq))
      (try (result (ref eq))
         (do
            (call $caml_string_of_jsstring (call $value_of_js (call $getcwd))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)
            (ref.i31 (i32.const 0)))))
))

(@if $wasi
(@then
   (func (export "caml_sys_chdir")
      (param $name (ref eq)) (result (ref eq))
      (local $p_fd i32) (local $p_addr i32) (local $p_len i32)
      (local $buffer i32) (local $res i32) (local $kind i32)
      (call $caml_sys_resolve_path (local.get $name))
      (local.set $p_len)
      (local.set $p_addr)
      (local.set $p_fd)
      (local.set $buffer (call $get_buffer))
      (local.set $res
         (call $path_filestat_get
            (local.get $p_fd)
            (i32.const 1)
            (local.get $p_addr)
            (local.get $p_len)
            (local.get $buffer)))
      (call $free (local.get $p_addr))
      (call $caml_handle_sys_error_if (local.get $name) (local.get $res))
      (local.set $kind (i32.load8_u offset=16 (local.get $buffer)))
      (if (i32.ne (local.get $kind) (i32.const 3))
         (then
            (call $caml_handle_sys_error
               (local.get $name) (i32.const 54)))) ;; ENOTDIR
      (call $wasi_chdir (local.get $name))
      (ref.i31 (i32.const 0)))
)
(@else
   (func (export "caml_sys_chdir")
      (param $name (ref eq)) (result (ref eq))
      (try
         (do
            (call $chdir
               (call $js_of_value
                  (call $caml_jsstring_of_string (local.get $name)))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)))
      (ref.i31 (i32.const 0)))
))

(@if $wasi
(@then
   (func (export "caml_sys_mkdir")
      (param $name (ref eq)) (param $perm (ref eq)) (result (ref eq))
      (return_call $sys_path_op (local.get $name)
         (ref.func $path_create_directory)))
)
(@else
   (func (export "caml_sys_mkdir")
      (param $name (ref eq)) (param $perm (ref eq)) (result (ref eq))
      (try
         (do
            (call $mkdir
               (call $js_of_value
                  (call $caml_jsstring_of_string (local.get $name)))
               (i31.get_u (ref.cast (ref i31) (local.get $perm)))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)))
      (ref.i31 (i32.const 0)))
))

(@if $wasi
(@then
   (func (export "caml_sys_read_directory")
      (param $name (ref eq)) (result (ref eq))
      (local $p_fd i32) (local $p_addr i32) (local $p_len i32)
      (local $buffer i32) (local $res i32) (local $fd i32)
      (local $buf i32) (local $new_buf i32)
      (local $size i32) (local $pos i32) (local $available i32)
      (local $left i32) (local $namelen i32)
      (local $entry i32) (local $entry_size i32)
      (local $cookie i64) (local $tbl (ref $block)) (local $new_tbl (ref $block))
      (local $i i32) (local $s (ref $bytes))
      (call $caml_sys_resolve_path (local.get $name))
      (local.set $p_len)
      (local.set $p_addr)
      (local.set $p_fd)
      (local.set $buffer (call $get_buffer))
      (local.set $res
         (call $path_open
            (local.get $p_fd)
            (i32.const 1) ;; symlink_follow
            (local.get $p_addr)
            (local.get $p_len)
            (i32.const 2) ;; O_DIRECTORY
            (i64.const 0x4000) ;; allow fd_readdir
            (i64.const 0)
            (i32.const 0)
            (local.get $buffer)))
      (call $free (local.get $p_addr))
      (call $caml_handle_sys_error_if (local.get $name) (local.get $res))
      (local.set $fd (i32.load (local.get $buffer)))
      (local.set $buf (call $checked_malloc (i32.const 512)))
      (local.set $size (i32.const 512))
      (local.set $tbl (array.new $block (ref.i31 (i32.const 0)) (i32.const 50)))
      (local.set $i (i32.const 1))
      (loop $loop
         (block $refill
            (local.set $left (i32.sub (local.get $available) (local.get $pos)))
            (br_if $refill (i32.lt_u (local.get $left) (i32.const 24)))
            (local.set $entry (i32.add (local.get $buf) (local.get $pos)))
            (local.set $namelen (i32.load offset=16 (local.get $entry)))
            (local.set $entry_size (i32.add (local.get $namelen) (i32.const 24)))
            (br_if $refill (i32.lt_u (local.get $left) (local.get $entry_size)))
            (local.set $pos (i32.add (local.get $pos) (local.get $entry_size)))
            (local.set $cookie (i64.load (local.get $entry)))
            (if (i32.eq (local.get $i) (array.len (local.get $tbl)))
               (then
                  (local.set $new_tbl
                     (array.new $block (ref.i31 (i32.const 0))
                        (i32.shl (local.get $i) (i32.const 1))))
                  (array.copy $block $block
                     (local.get $new_tbl) (i32.const 0)
                     (local.get $tbl) (i32.const 0) (local.get $i))
                  (local.set $tbl (local.get $new_tbl))))
            (local.set $s
               (call $blit_memory_to_string
                  (i32.add (local.get $entry) (i32.const 24))
                  (local.get $namelen)))
            ;; skip "." and ".."
            (if (i32.eq (local.get $namelen) (i32.const 2))
               (then
                  (br_if $loop
                     (i32.and
                        (i32.eq (i32.const 46)
                           (array.get_u $bytes (local.get $s) (i32.const 0)))
                        (i32.eq (i32.const 46)
                           (array.get_u $bytes (local.get $s) (i32.const 1))))))
               (else
                  (if (i32.eq (local.get $namelen) (i32.const 1))
                     (then
                        (br_if $loop
                           (i32.eq
                              (array.get_u $bytes (local.get $s) (i32.const 0))
                              (i32.const 46)))))))
            (array.set $block (local.get $tbl) (local.get $i) (local.get $s))
            (local.set $i (i32.add (local.get $i) (i32.const 1)))
            (br $loop))
         ;; refill
         (if (i32.lt_u (local.get $size) (local.get $entry_size))
            (then
               ;; the entry does not fit
               (local.set $new_buf
                  (call $checked_malloc (local.get $entry_size)))
               (call $free (local.get $buf))
               (local.set $buf (local.get $new_buf))
               (local.set $size (local.get $entry_size))
               ;; discard the stale buffer contents: the grown buffer must be
               ;; refilled from $cookie, and a stale $available would otherwise
               ;; falsely trigger the short-read termination below
               (local.set $available (i32.const 0))))
         (block $done
            (br_if $done
               (i32.and
                  (i32.ne (i32.const 0) (local.get $available))
                  (i32.lt_u (local.get $available) (local.get $size))))
            (local.set $res
               (call $fd_readddir
                  (local.get $fd)
                  (local.get $buf)
                  (local.get $size)
                  (local.get $cookie)
                  (local.get $buffer)))
            (if (local.get $res)
               (then
                  (call $free (local.get $buf))
                  (drop (call $fd_close (local.get $fd)))
                  (call $caml_handle_sys_error
                     (local.get $name) (local.get $res))))
            (local.set $available (i32.load (local.get $buffer)))
            (br_if $done (i32.eqz (local.get $available)))
            (local.set $pos (i32.const 0))
            (br $loop)))
      ;; done
      (call $free (local.get $buf))
      (local.set $res (call $fd_close (local.get $fd)))
      (call $caml_handle_sys_error_if (local.get $name) (local.get $res))
      (if (i32.eq (local.get $i) (array.len (local.get $tbl)))
         (then (return (local.get $tbl))))
      (local.set $new_tbl
         (array.new $block (ref.i31 (i32.const 0)) (local.get $i)))
      (array.copy $block $block
         (local.get $new_tbl) (i32.const 0)
         (local.get $tbl) (i32.const 0) (local.get $i))
      (local.get $new_tbl))
)
(@else
   (func (export "caml_sys_read_directory")
      (param $name (ref eq)) (result (ref eq))
      (try (result (ref eq))
         (do
            (call $caml_js_to_string_array
               (call $read_dir
                  (call $js_of_value
                     (call $caml_jsstring_of_string (local.get $name))))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)
            (ref.i31 (i32.const 0)))))
))

(@if $wasi
(@then
   (func (export "caml_sys_rmdir")
      (param $name (ref eq)) (result (ref eq))
      (return_call $sys_path_op (local.get $name)
         (ref.func $path_remove_directory)))
)
(@else
   (func (export "caml_sys_rmdir")
      (param $name (ref eq)) (result (ref eq))
      (try
         (do
            (call $rmdir
               (call $js_of_value
                  (call $caml_jsstring_of_string (local.get $name)))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)))
      (ref.i31 (i32.const 0)))
))

(@if $wasi
(@then
   (func (export "caml_sys_remove")
      (param $name (ref eq)) (result (ref eq))
      (return_call $sys_path_op (local.get $name)
         (ref.func $path_unlink_file)))
)
(@else
   (func (export "caml_sys_remove")
      (param $name (ref eq)) (result (ref eq))
      (try
         (do
            (call $unlink
               (call $js_of_value
                  (call $caml_jsstring_of_string (local.get $name)))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)))
      (ref.i31 (i32.const 0)))
))

(@if $wasi
(@then
   (func (export "caml_sys_rename")
      (param $o (ref eq)) (param $n (ref eq)) (result (ref eq))
      (local $op_fd i32) (local $op_addr i32) (local $op_len i32)
      (local $np_fd i32) (local $np_addr i32) (local $np_len i32)
      (local $res i32) (local $arg (ref eq))
      ;; Resolve both paths without raising, so that the first buffer is
      ;; always freed below even if resolving the second path fails.
      (call $wasi_resolve_path (local.get $o))
      (local.set $op_len)
      (local.set $op_addr)
      (local.set $op_fd)
      (call $wasi_resolve_path (local.get $n))
      (local.set $np_len)
      (local.set $np_addr)
      (local.set $np_fd)
      (local.set $arg (local.get $o))
      (local.set $res (i32.const 44)) ;; ENOENT
      (block $error
         (br_if $error
            (i32.lt_s (local.get $op_fd) (i32.const 0)))
         (local.set $arg (local.get $n))
         (br_if $error
            (i32.lt_s (local.get $np_fd) (i32.const 0)))
         (local.set $arg (local.get $o))
         (local.set $res
            (call $path_rename
               (local.get $op_fd)
               (local.get $op_addr)
               (local.get $op_len)
               (local.get $np_fd)
               (local.get $np_addr)
               (local.get $np_len))))
      (call $free (local.get $op_addr))
      (call $free (local.get $np_addr))
      (call $caml_handle_sys_error_if (local.get $arg) (local.get $res))
      (ref.i31 (i32.const 0)))
)
(@else
   (func (export "caml_sys_rename")
      (param $o (ref eq)) (param $n (ref eq)) (result (ref eq))
      (try
         (do
            (call $rename
               (call $js_of_value (call $caml_jsstring_of_string (local.get $o)))
               (call $js_of_value
                  (call $caml_jsstring_of_string (local.get $n)))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)))
      (ref.i31 (i32.const 0)))
))

(@if $wasi
(@then
   (func (export "caml_sys_file_exists")
      (param $name (ref eq)) (result (ref eq))
      (local $p_fd i32) (local $p_addr i32) (local $p_len i32)
      (local $res i32) (local $buffer i32)
      (call $wasi_resolve_path (local.get $name))
      (local.set $p_len)
      (local.set $p_addr)
      (local.set $p_fd)
      (if (i32.lt_s (local.get $p_fd) (i32.const 0))
         (then
            (call $free (local.get $p_addr))
            (return (ref.i31 (i32.const 0)))))
      (local.set $buffer (call $get_buffer))
      (local.set $res
         (call $path_filestat_get
            (local.get $p_fd)
            (i32.const 1)
            (local.get $p_addr)
            (local.get $p_len)
            (local.get $buffer)))
      (call $free (local.get $p_addr))
      (ref.i31 (i32.eqz (local.get $res))))

   (func (export "caml_sys_filepath_exists")
      (param $name (ref eq)) (result (ref eq))
      (local $p_fd i32) (local $p_addr i32) (local $p_len i32)
      (local $res i32) (local $buffer i32)
      (call $wasi_resolve_path (local.get $name))
      (local.set $p_len)
      (local.set $p_addr)
      (local.set $p_fd)
      (if (i32.lt_s (local.get $p_fd) (i32.const 0))
         (then
            (call $free (local.get $p_addr))
            (return (ref.i31 (i32.const 0)))))
      (local.set $buffer (call $get_buffer))
      (local.set $res
         (call $path_filestat_get
            (local.get $p_fd)
            (i32.const 1)
            (local.get $p_addr)
            (local.get $p_len)
            (local.get $buffer)))
      (call $free (local.get $p_addr))
      (if (i32.or (i32.eq (local.get $res) (i32.const 44)) ;; ENOENT
             (i32.eq (local.get $res) (i32.const 54))) ;; ENOTDIR
         (then (return (ref.i31 (i32.const 0)))))
      (call $caml_handle_sys_error_if (local.get $name) (local.get $res))
      (ref.i31 (i32.const 1)))
)
(@else
   (func (export "caml_sys_file_exists")
      (param $name (ref eq)) (result (ref eq))
      (return_call $file_exists
         (call $js_of_value (call $caml_jsstring_of_string (local.get $name)))))

   (func (export "caml_sys_filepath_exists")
      (param $name (ref eq)) (result (ref eq))
      (try (result (ref eq))
         (do
            (call $filepath_exists
               (call $js_of_value
                  (call $caml_jsstring_of_string (local.get $name)))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)
            (ref.i31 (i32.const 0)))))
))

   (@string $no_such_file ": No such file or directory")

   (func $caml_raise_no_such_file (param $name (ref eq))
      (call $caml_raise_sys_error
         (call $caml_string_concat (local.get $name)
            (global.get $no_such_file))))

(@if $wasi
(@then
   (func (export "caml_read_file_content")
      (param $name (ref eq)) (result (ref eq))
      (call $caml_raise_no_such_file (local.get $name))
      (ref.i31 (i32.const 0)))
)
(@else
   (func (export "caml_read_file_content")
      (param $name (ref eq)) (result (ref eq))
      (local $res externref)
      (try
         (do
            (local.set $res
               (call $read_file
                  (call $js_of_value
                     (call $caml_jsstring_of_string (local.get $name))))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)))
      (if (ref.is_null (local.get $res))
         (then
            (call $caml_raise_no_such_file (local.get $name))
            (return (ref.i31 (i32.const 0)))))
      (return_call $caml_string_of_uint8_array
         (call $value_of_js (local.get $res))))
))

   (@string $cannot_register_file "cannot register file")

(@if $wasi
(@then
   (func (export "caml_create_file")
      (param $name (ref eq)) (param $content (ref eq)) (result (ref eq))
      (ref.i31 (i32.const 0)))
)
(@else
   (func (export "caml_create_file")
      (param $name (ref eq)) (param $content (ref eq)) (result (ref eq))
      (local $registered i32)
      (try
         (do
            (local.set $registered
               (call $register_file
                  (call $js_of_value
                     (call $caml_jsstring_of_string (local.get $name)))
                  (call $js_of_value
                     (call $caml_uint8_array_of_string (local.get $content))))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)))
      (if (i32.eqz (local.get $registered))
         (then (call $caml_failwith (global.get $cannot_register_file))))
      (ref.i31 (i32.const 0)))
))

(@if $wasi
(@then
   (func (export "caml_create_lazy_file")
      (param $name (ref eq)) (param $size (ref eq)) (param $f (ref eq))
      (result (ref eq))
      (ref.i31 (i32.const 0)))
)
(@else
   (func (export "caml_create_lazy_file")
      (param $name (ref eq)) (param $size (ref eq)) (param $f (ref eq))
      (result (ref eq))
      (local $registered i32)
      (try
         (do
            (local.set $registered
               ;; [$size] is negative when the size is not known
               (call $register_lazy_file (global.get $fs_load)
                  (call $js_of_value
                     (call $caml_jsstring_of_string (local.get $name)))
                  (i31.get_s (ref.cast (ref i31) (local.get $size)))
                  (local.get $f))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)))
      (if (i32.eqz (local.get $registered))
         (then (call $caml_failwith (global.get $cannot_register_file))))
      (ref.i31 (i32.const 0)))

   ;; Called by the in-memory device to get the content of a lazy file.
   ;; [$f] is the callback given to [caml_create_lazy_file]: a JavaScript
   ;; function wrapping an OCaml function of type [unit -> string].
   (func (export "caml_fs_load") (param $f (ref eq)) (result externref)
      (call $js_of_value
         (call $caml_uint8_array_of_string
            (call $caml_js_fun_call (local.get $f)
               (array.new_fixed $block 2 (ref.i31 (i32.const 0))
                  (ref.i31 (i32.const 0)))))))
))

   ;; Called when the program starts: [caml_fs_embed_file] for each embedded
   ;; file, then [caml_fs_init], unless compiled with --no-extern-fs.
(@if (not $wasi)
(@then
   ;; Like [caml_create_file], but lets JavaScript exceptions escape: the
   ;; standard library is not initialized yet.
   (func (export "caml_fs_embed_file")
      (param $name (ref eq)) (param $content (ref eq)) (result (ref eq))
      (call $create_file
         (call $js_of_value (call $caml_jsstring_of_string (local.get $name)))
         (call $js_of_value
            (call $caml_uint8_array_of_string (local.get $content))))
      (ref.i31 (i32.const 0)))

   (func (export "caml_fs_init") (result (ref eq))
      (call $fs_init)
      (ref.i31 (i32.const 0)))
))

(@if $wasi
(@then
   (func $caml_sys_file_mode (param $name (ref eq)) (result i32)
      (local $p_fd i32) (local $p_addr i32) (local $p_len i32)
      (local $res i32) (local $buffer i32)
      (call $caml_sys_resolve_path (local.get $name))
      (local.set $p_len)
      (local.set $p_addr)
      (local.set $p_fd)
      (local.set $buffer (call $get_buffer))
      (local.set $res
         (call $path_filestat_get
            (local.get $p_fd)
            (i32.const 1)
            (local.get $p_addr)
            (local.get $p_len)
            (local.get $buffer)))
      (call $free (local.get $p_addr))
      (call $caml_handle_sys_error_if (local.get $name) (local.get $res))
      (i32.load8_u offset=16 (local.get $buffer)))

   (func (export "caml_sys_is_directory")
      (param $name (ref eq)) (result (ref eq))
      (ref.i31
         (i32.eq (call $caml_sys_file_mode (local.get $name)) (i32.const 3))))
)
(@else
   (func (export "caml_sys_is_directory")
      (param $name (ref eq)) (result (ref eq))
      (try (result (ref eq))
         (do
            (call $is_directory
               (call $js_of_value
                  (call $caml_jsstring_of_string (local.get $name)))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)
            (ref.i31 (i32.const 0)))))
))

(@if $wasi
(@then
   (func (export "caml_sys_is_regular_file")
      (param $name (ref eq)) (result (ref eq))
      (ref.i31
         (i32.eq (call $caml_sys_file_mode (local.get $name)) (i32.const 4))))
)
(@else
   (func (export "caml_sys_is_regular_file")
      (param $name (ref eq)) (result (ref eq))
      (try (result (ref eq))
         (do
            (call $is_file
               (call $js_of_value
                  (call $caml_jsstring_of_string (local.get $name)))))
         (catch $javascript_exception
            (call $caml_handle_sys_error)
            (ref.i31 (i32.const 0)))))
))

(@if $wasi
(@then
   (func (export "caml_sys_temp_dir_name") (param (ref eq)) (result (ref eq))
      (@string "/tmp"))
)
(@else
   (func (export "caml_sys_temp_dir_name") (param (ref eq)) (result (ref eq))
      (if (global.get $on_windows)
         (then
            (return_call $caml_string_of_jsstring
               (call $value_of_js (call $tmpdir)))))
      (@string ""))
))

(@if $wasi
(@then
   (func (export "caml_mount_autoload")
      (param (ref eq) (ref eq)) (result (ref eq))
      (ref.i31 (i32.const 0)))

   (func (export "caml_list_mount_point")
      (param (ref eq)) (result (ref eq))
      (ref.i31 (i32.const 0)))

   (func (export "caml_unmount")
      (param (ref eq)) (result (ref eq))
      (ref.i31 (i32.const 0)))
)
(@else
   (func (export "caml_mount_autoload")
      (param $name (ref eq)) (param $f (ref eq)) (result (ref eq))
      (call $mount_autoload (global.get $fs_autoload)
         (call $js_of_value (call $caml_jsstring_of_string (local.get $name)))
         (local.get $f))
      (ref.i31 (i32.const 0)))

   ;; Called by the in-memory device when a file is missing. [$f] is the
   ;; callback given to [caml_mount_autoload]: a JavaScript function
   ;; wrapping an OCaml function of type [string -> string -> string option].
   (func (export "caml_fs_autoload")
      (param $f (ref eq)) (param $prefix externref) (param $name externref)
      (result externref)
      (local $res (ref eq))
      (local.set $res
         (call $caml_js_fun_call (local.get $f)
            (array.new_fixed $block 3 (ref.i31 (i32.const 0))
               (call $caml_string_of_jsstring
                  (call $value_of_js (local.get $prefix)))
               (call $caml_string_of_jsstring
                  (call $value_of_js (local.get $name))))))
      (if (ref.test (ref i31) (local.get $res))
         (then (return (ref.null extern))))
      (call $js_of_value
         (call $caml_uint8_array_of_string
            (array.get $block (ref.cast (ref $block) (local.get $res))
               (i32.const 1)))))

   (func (export "caml_list_mount_point")
      (param (ref eq)) (result (ref eq))
      (local $a (ref $block)) (local $l (ref eq)) (local $i i32)
      (local.set $a
         (ref.cast (ref $block)
            (call $caml_js_to_string_array (call $mount_points))))
      (local.set $l (ref.i31 (i32.const 0)))
      (local.set $i (array.len (local.get $a)))
      (loop $loop
         (if (i32.gt_u (local.get $i) (i32.const 1))
            (then
               (local.set $i (i32.sub (local.get $i) (i32.const 1)))
               (local.set $l
                  (array.new_fixed $block 3 (ref.i31 (i32.const 0))
                     (array.get $block (local.get $a) (local.get $i))
                     (local.get $l)))
               (br $loop))))
      (local.get $l))

   (func (export "caml_unmount")
      (param $name (ref eq)) (result (ref eq))
      (call $unmount
         (call $js_of_value (call $caml_jsstring_of_string (local.get $name))))
      (ref.i31 (i32.const 0)))
))
)
