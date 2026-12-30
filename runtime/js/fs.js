// Js_of_ocaml runtime support
// http://www.ocsigen.org/js_of_ocaml/
// Copyright (C) 2014 Jérôme Vouillon, Hugo Heuzard
// Laboratoire PPS - CNRS Université Paris Diderot
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU Lesser General Public License as published by
// the Free Software Foundation, with linking exception;
// either version 2.1 of the License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Lesser General Public License for more details.
//
// You should have received a copy of the GNU Lesser General Public License
// along with this program; if not, write to the Free Software
// Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.

///////////// Dummy filesystem

//Provides: caml_trailing_slash
function caml_trailing_slash(name) {
  return name.slice(-1) !== "/" ? name + "/" : name;
}

//Provides: caml_current_dir
//Requires: caml_trailing_slash, fs_node_supported, fs_quickjs_supported
var caml_current_dir = (function () {
  if (fs_node_supported() && globalThis.process?.cwd)
    return globalThis.process.cwd().replace(/\\/g, "/");
  if (fs_quickjs_supported()) {
    var r = globalThis.os.getcwd();
    if (r[1] === 0) return r[0];
  }
  return "/static";
})();
caml_current_dir = caml_trailing_slash(caml_current_dir);

//Provides: caml_get_root
//Requires: path_is_absolute
function caml_get_root(path) {
  var x = path_is_absolute(path);
  if (!x) return;
  return x[0] + "/";
}

//Provides: caml_root
//Requires: caml_get_root, caml_current_dir, caml_failwith
var caml_root =
  caml_get_root(caml_current_dir) ||
  caml_failwith("unable to compute caml_root");

//Provides: MlFile
function MlFile() {}

//Provides: path_is_absolute
//Requires: fs_node_supported
//Requires: jsoo_is_win32
function make_path_is_absolute() {
  function posix(path) {
    if (path.charAt(0) === "/") return ["", path.slice(1)];
    return;
  }

  function win32(path) {
    // https://github.com/nodejs/node/blob/b3fcc245fb25539909ef1d5eaa01dbf92e168633/lib/path.js#L56
    var splitDeviceRe =
      /^([a-zA-Z]:|[\\/]{2}[^\\/]+[\\/]+[^\\/]+)?([\\/])?([\s\S]*?)$/;
    var result = splitDeviceRe.exec(path);
    var device = result[1] || "";
    var isUnc = device.length > 0 && device.charAt(1) !== ":";

    // UNC paths are always absolute
    if (result[2] || isUnc) {
      var root = result[1] || "";
      var sep = result[2] || "";
      // The drive letter is not case sensitive: normalize it, so that
      // [c:/dir] and [C:/dir] resolve to the same mount point.
      return [
        isUnc ? root : root.toUpperCase(),
        path.slice(root.length + sep.length),
      ];
    }
    return;
  }
  return jsoo_is_win32 ? win32 : posix;
}
var path_is_absolute = make_path_is_absolute();

//Provides: caml_make_path
//Requires: caml_current_dir
//Requires: caml_jsstring_of_string, path_is_absolute, caml_raise_system_error
function caml_make_path(name, raise_unix) {
  name = caml_jsstring_of_string(name);
  // An empty path is invalid: like native (and the wasm runtime), it must not
  // resolve to the current directory but fail with ENOENT. [raise_unix]
  // selects Unix_error (Unix callers) vs Sys_error (Sys callers).
  if (name === "")
    caml_raise_system_error(
      raise_unix,
      "ENOENT",
      "",
      "No such file or directory",
      "",
    );
  if (!path_is_absolute(name)) name = caml_current_dir + name;
  var comp0 = path_is_absolute(name);
  var comp = comp0[1].split(/[/\\]/);
  var ncomp = [];
  for (var i = 0; i < comp.length; i++) {
    switch (comp[i]) {
      case "..":
        ncomp.pop();
        break;
      case ".":
        break;
      case "":
        break;
      default:
        ncomp.push(comp[i]);
        break;
    }
  }
  ncomp.unshift(comp0[0]);
  ncomp.orig = name;
  return ncomp;
}

// QuickJS filesystem support can be added with by passing
// +fs_quickjs.js to the command line. It's not included by default to
// avoid bloat.

//Provides: MlQuickJSDevice
//Weakdef
class MlQuickJSDevice {}

//Provides: fs_quickjs_supported
//Weakdef
function fs_quickjs_supported() {
  return false;
}

//Provides: caml_sys_open_for_quickjs
//Weakdef
function caml_sys_open_for_quickjs(_fd, _flags) {
  return null;
}

//Provides:jsoo_mount_point
//Requires: MlFakeDevice, MlNodeDevice, MlQuickJSDevice, caml_root, fs_node_supported, fs_quickjs_supported
var jsoo_mount_point = [];
if (fs_node_supported()) {
  jsoo_mount_point.push({
    path: caml_root,
    device: new MlNodeDevice(caml_root),
  });
} else if (fs_quickjs_supported()) {
  jsoo_mount_point.push({
    path: caml_root,
    device: new MlQuickJSDevice(caml_root),
  });
} else {
  jsoo_mount_point.push({
    path: caml_root,
    device: new MlFakeDevice(caml_root),
  });
}
jsoo_mount_point.push({
  path: "/static/",
  device: new MlFakeDevice("/static/"),
});

//Provides:caml_list_mount_point
//Requires: jsoo_mount_point, caml_string_of_jsstring
function caml_list_mount_point() {
  var prev = 0;
  for (var i = 0; i < jsoo_mount_point.length; i++) {
    var old = prev;
    prev = [0, caml_string_of_jsstring(jsoo_mount_point[i].path), old];
  }
  return prev;
}

//Provides: jsoo_win32_console_name
//Requires: jsoo_is_win32, caml_jsstring_of_string
// Windows console device names (CON, CONIN$, CONOUT$). Node resolves a
// relative path against the current directory and prefixes it with \\?\,
// which turns off the recognition of device names, so they must reach it as
// \\.\CONIN$ rather than go through the usual path resolution.
function jsoo_win32_console_name(name) {
  if (!jsoo_is_win32) return;
  var m = /^(?:[\\/]{2}[.?][\\/])?(CON|CONIN\$|CONOUT\$)$/i.exec(
    caml_jsstring_of_string(name),
  );
  if (!m) return;
  return "\\\\.\\" + m[1].toUpperCase();
}

//Provides: jsoo_win32_console_device
//Requires: MlNodeDevice
function jsoo_win32_console_device() {
  if (!jsoo_win32_console_device.device)
    jsoo_win32_console_device.device = new MlNodeDevice("");
  return jsoo_win32_console_device.device;
}

//Provides: resolve_fs_device
//Requires: caml_make_path, jsoo_mount_point, caml_raise_sys_error, caml_get_root, MlNodeDevice, caml_trailing_slash, fs_node_supported
//Requires: jsoo_win32_console_name, jsoo_win32_console_device
function resolve_fs_device(name, raise_unix) {
  var console_name = fs_node_supported() && jsoo_win32_console_name(name);
  if (console_name)
    return {
      path: "",
      device: jsoo_win32_console_device(),
      rest: console_name,
    };
  var path = caml_make_path(name, raise_unix);
  var name = path.join("/");
  var name_slash = caml_trailing_slash(name);
  var res;
  for (var i = 0; i < jsoo_mount_point.length; i++) {
    var m = jsoo_mount_point[i];
    if (
      name_slash.startsWith(m.path) &&
      // The most recent one when a path is mounted several times
      (!res || res.path.length <= m.path.length)
    )
      res = {
        path: m.path,
        device: m.device,
        rest: name.slice(m.path.length, name.length),
      };
  }
  if (!res && fs_node_supported()) {
    var root = caml_get_root(name);
    if (root?.match(/^[a-zA-Z]:\/$/)) {
      var m = { path: root, device: new MlNodeDevice(root) };
      jsoo_mount_point.push(m);
      res = {
        path: m.path,
        device: m.device,
        rest: name.slice(m.path.length, name.length),
      };
    }
  }
  if (res) return res;
  caml_raise_sys_error("no device found for " + name_slash);
}

//Provides: caml_mount_autoload
//Requires: MlFakeDevice, caml_make_path, jsoo_mount_point, caml_trailing_slash
function caml_mount_autoload(name, f) {
  var path = caml_make_path(name);
  var name = caml_trailing_slash(path.join("/"));
  jsoo_mount_point.push({ path: name, device: new MlFakeDevice(name, f) });
  return 0;
}

//Provides: caml_unmount
//Requires: jsoo_mount_point, caml_make_path, caml_trailing_slash
function caml_unmount(name) {
  var path = caml_make_path(name);
  var name = caml_trailing_slash(path.join("/"));
  var idx = -1;
  for (var i = 0; i < jsoo_mount_point.length; i++)
    if (jsoo_mount_point[i].path === name) idx = i;
  if (idx > -1) jsoo_mount_point.splice(idx, 1);
  return 0;
}

//Provides: caml_sys_getcwd
//Requires: caml_current_dir, caml_string_of_jsstring
//Alias: caml_unix_getcwd
//Alias: unix_getcwd
function caml_sys_getcwd() {
  return caml_string_of_jsstring(caml_current_dir);
}

//Provides: caml_sys_chdir
//Requires: caml_current_dir, caml_raise_no_such_file, resolve_fs_device, caml_trailing_slash, caml_jsstring_of_string, caml_raise_system_error
function caml_sys_chdir(dir, raise_unix) {
  var root = resolve_fs_device(dir);
  if (root.device.is_dir(root.rest)) {
    if (root.rest)
      caml_current_dir = caml_trailing_slash(root.path + root.rest);
    else caml_current_dir = root.path;
    return 0;
  } else if (root.device.exists(root.rest)) {
    caml_raise_system_error(
      raise_unix,
      "ENOTDIR",
      "chdir",
      "not a directory",
      caml_jsstring_of_string(dir),
    );
  } else {
    caml_raise_no_such_file(caml_jsstring_of_string(dir), raise_unix, "chdir");
  }
}

//Provides: caml_raise_no_such_file
//Requires: caml_raise_system_error, caml_raise_sys_error
function caml_raise_no_such_file(name, raise_unix, cmd) {
  if (raise_unix)
    caml_raise_system_error(
      raise_unix,
      "ENOENT",
      cmd || "open",
      "no such file or directory",
      name,
    );
  // match the native Sys_error message
  caml_raise_sys_error(name + ": No such file or directory");
}

//Provides: caml_sys_file_exists
//Requires: resolve_fs_device, caml_jsstring_of_string
function caml_sys_file_exists(name) {
  // An empty path exists nowhere; like native, return false rather than
  // resolving "" to the current directory (which always exists).
  if (caml_jsstring_of_string(name) === "") return 0;
  var root = resolve_fs_device(name);
  return root.device.exists(root.rest);
}

//Provides: caml_sys_filepath_exists
//Requires: resolve_fs_device, caml_jsstring_of_string
//Version: >= 5.6
function caml_sys_filepath_exists(name) {
  if (caml_jsstring_of_string(name) === "") return 0;
  var root = resolve_fs_device(name);
  return root.device.filepath_exists(root.rest);
}

//Provides: caml_sys_read_directory
//Requires: caml_string_of_jsstring
//Requires: resolve_fs_device
function caml_sys_read_directory(name) {
  var root = resolve_fs_device(name);
  var a = root.device.readdir(root.rest);
  var l = new Array(a.length + 1).fill(0);
  for (var i = 0; i < a.length; i++) l[i + 1] = caml_string_of_jsstring(a[i]);
  return l;
}

//Provides: caml_sys_remove
//Requires: resolve_fs_device
function caml_sys_remove(name) {
  var root = resolve_fs_device(name);
  return root.device.unlink(root.rest);
}

//Provides: caml_sys_is_directory
//Requires: resolve_fs_device
function caml_sys_is_directory(name) {
  var root = resolve_fs_device(name);
  // The in-memory device has a variant which fails on a missing path
  var a = root.device.isDirectory
    ? root.device.isDirectory(root.rest)
    : root.device.is_dir(root.rest);
  return a ? 1 : 0;
}

//Provides: caml_sys_rename
//Requires: caml_failwith, resolve_fs_device, caml_raise_sys_error
function caml_sys_rename(o, n) {
  var o_root = resolve_fs_device(o);
  var n_root = resolve_fs_device(n);
  if (o_root.device !== n_root.device)
    // native raises Sys_error (strerror of EXDEV)
    caml_raise_sys_error("Invalid cross-device link");
  if (!o_root.device.rename) caml_failwith("caml_sys_rename: not implemented");
  o_root.device.rename(o_root.rest, n_root.rest);
}

//Provides: caml_sys_mkdir
//Requires: resolve_fs_device
function caml_sys_mkdir(name, perm) {
  var root = resolve_fs_device(name);
  root.device.mkdir(root.rest, perm);
  return 0;
}

//Provides: caml_sys_rmdir
//Requires: resolve_fs_device
function caml_sys_rmdir(name) {
  var root = resolve_fs_device(name);
  root.device.rmdir(root.rest);
  return 0;
}

//Provides: caml_ba_map_file
//Requires: caml_failwith
function caml_ba_map_file(_vfd, _kind, _layout, _shared, _dims, _pos) {
  // var data = caml_sys_fds[vfd];
  caml_failwith("caml_ba_map_file not implemented");
}

//Provides: caml_ba_map_file_bytecode
//Requires: caml_ba_map_file
function caml_ba_map_file_bytecode(argv, _argn) {
  // argn === 6
  return caml_ba_map_file(argv[0], argv[1], argv[2], argv[3], argv[4], argv[5]);
}

// Files embedded outside of the runtime, by [build-fs] or [--ofs]. The
// content is a string of bytes, or its base64 encoding when [base64] is
// set; it is decoded by [jsoo_create_file], once the runtime is loaded.
//Provides: jsoo_create_file_extern
function jsoo_create_file_extern(name, content, base64) {
  if (globalThis.jsoo_create_file)
    globalThis.jsoo_create_file(name, content, base64);
  else {
    if (!globalThis.jsoo_fs_tmp) globalThis.jsoo_fs_tmp = [];
    globalThis.jsoo_fs_tmp.push({
      name: name,
      content: content,
      base64: base64,
    });
  }
  return 0;
}

//Provides: caml_fs_init
//Requires: jsoo_create_file
function caml_fs_init() {
  var tmp = globalThis.jsoo_fs_tmp;
  if (tmp) {
    for (var i = 0; i < tmp.length; i++) {
      jsoo_create_file(tmp[i].name, tmp[i].content, tmp[i].base64);
    }
  }
  globalThis.jsoo_create_file = jsoo_create_file;
  globalThis.jsoo_fs_tmp = [];
  return 0;
}

//Provides: caml_create_file
//Requires: caml_failwith, resolve_fs_device
function caml_create_file(name, content) {
  var root = resolve_fs_device(name);
  if (!root.device.register) caml_failwith("cannot register file");
  root.device.register(root.rest, content);
  return 0;
}

//Provides: caml_create_lazy_file
//Requires: caml_failwith, resolve_fs_device
function caml_create_lazy_file(name, size, f) {
  var root = resolve_fs_device(name);
  if (!root.device.register_lazy) caml_failwith("cannot register file");
  root.device.register_lazy(root.rest, f, size);
  return 0;
}

// The content can be an object { load, size } for a lazy file: [load] is
// called to get the actual content when the file is first used, and
// [size], if given, is the size reported until then.
//Provides: jsoo_create_file
//Requires: caml_create_file, caml_string_of_jsbytes, caml_string_of_jsstring
//Requires: caml_string_of_base64, caml_create_lazy_file
function jsoo_create_file(name, content, base64) {
  var name = caml_string_of_jsstring(name);
  function convert(content) {
    return base64
      ? caml_string_of_base64(content)
      : caml_string_of_jsbytes(content);
  }
  if (typeof content?.load === "function")
    return caml_create_lazy_file(
      name,
      content.size === undefined ? -1 : content.size,
      function () {
        return convert(content.load());
      },
    );
  return caml_create_file(name, convert(content));
}

//Provides: caml_read_file_content
//Requires: resolve_fs_device, caml_raise_no_such_file, caml_string_of_uint8_array
//Requires: caml_string_of_jsstring, caml_jsstring_of_string
function caml_read_file_content(name) {
  var name = typeof name === "string" ? caml_string_of_jsstring(name) : name;
  var root = resolve_fs_device(name);
  if (root.device.exists(root.rest)) {
    var file = root.device.open(root.rest, { rdonly: 1 });
    var len = file.length();
    var buf = new Uint8Array(len);
    file.read(buf, 0, len, false);
    file.close();
    return caml_string_of_uint8_array(buf);
  }
  caml_raise_no_such_file(caml_jsstring_of_string(name));
}
