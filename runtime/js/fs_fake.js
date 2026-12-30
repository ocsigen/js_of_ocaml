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

//Provides: MlFakeDevice
//Requires: MlFakeFile, MlLazyFile, MlFakeFd, caml_create_bytes
//Requires: caml_raise_sys_error, caml_raise_no_such_file
//Requires: caml_string_of_jsbytes, caml_string_of_jsstring
//Requires: caml_bytes_of_array, caml_bytes_of_string, caml_bytes_of_jsbytes
//Requires: caml_is_ml_bytes, caml_is_ml_string
//Requires: caml_raise_system_error
class MlFakeDevice {
  constructor(root, f) {
    this.content = {};
    this.root = root;
    this.lookupFun = f;
  }

  nm(name) {
    return this.root + name;
  }

  create_dir_if_needed(name) {
    var comp = name.split("/");
    var res = "";
    for (var i = 0; i < comp.length - 1; i++) {
      res += comp[i] + "/";
      if (this.content[res]) continue;
      this.content[res] = Symbol("directory");
    }
  }

  slash(name) {
    return /\/$/.test(name) ? name : name + "/";
  }

  lookup(name) {
    if (!this.content[name] && this.lookupFun) {
      var res = this.lookupFun(
        caml_string_of_jsstring(this.root),
        caml_string_of_jsstring(name),
      );
      if (res !== 0) {
        this.create_dir_if_needed(name);
        this.content[name] = new MlFakeFile(caml_bytes_of_string(res[1]));
      }
    }
  }

  exists(name, do_not_lookup) {
    // The root of the device exists
    if (name === "") return 1;
    // Check if a directory exists
    var name_slash = this.slash(name);
    if (this.content[name_slash]) return 1;
    // Check if a file exists
    if (!do_not_lookup) this.lookup(name);
    return this.content[name] ? 1 : 0;
  }

  filepath_exists(name) {
    return this.exists(name);
  }

  // Like native, fails when the path does not exist
  isFile(name) {
    if (!this.exists(name)) caml_raise_no_such_file(this.nm(name));
    return this.is_dir(name) ? 0 : 1;
  }

  // Like native, fails when the path does not exist ([is_dir] does not)
  isDirectory(name) {
    if (!this.exists(name)) caml_raise_no_such_file(this.nm(name));
    return this.is_dir(name) ? 1 : 0;
  }

  rename_dir(oldname, newname, raise_unix) {
    var old_slash = this.slash(oldname);
    var new_slash = this.slash(newname);
    if (newname !== oldname && new_slash.startsWith(old_slash))
      // renaming a directory into its own subtree would recurse forever
      caml_raise_system_error(
        raise_unix,
        "EINVAL",
        "rename",
        "invalid argument",
        this.nm(newname),
      );
    if (this.exists(newname)) {
      if (!this.is_dir(newname)) {
        caml_raise_system_error(
          raise_unix,
          "ENOTDIR",
          "rename",
          "not a directory",
          this.nm(newname),
        );
      }
      if (this.readdir(newname).length > 0) {
        caml_raise_system_error(
          raise_unix,
          "ENOTEMPTY",
          "rename",
          "directory not empty",
          this.nm(newname),
        );
      }
    }
    this.create_dir_if_needed(new_slash);
    for (const f of this.readdir(oldname)) {
      this.rename(old_slash + f, new_slash + f, raise_unix);
    }
    delete this.content[old_slash];
  }

  rename(oldname, newname, raise_unix) {
    if (!this.exists(oldname))
      caml_raise_no_such_file(this.nm(oldname), raise_unix, "rename");
    if (this.is_dir(oldname)) {
      this.rename_dir(oldname, newname, raise_unix);
    } else {
      if (this.exists(newname) && this.is_dir(newname)) {
        caml_raise_system_error(
          raise_unix,
          "EISDIR",
          "rename",
          "is a directory",
          this.nm(newname),
        );
      }
      if (newname !== oldname) {
        this.content[newname] = this.content[oldname];
        delete this.content[oldname];
      }
    }
  }

  mkdir(name, _mode, raise_unix) {
    if (this.exists(name))
      caml_raise_system_error(
        raise_unix,
        "EEXIST",
        "mkdir",
        "file already exists",
        this.nm(name),
      );
    var parent = /^(.*)\/[^/]+/.exec(name);
    parent = parent?.[1] || "";
    if (!this.exists(parent))
      caml_raise_system_error(
        raise_unix,
        "ENOENT",
        "mkdir",
        "no such file or directory",
        this.nm(name),
      );
    if (!this.is_dir(parent))
      caml_raise_system_error(
        raise_unix,
        "ENOTDIR",
        "mkdir",
        "not a directory",
        this.nm(name),
      );
    this.create_dir_if_needed(this.slash(name));
  }

  rmdir(name, raise_unix) {
    var name_slash = name === "" ? "" : this.slash(name);
    if (!this.exists(name))
      caml_raise_system_error(
        raise_unix,
        "ENOENT",
        "rmdir",
        "no such file or directory",
        this.nm(name),
      );
    if (!this.is_dir(name))
      caml_raise_system_error(
        raise_unix,
        "ENOTDIR",
        "rmdir",
        "not a directory",
        this.nm(name),
      );
    for (var n in this.content) {
      if (n.startsWith(name_slash) && n !== name_slash)
        caml_raise_system_error(
          raise_unix,
          "ENOTEMPTY",
          "rmdir",
          "directory not empty",
          this.nm(name),
        );
    }
    delete this.content[name_slash];
  }

  readdir(name, raise_unix) {
    var name_slash = name === "" ? "" : this.slash(name);
    if (!this.exists(name)) {
      caml_raise_no_such_file(this.nm(name), raise_unix, "readdir");
    }
    if (!this.is_dir(name)) {
      caml_raise_system_error(
        raise_unix,
        "ENOTDIR",
        "readdir",
        "not a directory",
        this.nm(name),
      );
    }
    var seen = {};
    var a = [];
    for (var n in this.content) {
      if (n.startsWith(name_slash) && n !== name_slash) {
        var last = n.indexOf("/", name_slash.length);
        if (last < 0) last = undefined;
        var m = n.slice(name_slash.length, last);
        if (m && !seen[m]) {
          seen[m] = true;
          a.push(m);
        }
      }
    }
    return a;
  }

  opendir(name, raise_unix) {
    var a = this.readdir(name, raise_unix);
    var c = false;
    var i = 0;
    return {
      readSync: function () {
        if (c)
          caml_raise_system_error(
            raise_unix,
            "EBADF",
            "readdir",
            "bad file descriptor",
          );
        if (i === a.length) return null;
        var entry = a[i];
        i++;
        return { name: entry };
      },
      closeSync: function () {
        if (c)
          caml_raise_system_error(
            raise_unix,
            "EBADF",
            "readdir",
            "bad file descriptor",
          );
        c = true;
        a = [];
      },
    };
  }

  is_dir(name) {
    if (name === "") return true;
    var name_slash = this.slash(name);
    return this.content[name_slash] ? 1 : 0;
  }

  unlink(name, raise_unix) {
    if (!this.exists(name, true)) {
      // [true] means no "lookup" if not found.
      caml_raise_system_error(
        raise_unix,
        "ENOENT",
        "unlink",
        "no such file or directory",
        name,
      );
    }
    if (this.is_dir(name))
      caml_raise_system_error(
        raise_unix,
        "EISDIR",
        "unlink",
        "is a directory",
        this.nm(name),
      );
    delete this.content[name];
    return 0;
  }

  access(name, _flags, raise_unix) {
    this.lookup(name);
    if (!this.exists(name))
      caml_raise_no_such_file(this.nm(name), raise_unix, "access");
    return 0;
  }

  open(name, f, _perms, raise_unix) {
    var file;
    this.lookup(name);
    if (this.content[name]) {
      if (this.is_dir(name))
        caml_raise_system_error(
          raise_unix,
          "EISDIR",
          "open",
          "illegal operation on a directory",
          this.nm(name),
        );
      if (f.create && f.excl)
        caml_raise_system_error(
          raise_unix,
          "EEXIST",
          "open",
          "file already exists",
          this.nm(name),
        );
      file = this.content[name];
      if (f.truncate) file.truncate(0);
    } else if (f.create) {
      this.create_dir_if_needed(name);
      this.content[name] = new MlFakeFile(caml_create_bytes(0));
      file = this.content[name];
    } else {
      caml_raise_no_such_file(this.nm(name), raise_unix, "open");
    }
    return new MlFakeFd(this.nm(name), file, f);
  }

  truncate(name, len, raise_unix) {
    var file;
    this.lookup(name);
    if (this.content[name]) {
      if (this.is_dir(name))
        caml_raise_system_error(
          raise_unix,
          "EISDIR",
          "open",
          "illegal operation on a directory",
          this.nm(name),
        );
      file = this.content[name];
      file.truncate(len);
    } else {
      caml_raise_no_such_file(this.nm(name), raise_unix, "truncate");
    }
  }

  register_lazy(name, f, size) {
    if (this.content[name])
      caml_raise_sys_error(this.nm(name) + " : file already exists");
    this.create_dir_if_needed(name);
    this.content[name] = new MlLazyFile(f, size);
  }

  register(name, content) {
    var file;
    if (this.content[name])
      caml_raise_sys_error(this.nm(name) + " : file already exists");
    if (caml_is_ml_bytes(content)) file = new MlFakeFile(content);
    else if (caml_is_ml_string(content))
      file = new MlFakeFile(caml_bytes_of_string(content));
    else if (Array.isArray(content))
      file = new MlFakeFile(caml_bytes_of_array(content));
    else if (typeof content === "string")
      file = new MlFakeFile(caml_bytes_of_jsbytes(content));
    else if (content.toString) {
      var bytes = caml_bytes_of_string(
        caml_string_of_jsstring(content.toString()),
      );
      file = new MlFakeFile(bytes);
    }
    if (file) {
      this.create_dir_if_needed(name);
      this.content[name] = file;
    } else
      caml_raise_sys_error(
        this.nm(name) + " : registering file with invalid content type",
      );
  }
}

//Provides: MlFakeFile
//Requires: MlFile
//Requires: caml_create_bytes, caml_ml_bytes_length, caml_blit_bytes
//Requires: caml_uint8_array_of_bytes, caml_bytes_of_uint8_array
class MlFakeFile extends MlFile {
  constructor(content) {
    super();
    this.data = content;
  }

  truncate(len) {
    var old = this.data;
    var old_len = caml_ml_bytes_length(old);
    this.data = caml_create_bytes(len | 0);
    caml_blit_bytes(old, 0, this.data, 0, Math.min(len, old_len));
  }

  length() {
    return caml_ml_bytes_length(this.data);
  }

  write(offset, buf, pos, len) {
    var clen = this.length();
    if (offset + len >= clen) {
      var new_str = caml_create_bytes(offset + len);
      var old_data = this.data;
      this.data = new_str;
      caml_blit_bytes(old_data, 0, this.data, 0, clen);
    }
    caml_blit_bytes(
      caml_bytes_of_uint8_array(buf),
      pos,
      this.data,
      offset,
      len,
    );
    return len;
  }

  read(offset, buf, pos, len) {
    var clen = this.length();
    if (offset + len >= clen) {
      len = clen - offset;
    }
    if (len > 0) {
      var data = caml_create_bytes(len | 0);
      caml_blit_bytes(this.data, offset, data, 0, len);
      buf.set(caml_uint8_array_of_bytes(data), pos);
      return len;
    }
    return 0;
  }
}

// A lazy file: the file exists and is listed in its directory, but [load]
// is only called to get its content (an OCaml string) when it is first
// needed. Until then, its length is [size], if not negative. If [load]
// fails, it is called again on the next use.
//Provides: MlLazyFile
//Requires: MlFakeFile, caml_create_bytes, caml_bytes_of_string
class MlLazyFile extends MlFakeFile {
  constructor(load, size) {
    super(caml_create_bytes(0));
    this.load = load;
    this.size = size;
  }

  force() {
    if (this.load) {
      this.data = caml_bytes_of_string(this.load());
      this.load = null;
    }
  }

  truncate(len) {
    // No need to load the content to discard it
    if (len === 0) this.load = null;
    this.force();
    super.truncate(len);
  }

  length() {
    if (this.load && this.size >= 0) return this.size;
    this.force();
    return super.length();
  }

  write(offset, buf, pos, len) {
    this.force();
    return super.write(offset, buf, pos, len);
  }

  read(offset, buf, pos, len) {
    this.force();
    return super.read(offset, buf, pos, len);
  }
}

//Provides: MlFakeFd_out
//Requires: MlFakeFile, caml_create_bytes, caml_blit_bytes, caml_bytes_of_uint8_array
//Requires: caml_raise_system_error
class MlFakeFd_out extends MlFakeFile {
  constructor(fd, flags) {
    super(caml_create_bytes(0));
    // Pick a stdout / stderr sink. console.log / console.error always
    // append a newline, so wrap them to drop at most one trailing \n
    // (otherwise OCaml's own newline doubles up).
    var via_console = (sink) => (s) =>
      sink(
        s.length > 0 && s.charCodeAt(s.length - 1) === 10 ? s.slice(0, -1) : s,
      );
    if (fd === 1 && typeof console.log === "function")
      this.log = via_console(console.log);
    else if (fd === 2 && typeof console.error === "function")
      this.log = via_console(console.error);
    else if (typeof console.log === "function")
      this.log = via_console(console.log);
    else this.log = (_s) => 0;
    this.flags = flags;
  }

  length() {
    return 0;
  }

  truncate(_len, raise_unix) {
    caml_raise_system_error(
      raise_unix,
      "EINVAL",
      "ftruncate",
      "invalid argument",
    );
  }

  write(buf, pos, len, raise_unix) {
    if (this.log) {
      var src = caml_create_bytes(len);
      caml_blit_bytes(caml_bytes_of_uint8_array(buf), pos, src, 0, len);
      this.log(src.toUtf16());
      return len;
    }
    caml_raise_system_error(
      raise_unix,
      "EBADF",
      "write",
      "bad file descriptor",
    );
  }

  read(_buf, _pos, _len, raise_unix) {
    caml_raise_system_error(raise_unix, "EBADF", "read", "bad file descriptor");
  }

  seek(_len, _whence, raise_unix) {
    caml_raise_system_error(raise_unix, "ESPIPE", "lseek", "illegal seek");
  }
  pos() {
    return -1;
  }

  close() {
    this.log = undefined;
  }

  check_stream_semantics(_cmd) {}
}

//Provides: MlFakeFd
//Requires: MlFakeFile
//Requires: caml_raise_system_error
class MlFakeFd {
  constructor(name, file, flags) {
    this.file = file;
    this.name = name;
    this.flags = flags;
    // Like native [O_APPEND], the offset starts at the beginning of the file;
    // it is each [write] that repositions to the end (see [write] below).
    this.offset = 0;
    this.seeked = false;
  }

  err_closed(cmd, raise_unix) {
    caml_raise_system_error(raise_unix, "EBADF", cmd, "bad file descriptor");
  }

  length(raise_unix) {
    if (this.file) return this.file.length();
    this.err_closed("length", raise_unix);
  }

  truncate(len, raise_unix) {
    if (this.file) {
      if (!(this.flags.wronly || this.flags.rdwr))
        caml_raise_system_error(
          raise_unix,
          "EINVAL",
          "truncate",
          "invalid argument",
        );
      return this.file.truncate(len);
    }
    this.err_closed("truncate", raise_unix);
  }

  write(buf, pos, len, raise_unix) {
    if (this.file && (this.flags.wronly || this.flags.rdwr)) {
      // [O_APPEND]: every write goes to the end of the file, regardless of the
      // current offset (which may have been moved by [seek]).
      if (this.flags.append) this.offset = this.file.length();
      var offset = this.offset;
      len = this.file.write(offset, buf, pos, len);
      this.offset += len;
      return len;
    }
    this.err_closed("write", raise_unix);
  }

  read(buf, pos, len, raise_unix) {
    if (this.file && !this.flags.wronly) {
      var offset = this.offset;
      len = this.file.read(offset, buf, pos, len);
      this.offset += len;
      return len;
    }
    this.err_closed("read", raise_unix);
  }

  seek(offset, whence, raise_unix) {
    switch (whence) {
      case 0:
        break;
      case 1:
        offset += this.offset;
        break;
      case 2:
        offset += this.length();
        break;
    }
    if (offset < 0)
      caml_raise_system_error(
        raise_unix,
        "EINVAL",
        "lseek",
        "invalid argument",
      );
    this.offset = offset;
    this.seeked = true;
    return offset;
  }

  pos() {
    return this.offset;
  }

  close(raise_unix) {
    if (!this.file) this.err_closed("close", raise_unix);
    this.file = undefined;
  }

  check_stream_semantics(cmd) {
    if (!this.file) return this.err_closed(cmd, /* raise Unix_error */ 1);
  }
}
