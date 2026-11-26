// Js_of_ocaml runtime support
// http://www.ocsigen.org/js_of_ocaml/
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

// Self-contained primitives for the wasm_of_ocaml runtime. These used to live
// in the `bindings` object of runtime/wasm/runtime.js, which is always emitted
// in full. Moving the ones that depend on no closure-local state here lets the
// JS linker drop them from the output when the program does not use them. They
// are imported from the "js" module namespace in the .wat files, like the
// graphics helpers.

// Registry of open output channels, so the runtime can flush them all at
// exit. Holds weak references keyed by the channel, plus a finalization
// registry that drops entries when a channel is garbage-collected.
//Provides: wasm_out_channels
//If: wasm
var wasm_out_channels = {
  map: new WeakMap(),
  set: new Set(),
  finalization: new FinalizationRegistry((ref) =>
    wasm_out_channels.set.delete(ref),
  ),
};

//Provides: wasm_register_channel
//Requires: wasm_out_channels
//If: wasm
function wasm_register_channel(ch) {
  const ref = new WeakRef(ch);
  wasm_out_channels.map.set(ch, ref);
  wasm_out_channels.set.add(ref);
  wasm_out_channels.finalization.register(ch, ref, ch);
}

//Provides: wasm_unregister_channel
//Requires: wasm_out_channels
//If: wasm
function wasm_unregister_channel(ch) {
  const ref = wasm_out_channels.map.get(ch);
  if (ref) {
    wasm_out_channels.map.delete(ch);
    wasm_out_channels.set.delete(ref);
    wasm_out_channels.finalization.unregister(ch);
  }
}

//Provides: wasm_channel_list
//Requires: wasm_out_channels
//If: wasm
function wasm_channel_list() {
  return [...wasm_out_channels.set]
    .map((ref) => ref.deref())
    .filter((ch) => ch);
}

// The time functions below return the record fields as a plain JS array; the
// WAT side reads the array and allocates the OCaml record. This keeps the
// fragment free of any dependency on the Wasm exports (caml_alloc_tm /
// caml_alloc_times), which live inside the runtime.js closure.

//Provides: wasm_times
//If: wasm
function wasm_times() {
  // [tms_utime, tms_stime]; the WAT allocation pads the other two fields.
  if (globalThis.process?.cpuUsage) {
    var t = globalThis.process.cpuUsage();
    return [t.user / 1e6, t.system / 1e6];
  }
  return [performance.now() / 1000, 0];
}

//Provides: wasm_times
//If: wasm
//If: browser
function wasm_times() {
  return [performance.now() / 1000, 0];
}

//Provides: wasm_gmtime
//If: wasm
function wasm_gmtime(t) {
  var d = new Date(t * 1000);
  var d_num = d.getTime();
  var januaryfirst = new Date(Date.UTC(d.getUTCFullYear(), 0, 1)).getTime();
  var doy = Math.floor((d_num - januaryfirst) / 86400000);
  return [
    d.getUTCSeconds(),
    d.getUTCMinutes(),
    d.getUTCHours(),
    d.getUTCDate(),
    d.getUTCMonth(),
    d.getUTCFullYear() - 1900,
    d.getUTCDay(),
    doy,
    0,
  ];
}

//Provides: wasm_localtime
//If: wasm
function wasm_localtime(t) {
  var d = new Date(t * 1000);
  // tm_yday is the distance in days to January 1; compute it in UTC so
  // that the one-hour DST shift of wall-clock arithmetic does not apply
  var doy = Math.floor(
    (Date.UTC(d.getFullYear(), d.getMonth(), d.getDate()) -
      Date.UTC(d.getFullYear(), 0, 1)) /
      86400000,
  );
  var jan = new Date(d.getFullYear(), 0, 1);
  var jul = new Date(d.getFullYear(), 6, 1);
  var stdTimezoneOffset = Math.max(
    jan.getTimezoneOffset(),
    jul.getTimezoneOffset(),
  );
  var isdst = d.getTimezoneOffset() < stdTimezoneOffset;
  // Europe/Dublin uses "negative DST": the IANA database marks winter
  // (GMT) as the daylight deviation from its summer standard (IST), so
  // the native runtime reports tm_isdst inverted from the offset
  // heuristic. The offsets alone cannot distinguish it from
  // Europe/London, so match it by name (guarded to the GMT/+1 signature
  // to avoid the Intl lookup for every other zone).
  if (
    stdTimezoneOffset === 0 &&
    jan.getTimezoneOffset() !== jul.getTimezoneOffset() &&
    globalThis.Intl?.DateTimeFormat?.().resolvedOptions().timeZone ===
      "Europe/Dublin"
  )
    isdst = !isdst;
  return [
    d.getSeconds(),
    d.getMinutes(),
    d.getHours(),
    d.getDate(),
    d.getMonth(),
    d.getFullYear() - 1900,
    d.getDay(),
    doy,
    isdst ? 1 : 0,
  ];
}

//Provides: wasm_exact_scaled
//If: wasm
// Exact decimal expansion through BigInt, for precisions beyond
// toFixed/toExponential's limit of 100 and for %f of values >= 1e21
function wasm_exact_scaled(x, k) {
  // round_half_even(x * 10^k) as a BigInt, x finite and >= 0
  const dv = new DataView(new ArrayBuffer(8));
  dv.setFloat64(0, x);
  const hi = dv.getUint32(0);
  const lo = dv.getUint32(4);
  const eb = (hi >>> 20) & 0x7ff;
  // x is m * 2^e
  let m = (BigInt(hi & 0xfffff) << 32n) | BigInt(lo);
  let e = -1074;
  if (eb !== 0) {
    m |= 1n << 52n;
    e = eb - 1075;
  }
  let num = m;
  let den = 1n;
  if (k >= 0) num *= 10n ** BigInt(k);
  else den = 10n ** BigInt(-k);
  if (e >= 0) num <<= BigInt(e);
  else den <<= BigInt(-e);
  let q = num / den;
  const r2 = (num % den) * 2n;
  if (r2 > den || (r2 === den && q & 1n)) q += 1n;
  return q;
}

//Provides: wasm_exact_fixed
//Requires: wasm_exact_scaled
//If: wasm
function wasm_exact_fixed(x, prec) {
  // toFixed, exactly
  let q = wasm_exact_scaled(x, prec).toString();
  if (prec === 0) return q;
  if (q.length <= prec) q = "0".repeat(prec + 1 - q.length) + q;
  return `${q.slice(0, q.length - prec)}.${q.slice(q.length - prec)}`;
}

//Provides: wasm_exact_exponential
//Requires: wasm_exact_scaled
//If: wasm
function wasm_exact_exponential(x, prec) {
  // toExponential, exactly
  if (x === 0) return `${prec > 0 ? `0.${"0".repeat(prec)}` : "0"}e+0`;
  let e10 = Math.floor(Math.log10(x));
  for (;;) {
    // we want round(x * 10^(prec - e10)) to have exactly prec + 1
    // digits; the estimate of e10 is off by at most one (and
    // rounding can add a digit), so adjust and retry
    const s = wasm_exact_scaled(x, prec - e10).toString();
    if (s.length === prec + 1) {
      const m = prec > 0 ? `${s.charAt(0)}.${s.slice(1)}` : s;
      return `${m}e${e10 < 0 ? "-" : "+"}${Math.abs(e10)}`;
    }
    e10 += s.length - (prec + 1);
  }
}

//Provides: wasm_format_float
//Requires: wasm_exact_fixed, wasm_exact_exponential
//If: wasm
// Digits of x (finite, >= 0) as x.toFixed(prec) or x.toExponential(prec)
// would give them. These functions round ties away from zero; the
// caller rounds them to even (the exact BigInt versions, used beyond
// their limits, already round ties to even).
function wasm_format_float(x, prec, fixed) {
  if (fixed)
    return prec > 100 || x >= 1e21
      ? wasm_exact_fixed(x, prec)
      : x.toFixed(prec);
  return prec > 100 ? wasm_exact_exponential(x, prec) : x.toExponential(prec);
}

//Provides: wasm_float32_exact_compare
//If: wasm
// The sign of |v| - a, where v is the exact value of the float literal s
// (a finite literal accepted by caml_parse_float) and a is a positive
// double
function wasm_float32_exact_compare(s, a) {
  s = s.replace(/_/g, "").trim();
  const c = s.charAt(0);
  if (c === "-" || c === "+") s = s.slice(1);
  // v = num * base^exp
  let num, base, exp;
  let m = /^0[xX]([0-9a-fA-F]*)\.?([0-9a-fA-F]*)(?:[pP]([-+]?[0-9]+))?$/.exec(
    s,
  );
  if (m) {
    num = BigInt(`0x0${m[1]}${m[2]}`);
    base = 2n;
    exp = (+m[3] || 0) - 4 * m[2].length;
  } else {
    m = /^([0-9]*)\.?([0-9]*)(?:[eE]([-+]?[0-9]+))?$/.exec(s);
    num = BigInt(`0${m[1]}${m[2]}`);
    base = 10n;
    exp = (+m[3] || 0) - m[2].length;
  }
  // a = mant * 2^e
  const dv = new DataView(new ArrayBuffer(8));
  dv.setFloat64(0, a);
  const hi = dv.getUint32(0);
  const eb = (hi >>> 20) & 0x7ff;
  let mant = (BigInt(hi & 0xfffff) << 32n) | BigInt(dv.getUint32(4));
  let e = -1074;
  if (eb !== 0) {
    mant |= 1n << 52n;
    e = eb - 1075;
  }
  let l = num;
  let r = mant;
  if (exp >= 0) l *= base ** BigInt(exp);
  else r *= base ** BigInt(-exp);
  if (e >= 0) r <<= BigInt(e);
  else l <<= BigInt(-e);
  return l > r ? 1 : l < r ? -1 : 0;
}

// ---- Filesystem ----
// Pseudo filesystem, as in the JavaScript runtime: mount points, each bound
// to a device, either the real file system (node:fs, [dev] is null) or an
// in-memory one. The root is the real file system under node, and in memory
// otherwise. /static/ is always in memory. Sys_js.mount adds in-memory
// devices which load missing files through a callback.

//Provides: wasm_fs
//If: wasm
var wasm_fs = globalThis.process?.versions?.node && require("node:fs");

//Provides: wasm_fs
//If: wasm
//If: browser
var wasm_fs = null;

//Provides: wasm_on_windows
//If: wasm
// A number rather than a boolean: it is also imported as an i32 global.
var wasm_on_windows =
  globalThis.process?.versions?.node && globalThis.process.platform === "win32"
    ? 1
    : 0;

//Provides: wasm_on_windows
//If: wasm
//If: browser
var wasm_on_windows = 0;

//Provides: wasm_fs_error
//If: wasm
// Errors have the shape of the ones of node:fs, so that they are converted
// to Sys_error / Unix.Unix_error in the same way. Some messages of
// Sys_error are the ones of the JavaScript runtime.
function wasm_fs_error(code, syscall, path) {
  const [errno, msg] = {
    EPERM: [1, "operation not permitted"],
    ENOENT: [2, "no such file or directory"],
    EBADF: [9, "bad file descriptor"],
    EBUSY: [16, "resource busy or locked"],
    EEXIST: [17, "file already exists"],
    EXDEV: [18, "cross-device link not permitted"],
    ENOTDIR: [20, "not a directory"],
    EISDIR: [21, "illegal operation on a directory"],
    EINVAL: [22, "invalid argument"],
    ENOTEMPTY: [39, "directory not empty"],
  }[code];
  const e = new Error(`${code}: ${msg}, ${syscall} '${path}'`);
  e.toString = () =>
    code === "ENOENT"
      ? `${path}: No such file or directory`
      : code === "EXDEV"
        ? "Invalid cross-device link"
        : e.message;
  return Object.assign(e, { errno: -errno, code, syscall, path });
}

//Provides: wasm_fs_state
//Requires: wasm_fs
//If: wasm
// The state of the pseudo filesystem, besides the mount points
var wasm_fs_state = {
  // The current directory, when it is in an in-memory device
  cwd: wasm_fs ? null : "/static",
  // The descriptors of the in-memory files: fd -> { node, pos, flags }
  fds: new Map(),
  next_fd: 1000000,
  next_ino: 1,
};

//Provides: wasm_mem_node
//Requires: wasm_fs_state
//If: wasm
function wasm_mem_node(mode) {
  const t = Date.now();
  return {
    ino: wasm_fs_state.next_ino++,
    mode,
    atimeMs: t,
    mtimeMs: t,
    ctimeMs: t,
  };
}

//Provides: wasm_mem_dir
//Requires: wasm_mem_node
//If: wasm
function wasm_mem_dir() {
  return Object.assign(wasm_mem_node(0o777), { entries: new Map() });
}

//Provides: wasm_mem_file
//Requires: wasm_mem_node
//If: wasm
function wasm_mem_file(data, mode) {
  return Object.assign(wasm_mem_node(mode), { data, size: data.length });
}

//Provides: wasm_mem_lazy
//If: wasm
// A lazy file: the file exists and is listed in its directory, but its
// content is only loaded when it is needed: when the file is read or
// written, or to get its size if [size] was not given. If [load] fails,
// it is called again on the next use.
function wasm_mem_lazy(n, load, size) {
  const define = (k, value) =>
    Object.defineProperty(n, k, {
      value,
      writable: true,
      enumerable: true,
      configurable: true,
    });
  const force = () => {
    const data = load();
    define("data", data);
    define("size", data.length);
  };
  for (const k of size == null ? ["data", "size"] : ["data"])
    Object.defineProperty(n, k, {
      get: () => {
        force();
        return n[k];
      },
      set: (v) => {
        force();
        n[k] = v;
      },
      enumerable: true,
      configurable: true,
    });
  if (size != null) n.size = size;
}

//Provides: wasm_mem_resize
//If: wasm
function wasm_mem_resize(n, size) {
  if (size > n.data.length) {
    const data = new Uint8Array(Math.max(size, 2 * n.data.length));
    data.set(n.data.subarray(0, n.size));
    n.data = data;
  } else if (size < n.size) n.data.fill(0, size, n.size);
  n.size = size;
  n.mtimeMs = n.ctimeMs = Date.now();
}

//Provides: wasm_mem_stat
//If: wasm
function wasm_mem_stat(n) {
  const d = !!n.entries;
  return {
    isFile: () => !d,
    isDirectory: () => d,
    dev: 0,
    ino: n.ino,
    mode: n.mode,
    nlink: 1,
    uid: 1,
    gid: 1,
    rdev: 0,
    size: d ? 0 : n.size,
    atimeMs: n.atimeMs,
    mtimeMs: n.mtimeMs,
    ctimeMs: n.ctimeMs,
  };
}

//Provides: wasm_MemDevice
//Requires: wasm_fs_error, wasm_mem_dir, wasm_mem_file, wasm_mem_resize
//Requires: wasm_fs_state
//If: wasm
// [parts] is the path relative to the root of the device, split into
// components; [p] is the path given by the program, for error messages.
class wasm_MemDevice {
  constructor(autoload) {
    this.root = wasm_mem_dir();
    this.autoload = autoload;
  }
  find(parts, sc, p, len = parts.length) {
    let n = this.root;
    for (let i = 0; n && i < len; i++) {
      if (!n.entries) throw wasm_fs_error("ENOTDIR", sc, p);
      n = n.entries.get(parts[i]);
    }
    return n;
  }
  // Create a file and the missing parent directories
  register(parts, data, sc, p) {
    let d = this.root;
    const name = parts.at(-1);
    for (let i = 0; i < parts.length - 1; i++) {
      let n = d.entries.get(parts[i]);
      if (!n) d.entries.set(parts[i], (n = wasm_mem_dir()));
      if (!n.entries) throw wasm_fs_error("ENOTDIR", sc, p);
      d = n;
    }
    if (name === undefined || d.entries.has(name)) {
      const e = wasm_fs_error("EEXIST", sc, p);
      e.toString = () => `${p} : file already exists`;
      throw e;
    }
    const n = wasm_mem_file(data, 0o666);
    d.entries.set(name, n);
    return n;
  }
  lookup(parts, sc, p) {
    const n = this.find(parts, sc, p);
    if (n || !this.autoload || !parts.length) return n;
    const data = this.autoload(parts.join("/"));
    // The callback may have created the file itself
    const created = this.find(parts, sc, p);
    if (!data || created?.entries) return created;
    if (!created) return this.register(parts, data, sc, p);
    created.data = data;
    created.size = data.length;
    return created;
  }
  get(parts, sc, p) {
    const n = this.lookup(parts, sc, p);
    if (!n) throw wasm_fs_error("ENOENT", sc, p);
    return n;
  }
  get_dir(parts, sc, p) {
    const n = this.get(parts, sc, p);
    if (!n.entries) throw wasm_fs_error("ENOTDIR", sc, p);
    return n;
  }
  get_file(parts, sc, p) {
    const n = this.get(parts, sc, p);
    if (n.entries) throw wasm_fs_error("EISDIR", sc, p);
    return n;
  }
  parent(parts, sc, p) {
    // The root of a device can be neither created, removed nor renamed
    if (!parts.length) throw wasm_fs_error("EBUSY", sc, p);
    const d = this.find(parts, sc, p, parts.length - 1);
    if (!d) throw wasm_fs_error("ENOENT", sc, p);
    if (!d.entries) throw wasm_fs_error("ENOTDIR", sc, p);
    return d;
  }
  exists(parts) {
    try {
      return this.lookup(parts) ? 1 : 0;
    } catch (e) {
      if (e.code === "ENOTDIR") return 0;
      throw e;
    }
  }
  open(parts, flags, perm, p) {
    let n = this.lookup(parts, "open", p);
    if (n) {
      if (n.entries) throw wasm_fs_error("EISDIR", "open", p);
      if ((flags & 80) === 80) throw wasm_fs_error("EEXIST", "open", p);
      if (flags & 32) wasm_mem_resize(n, 0);
    } else {
      if (!(flags & 16)) throw wasm_fs_error("ENOENT", "open", p);
      const d = this.parent(parts, "open", p);
      n = wasm_mem_file(new Uint8Array(0), perm & 0o7777);
      d.entries.set(parts.at(-1), n);
    }
    const fd = wasm_fs_state.next_fd++;
    wasm_fs_state.fds.set(fd, { node: n, pos: 0, flags });
    return fd;
  }
  mkdir(parts, mode, p) {
    if (this.lookup(parts, "mkdir", p))
      throw wasm_fs_error("EEXIST", "mkdir", p);
    const n = wasm_mem_dir();
    n.mode = mode & 0o7777;
    this.parent(parts, "mkdir", p).entries.set(parts.at(-1), n);
  }
  rmdir(parts, p) {
    const n = this.get_dir(parts, "rmdir", p);
    if (n.entries.size) throw wasm_fs_error("ENOTEMPTY", "rmdir", p);
    this.parent(parts, "rmdir", p).entries.delete(parts.at(-1));
  }
  unlink(parts, p) {
    this.get_file(parts, "unlink", p);
    this.parent(parts, "unlink", p).entries.delete(parts.at(-1));
  }
  link(parts, new_parts, p) {
    const n = this.get(parts, "link", p);
    if (n.entries) throw wasm_fs_error("EPERM", "link", p);
    const d = this.parent(new_parts, "link", p);
    if (d.entries.has(new_parts.at(-1)))
      throw wasm_fs_error("EEXIST", "link", p);
    d.entries.set(new_parts.at(-1), n);
  }
  rename(parts, new_parts, o, p) {
    const n = this.get(parts, "rename", o);
    const d = this.parent(parts, "rename", o);
    if (
      n.entries &&
      new_parts.length > parts.length &&
      parts.every((c, i) => c === new_parts[i])
    )
      throw wasm_fs_error("EINVAL", "rename", p);
    const new_d = this.parent(new_parts, "rename", p);
    const old = new_d.entries.get(new_parts.at(-1));
    if (old === n) return;
    if (old) {
      if (n.entries) {
        if (!old.entries) throw wasm_fs_error("ENOTDIR", "rename", p);
        if (old.entries.size) throw wasm_fs_error("ENOTEMPTY", "rename", p);
      } else if (old.entries) throw wasm_fs_error("EISDIR", "rename", p);
    }
    d.entries.delete(parts.at(-1));
    new_d.entries.set(new_parts.at(-1), n);
  }
  opendir(parts, p) {
    const names = [...this.get_dir(parts, "opendir", p).entries.keys()];
    let i = 0;
    const check = (sc) => {
      if (i < 0) throw wasm_fs_error("EBADF", sc, p);
    };
    return {
      readSync: () => {
        check("readdir");
        return i < names.length ? { name: names[i++] } : null;
      },
      closeSync: () => {
        check("closedir");
        i = -1;
      },
    };
  }
}

//Provides: wasm_mem_fd
//Requires: wasm_fs, wasm_fs_error, wasm_fs_state
//If: wasm
// The in-memory file a descriptor refers to, if any
function wasm_mem_fd(fd, sc) {
  const f = wasm_fs_state.fds.get(fd);
  // Without node, all the files are in memory
  if (!f && !wasm_fs) throw wasm_fs_error("EBADF", sc, fd);
  return f;
}

//Provides: wasm_mem_read
//Requires: wasm_fs_error
//If: wasm
function wasm_mem_read(f, b, o, l, p) {
  if (f.flags & 2) throw wasm_fs_error("EBADF", "read", "");
  const pos = p == null ? f.pos : Number(p);
  // Get the content first: the declared size of a lazy file is replaced
  // by the actual one when the content is loaded
  const data = f.node.data;
  const n = Math.max(0, Math.min(l, f.node.size - pos));
  b.set(data.subarray(pos, pos + n), o);
  f.pos = pos + n;
  return n;
}

//Provides: wasm_mem_write
//Requires: wasm_fs_error, wasm_mem_resize
//If: wasm
function wasm_mem_write(f, b, o, l, p) {
  if (!(f.flags & 6)) throw wasm_fs_error("EBADF", "write", "");
  if (l === 0) return 0; // Does not extend the file
  if (typeof b === "string") {
    b = new TextEncoder().encode(b);
    o = 0;
    l = b.length;
  }
  const n = f.node;
  n.data; // load the content of a lazy file
  const pos = f.flags & 8 ? n.size : p == null ? f.pos : Number(p);
  if (pos + l > n.size) wasm_mem_resize(n, pos + l);
  n.data.set(b.subarray(o, o + l), pos);
  n.mtimeMs = n.ctimeMs = Date.now();
  f.pos = pos + l;
  return l;
}

//Provides: wasm_getcwd
//Requires: wasm_fs_state
//If: wasm
function wasm_getcwd() {
  return wasm_fs_state.cwd ?? globalThis.process.cwd();
}

//Provides: wasm_split_path
//Requires: wasm_on_windows, wasm_getcwd
//If: wasm
// Absolute path, split into components. On Windows, the drive, if any, is
// the first component, in upper case ("C:"). Returns null when the path
// can only be on the real file system (on Windows: UNC paths, device paths
// and C:file), or when it is relative and the current directory is gone.
function wasm_split_path(p) {
  if (wasm_on_windows) {
    p = p.replaceAll("\\", "/");
    if (/^[a-zA-Z]:([^/]|$)/.test(p)) return null;
  }
  if (!(p.startsWith("/") || (wasm_on_windows && p[1] === ":"))) {
    let cwd;
    try {
      cwd = wasm_getcwd();
    } catch {
      return null;
    }
    p = `${wasm_on_windows ? cwd.replaceAll("\\", "/") : cwd}/${p}`;
  }
  const parts = [];
  if (wasm_on_windows) {
    if (p.startsWith("//")) return null;
    if (p[1] === ":") {
      parts.push(p.slice(0, 2).toUpperCase());
      p = p.slice(2);
    }
  }
  const root = parts.length;
  for (const c of p.split("/")) {
    if (c === "..") {
      if (parts.length > root) parts.pop();
    } else if (c !== "" && c !== ".") parts.push(c);
  }
  return parts;
}

//Provides: wasm_join_path
//Requires: wasm_on_windows
//If: wasm
// The inverse of wasm_split_path, possibly with a trailing slash
function wasm_join_path(parts, slash) {
  const drive = wasm_on_windows && /^[A-Z]:$/.test(parts[0]);
  const s = (drive ? "" : "/") + parts.join("/");
  return s.endsWith("/") || !(slash || (drive && parts.length === 1))
    ? s
    : `${s}/`;
}

//Provides: wasm_mem_root
//Requires: wasm_MemDevice, wasm_mem_dir
//If: wasm
// The root device when there is no real file system. It contains the
// directory for temporary files (see wasm_tmpdir).
function wasm_mem_root() {
  const dev = new wasm_MemDevice();
  dev.root.entries.set("tmp", wasm_mem_dir());
  return dev;
}

//Provides: wasm_mounts
//Requires: wasm_fs, wasm_MemDevice, wasm_mem_root
//If: wasm
// The mount points, most recent last. On Windows, a path either starts
// with a drive ([C:/lib]) or has none: [/static/...] is not resolved
// against the current drive, as in the JavaScript runtime.
var wasm_mounts = [
  { path: "/", parts: [], dev: wasm_fs ? null : wasm_mem_root() },
  { path: "/static/", parts: ["static"], dev: new wasm_MemDevice() },
];

//Provides: wasm_mount
//Requires: wasm_mounts, wasm_split_path, wasm_join_path
//If: wasm
function wasm_mount(path, dev) {
  const parts = wasm_split_path(path);
  if (!parts) throw new Error(`${path}: cannot mount`);
  const m = { path: wasm_join_path(parts, 1), parts, dev };
  wasm_mounts.push(m);
  return m;
}

//Provides: wasm_find_mount
//Requires: wasm_mounts
//If: wasm
// The longest mount point which is a prefix of a path, if any; the most
// recent one when a path is mounted several times
function wasm_find_mount(parts) {
  let res;
  for (const m of wasm_mounts) {
    if (
      (!res || m.parts.length >= res.parts.length) &&
      m.parts.length <= parts.length &&
      m.parts.every((c, i) => c === parts[i])
    )
      res = m;
  }
  return res;
}

//Provides: wasm_leaves_device
//Requires: wasm_split_path, wasm_find_mount, wasm_on_windows
//If: wasm
// Whether a path goes out of an in-memory directory with a ".."
// component (/static/../file, or ../file from such a directory).
function wasm_leaves_device(p) {
  const up = wasm_on_windows
    ? /(^|[\\/])\.\.(?=[\\/]|$)/g
    : /(^|\/)\.\.(?=\/|$)/g;
  for (const { index } of p.matchAll(up)) {
    const parts = wasm_split_path(p.slice(0, index));
    if (parts && wasm_find_mount(parts)?.dev) return true;
  }
  return false;
}

//Provides: wasm_resolve
//Requires: wasm_fs, wasm_fs_error, wasm_split_path, wasm_join_path
//Requires: wasm_find_mount, wasm_leaves_device
//If: wasm
// Find the device of a path. Returns { dev, parts, path, abs }; [abs] is
// the absolute path, split into components (null if unknown).
// - In memory: [dev] is the device, [parts] the path relative to its root.
// - Real file system: [dev] is null, [path] is the path to give to node:fs
//   (made absolute when it goes through an in-memory directory).
function wasm_resolve(p, sc) {
  if (p === "" && !wasm_fs) throw wasm_fs_error("ENOENT", sc, p);
  const abs = p === "" ? null : wasm_split_path(p);
  if (!abs) return { dev: null, path: p, abs };
  const res = wasm_find_mount(abs);
  if (res?.dev)
    return { dev: res.dev, parts: abs.slice(res.parts.length), abs };
  if (!wasm_fs) throw wasm_fs_error("ENOENT", sc, p);
  return {
    dev: null,
    path: wasm_leaves_device(p) ? wasm_join_path(abs) : p,
    abs,
  };
}

//Provides: wasm_access_flags
//Requires: wasm_fs
//If: wasm
var wasm_access_flags = wasm_fs
  ? [
      wasm_fs.constants.R_OK,
      wasm_fs.constants.W_OK,
      wasm_fs.constants.X_OK,
      wasm_fs.constants.F_OK,
    ]
  : [];

//Provides: wasm_open_flags
//Requires: wasm_fs
//If: wasm
var wasm_open_flags = wasm_fs
  ? [
      wasm_fs.constants.O_RDONLY,
      wasm_fs.constants.O_WRONLY,
      wasm_fs.constants.O_RDWR,
      wasm_fs.constants.O_APPEND,
      wasm_fs.constants.O_CREAT,
      wasm_fs.constants.O_TRUNC,
      wasm_fs.constants.O_EXCL,
      wasm_fs.constants.O_NONBLOCK,
      wasm_fs.constants.O_NOCTTY,
      wasm_fs.constants.O_DSYNC,
      wasm_fs.constants.O_SYNC,
      wasm_fs.constants.O_NOFOLLOW,
    ]
  : [];

//Provides: wasm_console_name
//Requires: wasm_on_windows
//If: wasm
// Windows console device names (CON, CONIN$, CONOUT$). Node resolves a
// relative path against the current directory and prefixes it with \\?\,
// which turns off the recognition of device names, so they must reach it
// as \\.\CONIN$.
function wasm_console_name(p) {
  if (!wasm_on_windows) return p;
  const m = /^(?:[\\/]{2}[.?][\\/])?(CON|CONIN\$|CONOUT\$)$/i.exec(p);
  return m ? `\\\\.\\${m[1].toUpperCase()}` : p;
}

//Provides: wasm_access
//Requires: wasm_fs, wasm_access_flags, wasm_resolve
//If: wasm
function wasm_access(p, flags) {
  const r = wasm_resolve(p, "access");
  if (r.dev) return void r.dev.get(r.parts, "access", p);
  wasm_fs.accessSync(
    r.path,
    wasm_access_flags.reduce((f, v, i) => (flags & (1 << i) ? f | v : f), 0),
  );
}

//Provides: wasm_open
//Requires: wasm_fs, wasm_open_flags, wasm_console_name, wasm_resolve
//If: wasm
function wasm_open(p, flags, perm) {
  // A console device does not depend on the current directory
  const name = wasm_console_name(p);
  const r = name !== p ? { dev: null, path: name } : wasm_resolve(p, "open");
  if (r.dev) return r.dev.open(r.parts, flags, perm, p);
  if (flags & 2048 && wasm_fs.constants.O_NOFOLLOW === undefined) {
    // O_NOFOLLOW is not available on Windows: fail like native OCaml
    const err = new Error(`EINVAL: invalid argument, open '${p}'`);
    err.code = "EINVAL";
    err.syscall = "open";
    err.path = p;
    throw err;
  }
  return wasm_fs.openSync(
    r.path,
    wasm_open_flags.reduce((f, v, i) => (flags & (1 << i) ? f | v : f), 0),
    perm,
  );
}

//Provides: wasm_close
//Requires: wasm_fs, wasm_fs_error, wasm_fs_state
//If: wasm
function wasm_close(fd) {
  if (wasm_fs_state.fds.delete(fd)) return;
  // Without node, there is nothing to do for the standard channels
  if (wasm_fs) wasm_fs.closeSync(fd);
  else if (fd > 2) throw wasm_fs_error("EBADF", "close", fd);
}

//Provides: wasm_write_decoder
//Requires: wasm_fs
//If: wasm
var wasm_write_decoder = wasm_fs
  ? null
  : new TextDecoder("utf-8", { ignoreBOM: 1 });

//Provides: wasm_write
//Requires: wasm_fs, wasm_write_decoder, wasm_mem_write, wasm_fs_state
//Requires: wasm_fs_error
//If: wasm
function wasm_write(fd, b, o, l, p) {
  const f = wasm_fs_state.fds.get(fd);
  if (f) return wasm_mem_write(f, b, o, l, p);
  if (!wasm_fs && fd !== 1 && fd !== 2)
    throw wasm_fs_error("EBADF", "write", fd);
  return wasm_fs
    ? wasm_fs.writeSync(fd, b, o, l, p === null ? p : Number(p))
    : (console[fd === 2 ? "error" : "log"](
        typeof b === "string"
          ? b
          : wasm_write_decoder.decode(b.slice(o, o + l)),
      ),
      l);
}

//Provides: wasm_read
//Requires: wasm_fs, wasm_mem_fd, wasm_mem_read
//If: wasm
function wasm_read(fd, b, o, l, p) {
  const f = wasm_mem_fd(fd, "read");
  return f ? wasm_mem_read(f, b, o, l, p) : wasm_fs.readSync(fd, b, o, l, p);
}

//Provides: wasm_fsync
//Requires: wasm_fs, wasm_mem_fd
//If: wasm
function wasm_fsync(fd) {
  if (!wasm_mem_fd(fd, "fsync")) wasm_fs.fsyncSync(fd);
}

//Provides: wasm_file_size
//Requires: wasm_fs, wasm_mem_fd
//If: wasm
function wasm_file_size(fd) {
  const f = wasm_mem_fd(fd, "fstat");
  return f ? BigInt(f.node.size) : wasm_fs.fstatSync(fd, { bigint: true }).size;
}

//Provides: wasm_is_process_cwd
//Requires: wasm_fs
//If: wasm
function wasm_is_process_cwd(p) {
  // The native version lets the system interpret symbolic links and ".."
  const realpath = wasm_fs.realpathSync.native;
  try {
    return realpath(p) === realpath(globalThis.process.cwd());
  } catch {
    return false;
  }
}

//Provides: wasm_chdir
//Requires: wasm_resolve, wasm_join_path, wasm_fs_state, wasm_is_process_cwd
//If: wasm
function wasm_chdir(p) {
  const r = wasm_resolve(p, "chdir");
  if (r.dev) {
    r.dev.get_dir(r.parts, "chdir", p);
    wasm_fs_state.cwd = wasm_join_path(r.abs);
  } else {
    // process.chdir is not available in a worker thread: skip it when
    // the process is already in this directory.
    if (wasm_fs_state.cwd === null || !wasm_is_process_cwd(r.path))
      globalThis.process.chdir(r.path);
    wasm_fs_state.cwd = null;
  }
}

//Provides: wasm_mkdir
//Requires: wasm_fs, wasm_resolve
//If: wasm
function wasm_mkdir(p, m) {
  const r = wasm_resolve(p, "mkdir");
  return r.dev ? r.dev.mkdir(r.parts, m, p) : wasm_fs.mkdirSync(r.path, m);
}

//Provides: wasm_rmdir
//Requires: wasm_fs, wasm_resolve
//If: wasm
function wasm_rmdir(p) {
  const r = wasm_resolve(p, "rmdir");
  return r.dev ? r.dev.rmdir(r.parts, p) : wasm_fs.rmdirSync(r.path);
}

//Provides: wasm_link
//Requires: wasm_fs, wasm_fs_error, wasm_resolve
//If: wasm
function wasm_link(d, s) {
  const r = wasm_resolve(d, "link");
  const r2 = wasm_resolve(s, "link");
  if (r.dev !== r2.dev) throw wasm_fs_error("EXDEV", "link", s);
  return r.dev
    ? r.dev.link(r.parts, r2.parts, s)
    : wasm_fs.linkSync(r.path, r2.path);
}

//Provides: wasm_symlink
//Requires: wasm_fs, wasm_fs_error, wasm_resolve
//If: wasm
function wasm_symlink(t, p, kind) {
  const r = wasm_resolve(p, "symlink");
  // No symbolic link in the in-memory devices
  if (r.dev) throw wasm_fs_error("EPERM", "symlink", p);
  wasm_fs.symlinkSync(t, r.path, [null, "file", "dir"][kind]);
}

//Provides: wasm_readlink
//Requires: wasm_fs, wasm_fs_error, wasm_resolve
//If: wasm
function wasm_readlink(p) {
  const r = wasm_resolve(p, "readlink");
  if (!r.dev) return wasm_fs.readlinkSync(r.path);
  r.dev.get(r.parts, "readlink", p);
  throw wasm_fs_error("EINVAL", "readlink", p);
}

//Provides: wasm_unlink
//Requires: wasm_fs, wasm_resolve
//If: wasm
function wasm_unlink(p) {
  const r = wasm_resolve(p, "unlink");
  return r.dev ? r.dev.unlink(r.parts, p) : wasm_fs.unlinkSync(r.path);
}

//Provides: wasm_read_dir
//Requires: wasm_fs, wasm_resolve
//If: wasm
function wasm_read_dir(p) {
  const r = wasm_resolve(p, "scandir");
  return r.dev
    ? [...r.dev.get_dir(r.parts, "scandir", p).entries.keys()]
    : wasm_fs.readdirSync(r.path);
}

//Provides: wasm_opendir
//Requires: wasm_fs, wasm_resolve
//If: wasm
// node's Dir.readSync does not report "." and ".."; native does
function wasm_opendir(p) {
  const r = wasm_resolve(p, "opendir");
  return {
    dir: r.dev ? r.dev.opendir(r.parts, p) : wasm_fs.opendirSync(r.path),
    dots: [".", ".."],
  };
}

//Provides: wasm_readdir
//If: wasm
function wasm_readdir(d) {
  if (d.dots.length > 0) return d.dots.shift();
  var n = d.dir.readSync()?.name;
  return n === undefined ? null : n;
}

//Provides: wasm_closedir
//If: wasm
function wasm_closedir(d) {
  d.dots = []; // a read on the closed handle must fail, not return "." / ".."
  d.dir.closeSync();
}

//Provides: wasm_chmod
//Requires: wasm_fs, wasm_resolve
//If: wasm
function wasm_chmod(p, perms) {
  const r = wasm_resolve(p, "chmod");
  if (r.dev) r.dev.get(r.parts, "chmod", p).mode = perms & 0o7777;
  else wasm_fs.chmodSync(r.path, perms);
}

//Provides: wasm_fchmod
//Requires: wasm_fs, wasm_mem_fd
//If: wasm
function wasm_fchmod(fd, perms) {
  const f = wasm_mem_fd(fd, "fchmod");
  if (f) f.node.mode = perms & 0o7777;
  else wasm_fs.fchmodSync(fd, perms);
}

//Provides: wasm_file_exists
//Requires: wasm_fs, wasm_resolve
//If: wasm
function wasm_file_exists(p) {
  if (!wasm_fs && p === "") return 0;
  const r = wasm_resolve(p);
  return r.dev ? r.dev.exists(r.parts) : +wasm_fs.existsSync(r.path);
}

//Provides: wasm_filepath_exists
//Requires: wasm_fs, wasm_resolve
//If: wasm
function wasm_filepath_exists(p) {
  if (!wasm_fs && p === "") return 0;
  const r = wasm_resolve(p);
  if (r.dev) return r.dev.exists(r.parts);
  try {
    wasm_fs.statSync(r.path);
    return 1;
  } catch (e) {
    if (e.code === "ENOENT" || e.code === "ENOTDIR") return 0;
    throw e;
  }
}

// Follow symlinks, like native and the JS runtime (statSync, not lstat).
//Provides: wasm_is_directory
//Requires: wasm_fs, wasm_resolve
//If: wasm
function wasm_is_directory(p) {
  const r = wasm_resolve(p, "stat");
  return r.dev
    ? +!!r.dev.get(r.parts, "stat", p).entries
    : +wasm_fs.statSync(r.path).isDirectory();
}

//Provides: wasm_is_file
//Requires: wasm_fs, wasm_resolve
//If: wasm
function wasm_is_file(p) {
  const r = wasm_resolve(p, "stat");
  return r.dev
    ? +!r.dev.get(r.parts, "stat", p).entries
    : +wasm_fs.statSync(r.path).isFile();
}

//Provides: wasm_utimes
//Requires: wasm_fs, wasm_resolve
//If: wasm
function wasm_utimes(p, a, m) {
  const r = wasm_resolve(p, "utime");
  if (!r.dev) return wasm_fs.utimesSync(r.path, a, m);
  const n = r.dev.get(r.parts, "utime", p);
  n.atimeMs = a * 1000;
  n.mtimeMs = m * 1000;
}

//Provides: wasm_truncate
//Requires: wasm_fs, wasm_fs_error, wasm_resolve, wasm_mem_resize
//If: wasm
function wasm_truncate(p, l) {
  const r = wasm_resolve(p, "open");
  if (!r.dev) return wasm_fs.truncateSync(r.path, l);
  if (l < 0) throw wasm_fs_error("EINVAL", "truncate", p);
  wasm_mem_resize(r.dev.get_file(r.parts, "open", p), l);
}

//Provides: wasm_ftruncate
//Requires: wasm_fs, wasm_fs_error, wasm_mem_fd, wasm_mem_resize
//If: wasm
function wasm_ftruncate(fd, l) {
  const f = wasm_mem_fd(fd, "ftruncate");
  if (!f) return wasm_fs.ftruncateSync(fd, l);
  if (l < 0 || !(f.flags & 6)) throw wasm_fs_error("EINVAL", "ftruncate", "");
  wasm_mem_resize(f.node, l);
}

//Provides: wasm_rename
//Requires: wasm_fs, wasm_on_windows, wasm_fs_error, wasm_resolve
//If: wasm
function wasm_rename(o, n) {
  const r = wasm_resolve(o, "rename");
  const r2 = wasm_resolve(n, "rename");
  if (r.dev !== r2.dev) throw wasm_fs_error("EXDEV", "rename", n);
  if (r.dev) return r.dev.rename(r.parts, r2.parts, o, n);
  o = r.path;
  n = r2.path;
  var n_stat;
  if (
    wasm_on_windows &&
    (n_stat = wasm_fs.statSync(n, { throwIfNoEntry: false })) &&
    wasm_fs.statSync(o, { throwIfNoEntry: false })?.isDirectory()
  ) {
    if (n_stat.isDirectory()) {
      if (!n.startsWith(o))
        try {
          wasm_fs.rmdirSync(n);
        } catch {}
    } else {
      var e = new Error(`ENOTDIR: not a directory, rename '${o}' -> '${n}'`);
      throw Object.assign(e, {
        errno: -20,
        code: "ENOTDIR",
        syscall: "rename",
        path: n,
      });
    }
  }
  wasm_fs.renameSync(o, n);
}

//Provides: wasm_tmpdir
//Requires: wasm_fs
//If: wasm
function wasm_tmpdir() {
  return wasm_fs ? require("node:os").tmpdir() : "/tmp";
}

//Provides: wasm_tmpdir
//If: wasm
//If: browser
function wasm_tmpdir() {
  return "/tmp";
}

//Provides: wasm_register_node
//Requires: wasm_resolve, wasm_join_path
//If: wasm
// Returns the new file, or null if it does not belong to an in-memory device
function wasm_register_node(name, content) {
  const r = wasm_resolve(name, "open");
  if (!r.dev) return null;
  return r.dev.register(r.parts, content, "open", wasm_join_path(r.abs));
}

//Provides: wasm_register_file
//Requires: wasm_register_node
//If: wasm
// Returns 0 if the file does not belong to an in-memory device
function wasm_register_file(name, content) {
  return wasm_register_node(name, content) ? 1 : 0;
}

//Provides: wasm_register_lazy
//Requires: wasm_register_node, wasm_mem_lazy
//If: wasm
// Returns 0 if the file does not belong to an in-memory device
function wasm_register_lazy(name, load, size) {
  const n = wasm_register_node(name, new Uint8Array(0));
  if (!n) return 0;
  wasm_mem_lazy(n, load, size);
  return 1;
}

//Provides: wasm_register_lazy_file
//Requires: wasm_register_lazy
//If: wasm
// [f] is the callback given to Sys_js.create_lazy_file; [load] calls it.
// [size] is negative when the size is not known.
function wasm_register_lazy_file(load, name, size, f) {
  return wasm_register_lazy(name, () => load(f), size < 0 ? null : size);
}

//Provides: wasm_file_content
//If: wasm
// The content of a file given from JavaScript: a Uint8Array, or a string
// with one character per byte, possibly encoded in base64.
function wasm_file_content(content, base64) {
  if (typeof content !== "string") return new Uint8Array(content);
  const s = base64 ? atob(content) : content;
  // Much faster than Uint8Array.from
  const a = new Uint8Array(s.length);
  for (let i = 0; i < s.length; i++) a[i] = s.charCodeAt(i);
  return a;
}

//Provides: wasm_create_file
//Requires: wasm_register_file, wasm_file_content, wasm_register_lazy
//If: wasm
// Create a file from JavaScript. Fails if the file exists. The content
// can be an object { load, size } for a lazy file: [load] is called to
// get the actual content when the file is first used, and [size], if
// given, is the size reported until then.
function wasm_create_file(name, content, base64) {
  const registered =
    typeof content?.load === "function"
      ? wasm_register_lazy(
          name,
          () => wasm_file_content(content.load(), base64),
          content.size,
        )
      : wasm_register_file(name, wasm_file_content(content, base64));
  if (!registered) throw new Error(`${name}: cannot register file`);
}

//Provides: wasm_fs_init
//Requires: wasm_create_file
//If: wasm
// Called when the program starts, unless compiled with --no-extern-fs:
// add the files registered before the runtime was loaded (see
// [js_of_ocaml build-fs]) and let the host create files, as in the
// JavaScript runtime.
function wasm_fs_init() {
  for (const { name, content, base64 } of globalThis.jsoo_fs_tmp ?? [])
    wasm_create_file(name, content, base64);
  globalThis.jsoo_create_file = wasm_create_file;
  globalThis.jsoo_fs_tmp = [];
}

//Provides: wasm_read_file
//Requires: wasm_fs, wasm_resolve
//If: wasm
function wasm_read_file(name) {
  const r = wasm_resolve(name, "open");
  if (r.dev) {
    const n = r.dev.exists(r.parts) && r.dev.find(r.parts);
    return n?.data ? n.data.subarray(0, n.size) : null;
  }
  return wasm_fs.statSync(r.path, { throwIfNoEntry: false })?.isFile()
    ? wasm_fs.readFileSync(r.path)
    : null;
}

//Provides: wasm_mount_autoload
//Requires: wasm_mount, wasm_MemDevice
//If: wasm
// [f] is the callback given to Sys_js.mount; [autoload] calls it
function wasm_mount_autoload(autoload, path, f) {
  const m = wasm_mount(
    path,
    new wasm_MemDevice((name) => autoload(f, m.path, name)),
  );
}

//Provides: wasm_unmount
//Requires: wasm_mounts, wasm_split_path
//If: wasm
function wasm_unmount(path) {
  const parts = wasm_split_path(path);
  const i = wasm_mounts.findLastIndex(
    (m) =>
      m.parts.length === parts?.length &&
      m.parts.every((c, i) => c === parts[i]),
  );
  if (i >= 0) wasm_mounts.splice(i, 1);
}

//Provides: wasm_mount_points
//Requires: wasm_mounts
//If: wasm
function wasm_mount_points() {
  return wasm_mounts.map((m) => m.path).reverse();
}

// stat/lstat/fstat return the record fields as a plain JS array; the WAT side
// reads it and allocates the OCaml [stats] record (choosing the int or int64
// layout for [st_size] based on the [large] flag it already holds).
//Provides: wasm_stat_fields
//If: wasm
function wasm_stat_fields(s) {
  var kind;
  if (s.isFile()) kind = 0;
  else if (s.isDirectory()) kind = 1;
  else if (s.isCharacterDevice()) kind = 2;
  else if (s.isBlockDevice()) kind = 3;
  else if (s.isSymbolicLink()) kind = 4;
  else if (s.isFIFO()) kind = 5;
  else if (s.isSocket()) kind = 6;
  return [
    s.dev,
    s.ino | 0,
    kind,
    s.mode & 0o7777,
    s.nlink,
    s.uid,
    s.gid,
    s.rdev,
    s.size,
    s.atimeMs / 1000,
    s.mtimeMs / 1000,
    s.ctimeMs / 1000,
  ];
}

//Provides: wasm_stat
//Requires: wasm_fs, wasm_stat_fields, wasm_resolve, wasm_mem_stat
//If: wasm
function wasm_stat(p) {
  const r = wasm_resolve(p, "stat");
  return wasm_stat_fields(
    r.dev
      ? wasm_mem_stat(r.dev.get(r.parts, "stat", p))
      : wasm_fs.statSync(r.path),
  );
}

//Provides: wasm_lstat
//Requires: wasm_fs, wasm_stat_fields, wasm_resolve, wasm_mem_stat
//If: wasm
function wasm_lstat(p) {
  const r = wasm_resolve(p, "lstat");
  return wasm_stat_fields(
    r.dev
      ? wasm_mem_stat(r.dev.get(r.parts, "lstat", p))
      : wasm_fs.lstatSync(r.path),
  );
}

//Provides: wasm_fstat
//Requires: wasm_fs, wasm_stat_fields, wasm_mem_fd, wasm_mem_stat
//If: wasm
function wasm_fstat(fd) {
  const f = wasm_mem_fd(fd, "fstat");
  return wasm_stat_fields(f ? wasm_mem_stat(f.node) : wasm_fs.fstatSync(fd));
}

// ---- Dynamic linking ----
// These instantiate new Wasm modules against the runtime's import object and
// options, which live in the runtime.js closure and are handed over through
// the get_link_state binding ({ imports, options }).

//Provides: wasm_register_fragments
//If: wasm
function wasm_register_fragments(state, unitName, fragmentsSource) {
  // biome-ignore lint/security/noGlobalEval: ..
  const frags = eval?.(fragmentsSource);
  state.imports[unitName + ".fragments"] = frags;
}

//Provides: wasm_load_module
//If: wasm
function wasm_load_module(state, wasmBytes) {
  const module = new WebAssembly.Module(wasmBytes, state.options);
  const inst = new WebAssembly.Instance(module, state.imports);
  Object.assign(state.imports.OCaml, inst.exports);
  return inst.exports["_dynlink.init"]();
}

//Provides: wasm_load_wasmo
//If: wasm
function wasm_load_wasmo(state, zipBytes) {
  const decoder = new TextDecoder("utf-8", { ignoreBOM: 1 });
  // Parse ZIP to extract code.wasm and link_order (uncompressed ZIP)
  const dv = new DataView(
    zipBytes.buffer,
    zipBytes.byteOffset,
    zipBytes.byteLength,
  );
  const len = zipBytes.byteLength;
  // Find End of Central Directory record (search backwards)
  let eocdOff = len - 22;
  while (eocdOff >= 0 && dv.getUint32(eocdOff, true) !== 0x06054b50) eocdOff--;
  if (eocdOff < 0) throw new Error("Invalid ZIP: EOCD not found");
  const cdOff = dv.getUint32(eocdOff + 16, true);
  const cdEntries = dv.getUint16(eocdOff + 10, true);
  // Scan central directory for code.wasm and link_order
  const entries = {};
  let off = cdOff;
  for (let i = 0; i < cdEntries; i++) {
    if (dv.getUint32(off, true) !== 0x02014b50)
      throw new Error("Invalid ZIP: bad CD entry");
    const nameLen = dv.getUint16(off + 28, true);
    const extraLen = dv.getUint16(off + 30, true);
    const commentLen = dv.getUint16(off + 32, true);
    const localOff = dv.getUint32(off + 42, true);
    const name = decoder.decode(
      zipBytes.subarray(off + 46, off + 46 + nameLen),
    );
    const size = dv.getUint32(off + 24, true);
    const localNameLen = dv.getUint16(localOff + 26, true);
    const localExtraLen = dv.getUint16(localOff + 28, true);
    const dataOff = localOff + 30 + localNameLen + localExtraLen;
    entries[name] = zipBytes.subarray(dataOff, dataOff + size);
    off += 46 + nameLen + extraLen + commentLen;
  }
  if (!entries["code.wasm"]) throw new Error("code.wasm not found in .wasmo");
  const module = new WebAssembly.Module(entries["code.wasm"], state.options);
  const inst = new WebAssembly.Instance(module, state.imports);
  Object.assign(state.imports.OCaml, inst.exports);
  const names = decoder.decode(entries.link_order).split("\x00");
  for (const name of names) inst.exports[name + ".init"]();
}

// ---- Assorted self-contained primitives ----

//Provides: wasm_gettimeofday
//If: wasm
function wasm_gettimeofday() {
  return Date.now() / 1000;
}

//Provides: wasm_mktime
//If: wasm
function wasm_mktime(year, month, day, h, m, s) {
  return new Date(year, month, day, h, m, s).getTime();
}

//Provides: wasm_random_seed
//If: wasm
function wasm_random_seed() {
  return crypto.getRandomValues(new Int32Array(12));
}

//Provides: wasm_time
//If: wasm
function wasm_time() {
  return performance.now();
}

//Provides: wasm_weak_new
//If: wasm
function wasm_weak_new(v) {
  return new WeakRef(v);
}

//Provides: wasm_weak_deref
//If: wasm
function wasm_weak_deref(w) {
  var v = w.deref();
  return v === undefined ? null : v;
}

//Provides: wasm_weak_map_new
//If: wasm
function wasm_weak_map_new() {
  return new WeakMap();
}

//Provides: wasm_system
//If: wasm
function wasm_system(c) {
  var res = require("node:child_process").spawnSync(c, {
    shell: true,
    stdio: "inherit",
  });
  if (res.error) throw res.error;
  return res.signal ? 255 : res.status;
}

//Provides: wasm_system
//If: wasm
//If: browser
function wasm_system(_c) {
  return 127;
}

//Provides: wasm_isatty
//If: wasm
// In a browser there is no tty and no [require]; report false instead of
// throwing on the undefined [require].
function wasm_isatty(fd) {
  return globalThis.process?.versions?.node
    ? +require("node:tty").isatty(fd)
    : 0;
}

//Provides: wasm_isatty
//If: wasm
//If: browser
function wasm_isatty(_fd) {
  return 0;
}

//Provides: wasm_getuid
//If: wasm
function wasm_getuid() {
  return globalThis.process?.getuid ? globalThis.process.getuid() : 1;
}

//Provides: wasm_getuid
//If: wasm
//If: browser
function wasm_getuid() {
  return 1;
}

//Provides: wasm_geteuid
//If: wasm
function wasm_geteuid() {
  return globalThis.process?.geteuid ? globalThis.process.geteuid() : 1;
}

//Provides: wasm_geteuid
//If: wasm
//If: browser
function wasm_geteuid() {
  return 1;
}

//Provides: wasm_getgid
//If: wasm
function wasm_getgid() {
  return globalThis.process?.getgid ? globalThis.process.getgid() : 1;
}

//Provides: wasm_getgid
//If: wasm
//If: browser
function wasm_getgid() {
  return 1;
}

//Provides: wasm_getegid
//If: wasm
function wasm_getegid() {
  return globalThis.process?.getegid ? globalThis.process.getegid() : 1;
}

//Provides: wasm_getegid
//If: wasm
//If: browser
function wasm_getegid() {
  return 1;
}

//Provides: wasm_wrap_fun_arguments
//If: wasm
function wasm_wrap_fun_arguments(f) {
  return (...args) => f(args);
}

//Provides: wasm_hash_int
//If: wasm
function wasm_hash_int(h, d) {
  d = Math.imul(d, 0xcc9e2d51 | 0);
  d = (d << 15) | (d >>> 17); // ROTL32(d, 15);
  d = Math.imul(d, 0x1b873593);
  h ^= d;
  h = (h << 13) | (h >>> 19); //ROTL32(h, 13);
  return (((h + (h << 2)) | 0) + (0xe6546b64 | 0)) | 0;
}

//Provides: wasm_hash_string
//Requires: wasm_hash_int
//If: wasm
function wasm_hash_string(h, s) {
  // A string whose code units all fit in a byte (every ASCII string, all of
  // Latin-1) is mixed four code units per word, like a byte string, which
  // matches the JS runtime. This is done in a single pass, which also
  // records whether some code unit does not fit in a byte.
  var len = s.length,
    h0 = h,
    any = 0,
    i,
    w,
    c0,
    c1,
    c2,
    c3;
  for (i = 0; i + 4 <= len; i += 4) {
    c0 = s.charCodeAt(i);
    c1 = s.charCodeAt(i + 1);
    c2 = s.charCodeAt(i + 2);
    c3 = s.charCodeAt(i + 3);
    any |= c0 | c1 | c2 | c3;
    h = wasm_hash_int(h, c0 | (c1 << 8) | (c2 << 16) | (c3 << 24));
  }
  w = 0;
  switch (len & 3) {
    // biome-ignore lint/suspicious/noFallthroughSwitchClause: falls through
    case 3:
      c2 = s.charCodeAt(i + 2);
      any |= c2;
      w = c2 << 16;
    // falls through
    // biome-ignore lint/suspicious/noFallthroughSwitchClause: falls through
    case 2:
      c1 = s.charCodeAt(i + 1);
      any |= c1;
      w |= c1 << 8;
    // falls through
    case 1:
      c0 = s.charCodeAt(i);
      any |= c0;
      w |= c0;
      h = wasm_hash_int(h, w);
  }
  if (any <= 0xff) return h ^ len;
  // Genuine Unicode text: start again, mixing two 16-bit code units per
  // word, so no information is lost (packing them four per word at byte
  // offsets would overlap their high bits).
  h = h0;
  for (i = 0; i + 2 <= len; i += 2) {
    w = s.charCodeAt(i) | (s.charCodeAt(i + 1) << 16);
    h = wasm_hash_int(h, w);
  }
  if (len & 1) h = wasm_hash_int(h, s.charCodeAt(i));
  return h ^ len;
}

//Provides: wasm_map_new
//If: wasm
function wasm_map_new() {
  return new Map();
}

//Provides: wasm_map_get
//If: wasm
function wasm_map_get(m, x) {
  var v = m.get(x);
  return v === undefined ? null : v;
}

//Provides: wasm_map_set
//If: wasm
function wasm_map_set(m, x, v) {
  return m.set(x, v);
}

//Provides: wasm_map_get_or_set
//If: wasm
function wasm_map_get_or_set(m, x, v) {
  var r = m.get(x);
  if (r === undefined) {
    m.set(x, v);
    return null;
  }
  return r;
}

//Provides: wasm_map_delete
//If: wasm
function wasm_map_delete(m, x) {
  return m.delete(x);
}

// ---- Typed arrays and DataViews (bigarray/bigstring/marshal) ----

//Provides: wasm_typed_arrays
//If: wasm
var wasm_typed_arrays = [
  Float32Array,
  Float64Array,
  Int8Array,
  Uint8Array,
  Int16Array,
  Uint16Array,
  Int32Array,
  Int32Array,
  Int32Array,
  Int32Array,
  Float32Array,
  Float64Array,
  Uint8Array,
  Uint16Array,
  Uint8ClampedArray,
];

// See https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Global_Objects/Error/stack
//Provides: wasm_isV8
//If: wasm
var wasm_isV8 = new Error().stack?.includes("\n    at ") ?? false;

//Provides: wasm_dv_call
//If: wasm
var wasm_dv_call = Function.prototype.call;

//Provides: wasm_DV
//If: wasm
var wasm_DV = DataView.prototype;

//Provides: wasm_ta_create
//Requires: wasm_typed_arrays
//If: wasm
function wasm_ta_create(k, sz) {
  return new wasm_typed_arrays[k](sz);
}

//Provides: wasm_ta_normalize
//If: wasm
function wasm_ta_normalize(a) {
  return a instanceof Uint32Array
    ? new Int32Array(a.buffer, a.byteOffset, a.length)
    : a;
}

//Provides: wasm_ta_kind
//Requires: wasm_typed_arrays
//If: wasm
function wasm_ta_kind(a) {
  return wasm_typed_arrays.findIndex((c) => a instanceof c);
}

//Provides: wasm_ta_length
//If: wasm
function wasm_ta_length(a) {
  return a.length;
}

//Provides: wasm_ta_get_i32
//If: wasm
function wasm_ta_get_i32(a, i) {
  return a[i];
}

//Provides: wasm_ta_fill
//If: wasm
function wasm_ta_fill(a, v) {
  return a.fill(v);
}

//Provides: wasm_ta_blit
//If: wasm
function wasm_ta_blit(s, d) {
  return d.set(s);
}

//Provides: wasm_ta_subarray
//If: wasm
function wasm_ta_subarray(a, i, j) {
  return a.subarray(i, j);
}

//Provides: wasm_ta_set
//If: wasm
function wasm_ta_set(a, b, i) {
  return a.set(b, i);
}

//Provides: wasm_ta_new
//If: wasm
function wasm_ta_new(len) {
  return new Uint8Array(len);
}

//Provides: wasm_ta_copy
//If: wasm
function wasm_ta_copy(ta, t, s, e) {
  return ta.copyWithin(t, s, e);
}

//Provides: wasm_ta_bytes
//If: wasm
function wasm_ta_bytes(a) {
  return new Uint8Array(a.buffer, a.byteOffset, a.length * a.BYTES_PER_ELEMENT);
}

//Provides: wasm_dv_make
//If: wasm
function wasm_dv_make(a) {
  return new DataView(a.buffer, a.byteOffset, a.byteLength);
}

//Provides: wasm_dv_get_f64
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_get_f64 = wasm_dv_call.bind(wasm_DV.getFloat64);

//Provides: wasm_dv_get_f32
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_get_f32 = wasm_dv_call.bind(wasm_DV.getFloat32);

//Provides: wasm_dv_get_i64
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_get_i64 = wasm_dv_call.bind(wasm_DV.getBigInt64);

//Provides: wasm_dv_get_i32
//Requires: wasm_dv_call, wasm_DV, wasm_isV8
//If: wasm
// 2026-03-16: using call.bind is faster in V8 which recognize the primitive
// and generate inlined call, but calling a JavaScript function is currently
// faster in other engines which does not have this optimization yet. Use
// benchmarks/bench_dv_getint32.js for performance comparisons.
var wasm_dv_get_i32 = wasm_isV8
  ? wasm_dv_call.bind(wasm_DV.getInt32)
  : (x, y, z) => x.getInt32(y, z);

//Provides: wasm_dv_get_i16
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_get_i16 = wasm_dv_call.bind(wasm_DV.getInt16);

//Provides: wasm_dv_get_ui16
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_get_ui16 = wasm_dv_call.bind(wasm_DV.getUint16);

//Provides: wasm_dv_get_i8
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_get_i8 = wasm_dv_call.bind(wasm_DV.getInt8);

//Provides: wasm_dv_get_ui8
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_get_ui8 = wasm_dv_call.bind(wasm_DV.getUint8);

//Provides: wasm_dv_set_f64
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_set_f64 = wasm_dv_call.bind(wasm_DV.setFloat64);

//Provides: wasm_dv_set_f32
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_set_f32 = wasm_dv_call.bind(wasm_DV.setFloat32);

//Provides: wasm_dv_set_i64
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_set_i64 = wasm_dv_call.bind(wasm_DV.setBigInt64);

//Provides: wasm_dv_set_i32
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_set_i32 = wasm_dv_call.bind(wasm_DV.setInt32);

//Provides: wasm_dv_set_i16
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_set_i16 = wasm_dv_call.bind(wasm_DV.setInt16);

//Provides: wasm_dv_set_i8
//Requires: wasm_dv_call, wasm_DV
//If: wasm
var wasm_dv_set_i8 = wasm_dv_call.bind(wasm_DV.setInt8);

//Provides: wasm_littleEndian
//If: wasm
var wasm_littleEndian = new Uint8Array(new Uint32Array([1]).buffer)[0];

// ---- JavaScript interoperability ----
// Basic operations on JavaScript values used by jslib.wat and a few other
// runtime modules, and by the code generated for the Js_of_ocaml library.

//Provides: wasm_identity
//If: wasm
// Imported with various signatures: the conversion between JavaScript
// values and numbers is performed at the Wasm boundary.
function wasm_identity(x) {
  return x;
}

//Provides: wasm_true
//If: wasm
var wasm_true = true;

//Provides: wasm_false
//If: wasm
var wasm_false = false;

//Provides: wasm_global_this
//If: wasm
var wasm_global_this = globalThis;

//Provides: wasm_get
//If: wasm
function wasm_get(x, y) {
  return x[y];
}

//Provides: wasm_set
//If: wasm
function wasm_set(x, y, z) {
  x[y] = z;
}

//Provides: wasm_delete
//If: wasm
function wasm_delete(x, y) {
  delete x[y];
}

//Provides: wasm_instanceof
//If: wasm
function wasm_instanceof(x, y) {
  return x instanceof y;
}

//Provides: wasm_is_js_error
//If: wasm
function wasm_is_js_error(x) {
  return x instanceof Error;
}

//Provides: wasm_to_js_string
//If: wasm
function wasm_to_js_string(x) {
  return String(x);
}

//Provides: wasm_typeof
//If: wasm
function wasm_typeof(x) {
  return typeof x;
}

//Provides: wasm_equals
//If: wasm
function wasm_equals(x, y) {
  // biome-ignore lint/suspicious/noDoubleEquals: ..
  return x == y;
}

//Provides: wasm_strict_equals
//If: wasm
function wasm_strict_equals(x, y) {
  return x === y;
}

//Provides: wasm_fun_call
//If: wasm
function wasm_fun_call(f, o, args) {
  return f.apply(o, args);
}

//Provides: wasm_meth_call
//If: wasm
function wasm_meth_call(o, f, args) {
  return o[f].apply(o, args);
}

//Provides: wasm_new
//If: wasm
function wasm_new(c, args) {
  return new c(...args);
}

//Provides: wasm_new_obj
//If: wasm
function wasm_new_obj() {
  return {};
}

//Provides: wasm_new_array
//If: wasm
function wasm_new_array(n) {
  return new Array(n);
}

//Provides: wasm_iter_props
//If: wasm
function wasm_iter_props(o, f) {
  for (var nm in o) if (Object.hasOwn(o, nm)) f(nm);
}

//Provides: wasm_array_length
//If: wasm
function wasm_array_length(a) {
  return a.length;
}

//Provides: wasm_array_get
//If: wasm
function wasm_array_get(a, i) {
  return a[i];
}

//Provides: wasm_array_set
//If: wasm
function wasm_array_set(a, i, v) {
  a[i] = v;
}

//Provides: wasm_append_string
//If: wasm
function wasm_append_string(s1, s2) {
  return s1 + s2;
}

// ---- System ----

//Provides: wasm_on_arm64
//If: wasm
var wasm_on_arm64 = globalThis.process?.arch === "arm64" ? 1 : 0;

//Provides: wasm_on_arm64
//If: wasm
//If: browser
var wasm_on_arm64 = 0;

//Provides: wasm_getenv
//If: wasm
function wasm_getenv(n) {
  if (
    globalThis.process?.versions?.node &&
    globalThis.process.env[n] !== undefined
  )
    return globalThis.process.env[n];
  return globalThis.jsoo_env?.[n];
}

//Provides: wasm_getenv
//If: wasm
//If: browser
function wasm_getenv(n) {
  return globalThis.jsoo_env?.[n];
}

//Provides: wasm_backtrace_flag
//Requires: wasm_getenv
//If: wasm
// Whether to record backtraces, initially set from OCAMLRUNPARAM ("b" or
// "b=<n>").
var wasm_backtrace_flag = {
  value: (wasm_getenv("OCAMLRUNPARAM")?.split(",") || []).reduce(
    (b, l) => (l === "b" ? 1 : l.startsWith("b=") ? (+l.slice(2) ? 1 : 0) : b),
    0,
  ),
};

//Provides: wasm_backtrace_status
//Requires: wasm_backtrace_flag
//If: wasm
function wasm_backtrace_status() {
  return wasm_backtrace_flag.value;
}

//Provides: wasm_record_backtrace
//Requires: wasm_backtrace_flag
//If: wasm
function wasm_record_backtrace(b) {
  wasm_backtrace_flag.value = b;
}

//Provides: wasm_exit
//If: wasm
function wasm_exit(n) {
  // like caml_sys_exit in the JavaScript runtime
  if (globalThis.quit) globalThis.quit(n);
  if (globalThis.process?.versions?.node) globalThis.process.exit(n);
}

//Provides: wasm_exit
//If: wasm
//If: browser
function wasm_exit(n) {
  if (globalThis.quit) globalThis.quit(n);
}

//Provides: wasm_argv
//If: wasm
// like caml_argv in the JavaScript runtime: globalThis.scriptArgs is
// [program, ...arguments] (QuickJS), and can be set by a page
function wasm_argv() {
  return globalThis.process?.versions?.node
    ? globalThis.process.argv.slice(1)
    : Array.isArray(globalThis.scriptArgs) && globalThis.scriptArgs.length > 0
      ? globalThis.scriptArgs
      : ["a.out"];
}

//Provides: wasm_argv
//If: wasm
//If: browser
function wasm_argv() {
  return Array.isArray(globalThis.scriptArgs) &&
    globalThis.scriptArgs.length > 0
    ? globalThis.scriptArgs
    : ["a.out"];
}

// ---- Callbacks ----
// Wrap an OCaml closure into a JavaScript function. Calls into OCaml go
// through the [callback] function of runtime.js, which needs the Wasm
// exports; the WAT side passes it as the first argument.

//Provides: wasm_wrap_callback
//If: wasm
function wasm_wrap_callback(callback, f) {
  return function (...args) {
    if (args.length === 0) {
      args = [undefined];
    }
    return callback(f, args.length, args, 1);
  };
}

//Provides: wasm_wrap_callback_args
//If: wasm
function wasm_wrap_callback_args(callback, f) {
  return function (...args) {
    return callback(f, 1, [args], 0);
  };
}

//Provides: wasm_wrap_callback_strict
//If: wasm
function wasm_wrap_callback_strict(callback, arity, f) {
  return function (...args) {
    args.length = arity;
    return callback(f, arity, args, 0);
  };
}

//Provides: wasm_wrap_callback_unsafe
//If: wasm
function wasm_wrap_callback_unsafe(callback, f) {
  return function (...args) {
    return callback(f, args.length, args, 2);
  };
}

//Provides: wasm_wrap_meth_callback
//If: wasm
function wasm_wrap_meth_callback(callback, f) {
  return function (...args) {
    args.unshift(this);
    return callback(f, args.length, args, 1);
  };
}

//Provides: wasm_wrap_meth_callback_args
//If: wasm
function wasm_wrap_meth_callback_args(callback, f) {
  return function (...args) {
    return callback(f, 2, [this, args], 0);
  };
}

//Provides: wasm_wrap_meth_callback_strict
//If: wasm
function wasm_wrap_meth_callback_strict(callback, arity, f) {
  return function (...args) {
    args.length = arity;
    args.unshift(this);
    return callback(f, args.length, args, 0);
  };
}

//Provides: wasm_wrap_meth_callback_unsafe
//If: wasm
function wasm_wrap_meth_callback_unsafe(callback, f) {
  return function (...args) {
    args.unshift(this);
    return callback(f, args.length, args, 2);
  };
}
