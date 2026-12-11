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
// These operations used to live in the `bindings` object of
// runtime/wasm/runtime.js. The ones that consult the virtual filesystem
// receive the `vfs` object (kept in the closure, populated from the embedded
// files) as an extra first parameter; the WAT side passes `$vfs`.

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
//Requires: wasm_fs, wasm_access_flags
//If: wasm
function wasm_access(p, flags) {
  return wasm_fs.accessSync(
    p,
    wasm_access_flags.reduce((f, v, i) => (flags & (1 << i) ? f | v : f), 0),
  );
}

//Provides: wasm_open
//Requires: wasm_fs, wasm_open_flags, wasm_console_name
//If: wasm
function wasm_open(vfs, p, flags, perm) {
  const vp = vfs.path(p);
  if (vfs.files.has(vp) && !(flags & 2)) {
    const fd = vfs.next_fd++;
    vfs.fds.set(fd, { data: vfs.files.get(vp), offset: 0 });
    return fd;
  }
  if (flags & 2048 && wasm_fs.constants.O_NOFOLLOW === undefined) {
    // O_NOFOLLOW is not available on Windows: fail like native OCaml
    const err = new Error(`EINVAL: invalid argument, open '${p}'`);
    err.code = "EINVAL";
    err.syscall = "open";
    err.path = p;
    throw err;
  }
  return wasm_fs.openSync(
    wasm_console_name(p),
    wasm_open_flags.reduce((f, v, i) => (flags & (1 << i) ? f | v : f), 0),
    perm,
  );
}

//Provides: wasm_close
//Requires: wasm_fs
//If: wasm
function wasm_close(vfs, fd) {
  if (vfs.fds.has(fd)) {
    vfs.fds.delete(fd);
    return;
  }
  wasm_fs.closeSync(fd);
}

//Provides: wasm_write_decoder
//Requires: wasm_fs
//If: wasm
var wasm_write_decoder = wasm_fs
  ? null
  : new TextDecoder("utf-8", { ignoreBOM: 1 });

//Provides: wasm_write
//Requires: wasm_fs, wasm_write_decoder
//If: wasm
function wasm_write(fd, b, o, l, p) {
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
//Requires: wasm_fs
//If: wasm
function wasm_read(vfs, fd, b, o, l, p) {
  const vf = vfs.fds.get(fd);
  if (vf) {
    const pos = p === null ? vf.offset : Number(p);
    const n = Math.min(l, vf.data.length - pos);
    if (n <= 0) return 0;
    b.set(vf.data.subarray(pos, pos + n), o);
    vf.offset = pos + n;
    return n;
  }
  return wasm_fs.readSync(fd, b, o, l, p);
}

//Provides: wasm_fsync
//Requires: wasm_fs
//If: wasm
function wasm_fsync(fd) {
  return wasm_fs.fsyncSync(fd);
}

//Provides: wasm_file_size
//Requires: wasm_fs
//If: wasm
function wasm_file_size(vfs, fd) {
  const vf = vfs.fds.get(fd);
  if (vf) return BigInt(vf.data.length);
  return wasm_fs.fstatSync(fd, { bigint: true }).size;
}

//Provides: wasm_mkdir
//Requires: wasm_fs
//If: wasm
function wasm_mkdir(p, m) {
  return wasm_fs.mkdirSync(p, m);
}

//Provides: wasm_rmdir
//Requires: wasm_fs
//If: wasm
function wasm_rmdir(p) {
  return wasm_fs.rmdirSync(p);
}

//Provides: wasm_link
//Requires: wasm_fs
//If: wasm
function wasm_link(d, s) {
  return wasm_fs.linkSync(d, s);
}

//Provides: wasm_symlink
//Requires: wasm_fs
//If: wasm
function wasm_symlink(t, p, kind) {
  return wasm_fs.symlinkSync(t, p, [null, "file", "dir"][kind]);
}

//Provides: wasm_readlink
//Requires: wasm_fs
//If: wasm
function wasm_readlink(p) {
  return wasm_fs.readlinkSync(p);
}

//Provides: wasm_unlink
//Requires: wasm_fs
//If: wasm
function wasm_unlink(p) {
  return wasm_fs.unlinkSync(p);
}

//Provides: wasm_read_dir
//Requires: wasm_fs
//If: wasm
function wasm_read_dir(vfs, p) {
  const vp = vfs.path(p);
  const prefix = vp.endsWith("/") ? vp : vp + "/";
  const entries = new Set();
  for (const name of vfs.files.keys()) {
    if (name.startsWith(prefix)) {
      const rest = name.slice(prefix.length);
      const slash = rest.indexOf("/");
      entries.add(slash < 0 ? rest : rest.slice(0, slash));
    }
  }
  if (wasm_fs) {
    try {
      for (const e of wasm_fs.readdirSync(p)) entries.add(e);
    } catch (e) {
      if (entries.size === 0) throw e;
    }
  }
  return [...entries];
}

//Provides: wasm_opendir
//Requires: wasm_fs
//If: wasm
// node's Dir.readSync does not report "." and ".."; native does
function wasm_opendir(p) {
  return { dir: wasm_fs.opendirSync(p), dots: [".", ".."] };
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
//Requires: wasm_fs
//If: wasm
function wasm_chmod(p, perms) {
  return wasm_fs.chmodSync(p, perms);
}

//Provides: wasm_fchmod
//Requires: wasm_fs
//If: wasm
function wasm_fchmod(p, perms) {
  return wasm_fs.fchmodSync(p, perms);
}

//Provides: wasm_file_exists
//Requires: wasm_fs
//If: wasm
function wasm_file_exists(vfs, p) {
  const vp = vfs.path(p);
  if (vfs.files.has(vp) || vfs.dirs.has(vp)) return 1;
  return wasm_fs ? +wasm_fs.existsSync(p) : 0;
}

//Provides: wasm_filepath_exists
//Requires: wasm_fs
//If: wasm
function wasm_filepath_exists(vfs, p) {
  const vp = vfs.path(p);
  if (vfs.files.has(vp) || vfs.dirs.has(vp)) return 1;
  if (!wasm_fs) return 0;
  try {
    wasm_fs.statSync(p);
    return 1;
  } catch (e) {
    if (e.code === "ENOENT" || e.code === "ENOTDIR") return 0;
    throw e;
  }
}

//Provides: wasm_is_directory
//Requires: wasm_fs
//If: wasm
function wasm_is_directory(vfs, p) {
  const vp = vfs.path(p);
  if (vfs.dirs.has(vp)) return 1;
  if (vfs.files.has(vp)) return 0;
  // Follow symlinks, like native and the JS runtime (statSync, not lstat).
  return +wasm_fs.statSync(p).isDirectory();
}

//Provides: wasm_is_file
//Requires: wasm_fs
//If: wasm
function wasm_is_file(vfs, p) {
  const vp = vfs.path(p);
  if (vfs.files.has(vp)) return 1;
  if (vfs.dirs.has(vp)) return 0;
  // Follow symlinks, like native and the JS runtime (statSync, not lstat).
  return +wasm_fs.statSync(p).isFile();
}

//Provides: wasm_utimes
//Requires: wasm_fs
//If: wasm
function wasm_utimes(p, a, m) {
  return wasm_fs.utimesSync(p, a, m);
}

//Provides: wasm_truncate
//Requires: wasm_fs
//If: wasm
function wasm_truncate(p, l) {
  return wasm_fs.truncateSync(p, l);
}

//Provides: wasm_ftruncate
//Requires: wasm_fs
//If: wasm
function wasm_ftruncate(fd, l) {
  return wasm_fs.ftruncateSync(fd, l);
}

//Provides: wasm_rename
//Requires: wasm_fs, wasm_on_windows
//If: wasm
function wasm_rename(o, n) {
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
//If: wasm
function wasm_tmpdir() {
  return require("node:os").tmpdir();
}

//Provides: wasm_tmpdir
//If: wasm
//If: browser
function wasm_tmpdir() {
  return "";
}

//Provides: wasm_register_file
//If: wasm
function wasm_register_file(vfs, name, data) {
  vfs.register(name, data);
}

//Provides: wasm_read_file
//If: wasm
function wasm_read_file(vfs, name) {
  return vfs.files.get(vfs.path(name)) ?? null;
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
//Requires: wasm_fs, wasm_stat_fields
//If: wasm
function wasm_stat(p) {
  return wasm_stat_fields(wasm_fs.statSync(p));
}

//Provides: wasm_lstat
//Requires: wasm_fs, wasm_stat_fields
//If: wasm
function wasm_lstat(p) {
  return wasm_stat_fields(wasm_fs.lstatSync(p));
}

//Provides: wasm_fstat
//Requires: wasm_fs, wasm_stat_fields
//If: wasm
function wasm_fstat(fd) {
  return wasm_stat_fields(wasm_fs.fstatSync(fd));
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

//Provides: wasm_chdir
//If: wasm
function wasm_chdir(x) {
  return globalThis.process.chdir(x);
}

//Provides: wasm_chdir
//If: wasm
//If: browser
function wasm_chdir(_x) {
  throw new Error("chdir is only supported on Node.js");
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

//Provides: wasm_getcwd
//If: wasm
function wasm_getcwd() {
  return globalThis.process?.versions?.node
    ? globalThis.process.cwd()
    : "/static";
}

//Provides: wasm_getcwd
//If: wasm
//If: browser
function wasm_getcwd() {
  return "/static";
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
