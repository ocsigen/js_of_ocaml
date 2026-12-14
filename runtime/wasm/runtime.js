// Wasm_of_ocaml runtime support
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

(js) => async (args) => {
  // biome-ignore lint/suspicious/noRedundantUseStrict: needed for non-module execution
  "use strict";
  const {
    link,
    src,
    enable_jspi,
    native_effects,
    load,
    target_env,
    base,
    es_module,
  } = args;

  // [target_env] ("browser" or "nodejs", from [--target-env]) fixes the
  // environment at link time. Otherwise (isomorphic), Node.js is detected.
  const isNode = target_env
    ? target_env === "nodejs"
    : globalThis.process?.versions?.node;
  // The [process] object, unless we know we are not running on Node.js
  const node_process =
    target_env === "browser" ? undefined : globalThis.process;

  // In an ES module, [generated] is a function taking the object that
  // receives the values exported by the OCaml program (with [Js.export]);
  // this object is the result of the initialization.
  const ocaml_exports = typeof args.generated === "function" ? {} : undefined;
  const generated = ocaml_exports
    ? args.generated(ocaml_exports)
    : args.generated;

  // Exit code of the program, when [exit] does not stop it (outside
  // Node.js)
  let exit_code = 0;

  // The Math functions are imported from the "Math" module (by float.wat and
  // by the code generated for float operations). Inheriting from Math gives
  // access to all of them; WebAssembly import resolution performs a regular
  // property lookup, which follows the prototype chain.
  const math = Object.assign(Object.create(Math), {
    // No longer used by the compiler or the runtime (see caml_fmod_f64),
    // but still imported by some libraries (Base)
    fmod: (x, y) => x % y,
  });

  const on_windows = isNode && globalThis.process.platform === "win32";

  // Virtual filesystem for embedded files (e.g. CMIs for toplevel). The tables
  // live here (they are populated from [args.files] below); the file
  // operations that consult them live in runtime/js/wasm.js and receive this
  // object via the [vfs] global binding.
  const vfs = {
    files: new Map(), // path -> Uint8Array
    dirs: new Set(), // directory paths
    fds: new Map(), // fd -> { data, offset }
    next_fd: 1000000,
    // The virtual filesystem uses "/" as path separator. On Windows, the
    // program manipulates paths with "\" (Sys.os_type is "Win32"), so
    // normalize paths on registration and before each lookup.
    path: on_windows ? (p) => p.replaceAll("\\", "/") : (p) => p,
    register(name, data) {
      name = vfs.path(name);
      vfs.files.set(name, data);
      let dir = name;
      while (true) {
        const i = dir.lastIndexOf("/");
        if (i <= 0) break;
        dir = dir.slice(0, i);
        vfs.dirs.add(dir);
      }
    },
  };

  if (args.files) {
    for (const [name, data] of Object.entries(args.files)) {
      vfs.register(
        name,
        Uint8Array.from(atob(data), (c) => c.charCodeAt(0)),
      );
    }
  }

  var start_fiber;

  function make_suspending(f) {
    return enable_jspi && WebAssembly?.Suspending
      ? new WebAssembly.Suspending(f)
      : f;
  }
  function make_promising(f) {
    return enable_jspi && WebAssembly?.promising && f
      ? WebAssembly.promising(f)
      : f;
  }

  const decoder = new TextDecoder("utf-8", { ignoreBOM: 1 });
  const encoder = new TextEncoder();

  // View on the scratch area used to convert between OCaml and JavaScript
  // strings: the first caml_buffer_size bytes of the linear memory owned by
  // the C runtime module (see jsstring.wat).  The C code's own data sits above
  // the scratch area, so the view must stop there; that code can also grow the
  // memory, which detaches the ArrayBuffer, so the view is created on demand.
  // A detached buffer has length 0, and so does the initial dummy view, so a
  // single length check covers both the first use and each growth.
  var scratch = new Uint8Array(0);
  function scratch_buffer() {
    if (scratch.byteLength === 0)
      scratch = new Uint8Array(caml_buffer.buffer, 0, caml_buffer_size.value);
    return scratch;
  }

  // Calls into OCaml from JavaScript. With native effects (stack
  // switching), effects cannot be performed across JavaScript frames, so
  // the effect_allowed flag is cleared for the duration of the call:
  // %perform then raises Effect.Unhandled instead of trapping with an
  // unhandled suspend. The flag is restored in a finally block so that a
  // Wasm trap unwinding through this frame cannot leave it stale.
  function callback(f, count, args, kind) {
    if (!native_effects) return caml_callback(f, count, args, kind);
    const saved = effect_allowed.value;
    effect_allowed.value = 0;
    try {
      return caml_callback(f, count, args, kind);
    } finally {
      effect_allowed.value = saved;
    }
  }

  const bindings = {
    jstag:
      WebAssembly.JSTag ||
      // ZZZ not supported in Safari yet
      new WebAssembly.Tag({ parameters: ["externref"], results: [] }),
    read_string: (l) => decoder.decode(scratch_buffer().subarray(0, l)),
    read_string_stream: (l, stream) =>
      decoder.decode(scratch_buffer().subarray(0, l), { stream }),
    write_string: (s) => {
      var start = 0,
        len = s.length;
      for (;;) {
        const { read, written } = encoder.encodeInto(
          s.slice(start),
          scratch_buffer(),
        );
        len -= read;
        if (!len) return written;
        caml_extract_bytes(written);
        start += read;
      }
    },
    // The callback wrappers (in runtime/js/wasm.js) call into OCaml
    // through this function.
    callback,
    vfs,
    exit: (n) => {
      // like caml_sys_exit in the JavaScript runtime
      if (globalThis.quit) globalThis.quit(n);
      if (isNode) globalThis.process.exit(n);
      exit_code = n;
    },
    start_fiber: (x) => start_fiber(x),
    suspend_fiber: make_suspending((f, env) => new Promise((k) => f(k, env))),
    resume_fiber: (k, v) => k(v),
    // The dynamic-linking loaders (in runtime/js/wasm.js) instantiate new
    // modules against these; expose them through a single accessor.
    get_link_state: () => ({ imports, options }),
  };
  const string_ops = {
    test: (v) => +(typeof v === "string"),
    compare: (s1, s2) => (s1 < s2 ? -1 : +(s1 > s2)),
    decodeStringFromUTF8Array: () => "",
    encodeStringToUTF8Array: () => 0,
    fromCharCodeArray: () => "",
    length: (s) => s.length,
    intoCharCodeArray: () => 0,
  };
  // Counters of the representation conversions executed by code compiled
  // with [--debug count-conversions] (per kind, imported from module
  // "conversions") or [--debug count-conversion-sites] (also per site,
  // imported from module "conversion-sites"), created on demand. The nonzero
  // ones are printed on exit, the busiest sites only.
  function make_counters(counters) {
    return new globalThis.Proxy(
      {},
      {
        get(_, name) {
          if (!Object.hasOwn(counters, name))
            counters[name] = new globalThis.WebAssembly.Global(
              { value: "i64", mutable: true },
              0n,
            );
          return counters[name];
        },
      },
    );
  }
  const conversion_counters = {};
  const site_counters = {};
  if (isNode)
    globalThis.process.on("exit", () => {
      const counts = Object.entries(conversion_counters)
        .filter(([_, g]) => g.value !== 0n)
        .sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0))
        .map(([name, g]) => `${name}=${g.value}`);
      const sites = Object.entries(site_counters)
        .filter(([_, g]) => g.value !== 0n)
        .sort(([_a, a], [_b, b]) =>
          b.value > a.value ? 1 : b.value < a.value ? -1 : 0,
        )
        .slice(0, 40);
      if (counts.length || sites.length) {
        const fs = require("node:fs");
        if (counts.length)
          fs.writeSync(2, `conversions: ${counts.join(" ")}\n`);
        for (const [name, g] of sites)
          fs.writeSync(2, `${String(g.value).padStart(14)} ${name}\n`);
      }
    });
  const imports = Object.assign(
    {
      Math: math,
      bindings,
      js,
      "wasm:js-string": string_ops,
      "wasm:text-decoder": string_ops,
      "wasm:text-encoder": string_ops,
      str: new globalThis.Proxy(
        {},
        {
          get(_, prop) {
            return prop;
          },
        },
      ),
      env: {},
      conversions: make_counters(conversion_counters),
      "conversion-sites": make_counters(site_counters),
    },
    generated,
  );
  const options = {
    builtins: ["js-string", "text-decoder", "text-encoder"],
    importedStringConstants: "str",
  };

  function loadRelative(src) {
    let f;
    if (base) f = new URL(src, base);
    else {
      const path = require("node:path");
      f = path.join(path.dirname(module.filename), src);
    }
    return require("node:fs/promises").readFile(f);
  }
  const fetchBase = base ?? globalThis?.document?.currentScript?.src;
  function fetchRelative(src) {
    const url = fetchBase ? new URL(src, fetchBase) : src;
    return fetch(url);
  }
  const loadCode = isNode ? loadRelative : fetchRelative;
  async function instantiateModule(code) {
    return isNode
      ? WebAssembly.instantiate(await code, imports, options)
      : WebAssembly.instantiateStreaming(code, imports, options);
  }
  // Code supplied by [args.load]: a compiled module, a [Response] or bytes
  async function instantiateLoaded(code) {
    code = await code;
    if (code instanceof WebAssembly.Module)
      return { instance: await WebAssembly.instantiate(code, imports) };
    if (globalThis.Response && code instanceof globalThis.Response)
      return WebAssembly.instantiateStreaming(code, imports, options);
    // Compile bytes synchronously: some embedders only allow compiling
    // code while the program starts (workerd accepts [new
    // WebAssembly.Module] there, but an asynchronous compilation never
    // completes).
    const module = new WebAssembly.Module(code, options);
    return { instance: await WebAssembly.instantiate(module, imports) };
  }
  async function instantiateFromDir() {
    imports.OCaml = {};
    const deps = [];
    async function loadModule(module, isRuntime) {
      const sync = module[1].constructor !== Array;
      async function instantiate() {
        const code = load
          ? load(module[0] + ".wasm")
          : loadCode(src + "/" + module[0] + ".wasm");
        await Promise.all(sync ? deps : module[1].map((i) => deps[i]));
        const wasmModule = await (load
          ? instantiateLoaded(code)
          : instantiateModule(code));
        Object.assign(
          isRuntime ? imports.env : imports.OCaml,
          wasmModule.instance.exports,
        );
      }
      const promise = instantiate();
      deps.push(promise);
      return promise;
    }
    async function loadModules(lst) {
      for (const module of lst) {
        await loadModule(module);
      }
    }
    await loadModule(link[0], 1);
    if (link.length > 1) {
      await loadModule(link[1]);
      const workers = new Array(20)
        .fill(link.slice(2).values())
        .map(loadModules);
      await Promise.all(workers);
    }
    return { instance: { exports: Object.assign(imports.env, imports.OCaml) } };
  }
  const wasmModule = await instantiateFromDir();

  var {
    caml_callback,
    effect_allowed,
    caml_start_fiber,
    caml_handle_uncaught_exception,
    caml_buffer,
    caml_buffer_size,
    caml_extract_bytes,
    _initialize,
  } = wasmModule.instance.exports;

  start_fiber = make_promising(caml_start_fiber);
  var _initialize = make_promising(_initialize);
  if (node_process?.on) {
    node_process.on("uncaughtException", (err, _origin) =>
      caml_handle_uncaught_exception(err),
    );
  } else if (globalThis.addEventListener) {
    globalThis.addEventListener(
      "error",
      (event) => event.error && caml_handle_uncaught_exception(event.error),
    );
  }
  await _initialize();
  // Outside Node.js, [exit] does not stop the program. With an ES module,
  // the caller can observe the outcome: report a failed initialization
  // (uncaught exception, or non-zero exit code).
  if (es_module && exit_code) {
    throw new Error(
      `OCaml program exited with code ${exit_code} during initialization`,
    );
  }
  return ocaml_exports;
};
