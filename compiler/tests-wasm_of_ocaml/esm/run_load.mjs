// Starts the program compiled to an ES module [file] (--esm), supplying the
// code with the [load] option, which returns [kind]: "bytes", "module" (a
// WebAssembly.Module) or "response" (a Response). As in a host such as
// Cloudflare Workers, the program cannot get the code by itself: [process]
// is removed and [fetch] fails.
import { readFile } from "node:fs/promises";
import { join } from "node:path";
import { pathToFileURL } from "node:url";

const [file, assets, kind] = process.argv.slice(2);
const url = pathToFileURL(file);
globalThis.fetch = (u) => {
  throw new Error(`unexpected fetch of ${u}`);
};
delete globalThis.process;
const init = (await import(url)).default;
let loaded = 0;
async function load(name) {
  loaded++;
  const bytes = await readFile(join(assets, name));
  switch (kind) {
    case "bytes":
      return bytes;
    case "module":
      // The compile options used by the loader
      return new WebAssembly.Module(bytes, {
        builtins: ["js-string", "text-decoder", "text-encoder"],
        importedStringConstants: "str",
      });
    case "response":
      return new Response(bytes, {
        headers: { "content-type": "application/wasm" },
      });
  }
}
const exports = await init({ load });
console.log("exports:", JSON.stringify(exports), "loaded:", loaded > 0);
