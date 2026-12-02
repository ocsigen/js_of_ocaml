// Starts the program compiled to an ES module [file] (--esm) without the
// Node.js APIs ([process] is removed), as in a browser: [exit] does not stop
// the program there, and a failed initialization rejects the promise
// returned by [init]. [mode] ("exit" or "raise") makes the initialization
// fail. The code is fetched with a [fetch] function reading files.
import { readFile } from "node:fs/promises";
import { pathToFileURL } from "node:url";

const [file, mode] = process.argv.slice(2);
const url = pathToFileURL(file);
globalThis.fetch = async (u) =>
  new Response(await readFile(new URL(u)), {
    headers: { "content-type": "application/wasm" },
  });
if (mode) globalThis.failInit = mode;
delete globalThis.process;
const init = (await import(url)).default;
try {
  const exports = await init();
  console.log("exports:", JSON.stringify(exports));
} catch (e) {
  console.log("rejected:", e.message);
}
