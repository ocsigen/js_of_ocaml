// Starts the program compiled to an ES module [file] (--esm), and prints the
// values it exports
import { pathToFileURL } from "node:url";

const [file] = process.argv.slice(2);
const init = (await import(pathToFileURL(file))).default;
const exports = await init({});
console.log("exports:", JSON.stringify(exports));
console.log("globalThis.answer:", globalThis.answer);
