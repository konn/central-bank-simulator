// Serve _site/ on this computer only: node ci/scripts/serve-web.mjs [port]
import { createServer } from "node:http";
import { readFile } from "node:fs/promises";
import { extname, join, normalize, sep } from "node:path";
import { fileURLToPath } from "node:url";

const root = fileURLToPath(new URL("../../_site/", import.meta.url));
const types = {
  ".html": "text/html; charset=utf-8",
  ".css": "text/css; charset=utf-8",
  ".js": "text/javascript; charset=utf-8",
  ".mjs": "text/javascript; charset=utf-8",
  ".json": "application/json; charset=utf-8",
  ".wasm": "application/wasm",
  ".png": "image/png",
};
const port = Number(process.argv[2] ?? 8000);

createServer(async (request, response) => {
  try {
    const { pathname } = new URL(request.url, "http://localhost");
    const file = normalize(join(root, decodeURIComponent(pathname)));
    if (!file.startsWith(root)) throw new Error("outside of the site");
    const body = await readFile(file.endsWith(sep) ? join(file, "index.html") : file);
    response.writeHead(200, {
      "content-type": types[extname(file)] ?? (file.endsWith(sep) ? types[".html"] : "application/octet-stream"),
      "cache-control": "no-store",
    });
    response.end(body);
  } catch {
    response.writeHead(404).end("not found");
  }
}).listen(port, "127.0.0.1", () => console.log(`http://localhost:${port}/`));
