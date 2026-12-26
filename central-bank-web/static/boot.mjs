// Loads the GHC Wasm module, gives it the little of WASI that it needs, and
// starts the game. Adapted from slidenotes' assets/runtime/boot.mjs.

import jsffi from "./ghc_wasm_jsffi.js";

const BADF = 8; // No such file descriptor: ends the search for preopened directories.
const NOSYS = 52; // There is no file system.

function wasi(getMemory) {
  const view = () => new DataView(getMemory().buffer);
  const decoder = new TextDecoder();
  const noneOf = (countPtr, sizePtr) => {
    view().setUint32(countPtr, 0, true);
    view().setUint32(sizePtr, 0, true);
    return 0;
  };
  return {
    args_get: () => 0,
    args_sizes_get: noneOf,
    environ_get: () => 0,
    environ_sizes_get: noneOf,
    clock_time_get(_id, _precision, out) {
      const ms = performance.timeOrigin + performance.now();
      view().setBigUint64(out, BigInt(Math.round(ms * 1000)) * 1000n, true);
      return 0;
    },
    random_get(ptr, len) {
      crypto.getRandomValues(new Uint8Array(getMemory().buffer, ptr, len));
      return 0;
    },
    fd_write(fd, iovs, count, writtenPtr) {
      let text = "";
      let written = 0;
      for (let i = 0; i < count; i++) {
        const ptr = view().getUint32(iovs + 8 * i, true);
        const len = view().getUint32(iovs + 8 * i + 4, true);
        text += decoder.decode(new Uint8Array(getMemory().buffer, ptr, len));
        written += len;
      }
      if (text) (fd === 2 ? console.error : console.log)(text);
      view().setUint32(writtenPtr, written, true);
      return 0;
    },
    fd_close: () => 0,
    fd_fdstat_get: () => 0,
    fd_fdstat_set_flags: () => 0,
    fd_read: () => 0,
    fd_seek: () => 0,
    fd_prestat_get: () => BADF,
    fd_prestat_dir_name: () => BADF,
    poll_oneoff: () => 0,
    sched_yield: () => 0,
    proc_exit(code) {
      throw new Error(`The game exited with code ${code}`);
    },
  };
}

function finished() {
  try {
    sessionStorage.removeItem("refreshed"); // See index.html.
  } catch {
    // No storage, so nothing was written either.
  }
}

async function boot() {
  const exports = {};
  const provided = {
    wasi_snapshot_preview1: wasi(() => exports.memory),
    ghc_wasm_jsffi: jsffi(exports),
  };
  const load = async (name) => {
    const response = await fetch(new URL(name, import.meta.url));
    if (!response.ok) throw new Error(`${name}: HTTP ${response.status}`);
    return response;
  };
  const loadTexts = async () => {
    const texts = await (await load("texts.json")).text();
    document.title = JSON.parse(texts).title;
    globalThis.centralBankTexts = texts; // Read by CentralBank.Web.
  };
  const [program] = await Promise.all([load("game.wasm"), loadTexts()]);
  const module = await WebAssembly.compile(await program.arrayBuffer());
  // Whatever else the C library mentions concerns files, which do not exist here.
  for (const { module: from, name } of WebAssembly.Module.imports(module)) {
    if (from === "wasi_snapshot_preview1") provided[from][name] ??= () => NOSYS;
  }
  const instance = await WebAssembly.instantiate(module, provided);
  Object.assign(exports, instance.exports);
  exports._initialize();
  await exports.hs_start();
  document.getElementById("loading")?.remove();
}

boot().then(finished, (error) => {
  console.error(error);
  globalThis.refresh();
});
