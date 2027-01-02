import {
  WASI,
  File,
  OpenFile,
  ConsoleStdout,
} from "https://cdn.jsdelivr.net/npm/@bjorn3/browser_wasi_shim@0.4.2/dist/index.js";
import createGhcWasmJsffi from "./ghc_wasm_jsffi.js";

let wasmExports = null;
let initPromise = null;

async function initWasm() {
  self.postMessage({ type: "status", status: "loading", message: "Loading hprolog.wasm..." });

  const __exports = {};
  const jsffi = createGhcWasmJsffi(__exports);

  const fds = [
    new OpenFile(new File([])),
    ConsoleStdout.lineBuffered((msg) => console.log("[HProlog stdout]", msg)),
    ConsoleStdout.lineBuffered((msg) => console.error("[HProlog stderr]", msg)),
  ];
  const wasi = new WASI(["hprolog"], [], fds);

  const response = await fetch("./hprolog.wasm");
  if (!response.ok) {
    throw new Error(`Failed to load hprolog.wasm (HTTP ${response.status})`);
  }

  let instance;
  if (WebAssembly.instantiateStreaming) {
    try {
      const res = await WebAssembly.instantiateStreaming(response, {
        wasi_snapshot_preview1: wasi.wasiImport,
        ghc_wasm_jsffi: jsffi,
      });
      instance = res.instance;
    } catch {
      const buf = await (await fetch("./hprolog.wasm")).arrayBuffer();
      const res = await WebAssembly.instantiate(buf, {
        wasi_snapshot_preview1: wasi.wasiImport,
        ghc_wasm_jsffi: jsffi,
      });
      instance = res.instance;
    }
  } else {
    const buf = await response.arrayBuffer();
    const res = await WebAssembly.instantiate(buf, {
      wasi_snapshot_preview1: wasi.wasiImport,
      ghc_wasm_jsffi: jsffi,
    });
    instance = res.instance;
  }

  Object.assign(__exports, instance.exports);
  wasi.initialize(instance);
  if (typeof instance.exports.hs_init === "function") {
    instance.exports.hs_init(0, 0);
  }

  wasmExports = instance.exports;
  const initJson = await wasmExports.hp_init();
  self.postMessage({
    type: "status",
    status: "ready",
    data: JSON.parse(initJson),
  });
}

function ensureReady() {
  if (!initPromise) {
    initPromise = initWasm().catch((err) => {
      self.postMessage({
        type: "status",
        status: "error",
        message: err?.message || String(err),
      });
      throw err;
    });
  }
  return initPromise;
}

ensureReady();

self.onmessage = async (event) => {
  const { id, action, payload } = event.data;
  try {
    await ensureReady();
    let rawJson;
    if (action === "loadProgram") {
      rawJson = await wasmExports.hp_load_program(payload.name, payload.source);
    } else if (action === "eval") {
      rawJson = await wasmExports.hp_eval(payload.input);
    } else if (action === "next") {
      rawJson = await wasmExports.hp_next();
    } else if (action === "dismiss") {
      rawJson = await wasmExports.hp_dismiss();
    } else {
      throw new Error(`Unknown action: ${action}`);
    }
    self.postMessage({ id, ok: true, data: JSON.parse(rawJson) });
  } catch (err) {
    self.postMessage({
      id,
      ok: false,
      error: err?.message || String(err),
    });
  }
};
