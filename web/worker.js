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
  self.postMessage({ type: "status", status: "loading", message: "Cargando hprolog.wasm..." });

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
    throw new Error(`No se pudo cargar hprolog.wasm (HTTP ${response.status})`);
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
  self.postMessage({ type: "status", status: "ready", message: "HProlog WASM listo en el navegador" });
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
    if (action === "query") {
      rawJson = await wasmExports.hp_query(
        payload.program,
        payload.goal,
        payload.strategy,
        payload.maxAnswers,
        payload.maxDepth
      );
    } else if (action === "unify") {
      rawJson = await wasmExports.hp_unify(payload.equations);
    } else if (action === "ast") {
      rawJson = await wasmExports.hp_ast(payload.term);
    } else {
      throw new Error(`Acción desconocida: ${action}`);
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
