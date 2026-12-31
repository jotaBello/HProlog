// ============================================================================
// HProlog Sandbox — Minimalist browser playground for pure SLD resolution
// ============================================================================

// Metadata for known repository examples (loaded dynamically from ./examples/)
const EXAMPLE_META = {
  "peano.pl": {
    desc: "Peano arithmetic (great for comparing DFS vs BFS).",
    defaultQuery: "add(s(z), s(s(z)), R).",
  },
  "cruzar_rio.pl": {
    desc: "Wolf, goat, and cabbage puzzle (loops in DFS, finds optimal 7-step plans in BFS).",
    defaultQuery: "resolver(Plan).",
  },
  "familia.pl": {
    desc: "Family facts, rules, and recursive ancestor relation (uses Horn-clause dif/2).",
    defaultQuery: "abueloDe(X, jose).",
  },
  "family.pl": {
    desc: "Family facts, rules, and recursive ancestor/2 relation.",
    defaultQuery: "grandfatherOf(X, joseph).",
  },
  "lists.pl": {
    desc: "Pure predicates over lists: member/2 and append/3.",
    defaultQuery: "append(A, B, [a, b, c]).",
  },
  "README.pl": {
    desc: "Descriptive facts about HProlog.",
    defaultQuery: "written_in(hprolog, What).",
  },
};

// Built-in fallback when ./examples/index.json is absent (e.g. serving site/playground/ directly)
const FALLBACK_EXAMPLES = [
  {
    file: "peano.pl",
    desc: EXAMPLE_META["peano.pl"].desc,
    defaultQuery: EXAMPLE_META["peano.pl"].defaultQuery,
    code: `% --- Peano Arithmetic ---

peano(z).
peano(s(N)) :-
  peano(N).

add(z, Y, Y).
add(s(X), Y, s(Z)) :-
  add(X, Y, Z).`,
  },
];

let exampleEntries = FALLBACK_EXAMPLES;
let usingFallbackExamples = true;
let userEditedEditor = false;

const TREE_THEMES = {
  default: {
    bg: "#ffffff",
    edge: "#6e4b9e",
    edgeActive: "#442178",
    edgeFail: "#b91c1c",
    badgeFill: "#442178",
    badgeText: "#ffffff",
    goalFill: "#ede7f6",
    goalStroke: "#442178",
    goalText: "#2c144e",
    okFill: "#9be59b",
    okStroke: "#1b7a1b",
    okText: "#0f470f",
    failFill: "#f8d7da",
    failStroke: "#a71d2a",
    failText: "#6f131b",
    truncFill: "#fef3c7",
    truncStroke: "#b45309",
    truncText: "#78350f",
    selectedStroke: "#111111",
  },
  dracula: {
    bg: "#282a36",
    edge: "#6272a4",
    edgeActive: "#bd93f9",
    edgeFail: "#ff5555",
    badgeFill: "#bd93f9",
    badgeText: "#282a36",
    goalFill: "#44475a",
    goalStroke: "#bd93f9",
    goalText: "#f8f8f2",
    okFill: "#2f5f3f",
    okStroke: "#50fa7b",
    okText: "#50fa7b",
    failFill: "#5c262a",
    failStroke: "#ff5555",
    failText: "#ff9999",
    truncFill: "#5a4d24",
    truncStroke: "#f1fa8c",
    truncText: "#f1fa8c",
    selectedStroke: "#ff79c6",
  },
  monokai: {
    bg: "#272822",
    edge: "#75715e",
    edgeActive: "#ae81ff",
    edgeFail: "#f92672",
    badgeFill: "#ae81ff",
    badgeText: "#272822",
    goalFill: "#3e3d32",
    goalStroke: "#66d9ef",
    goalText: "#f8f8f2",
    okFill: "#354a21",
    okStroke: "#a6e22e",
    okText: "#a6e22e",
    failFill: "#4f1c2e",
    failStroke: "#f92672",
    failText: "#ff88b0",
    truncFill: "#4d4522",
    truncStroke: "#e6db74",
    truncText: "#e6db74",
    selectedStroke: "#fd971f",
  },
  "mono-blue": {
    bg: "#f8fbff",
    edge: "#6b93c9",
    edgeActive: "#0b3d91",
    edgeFail: "#93a3b8",
    badgeFill: "#0b3d91",
    badgeText: "#ffffff",
    goalFill: "#e6f0ff",
    goalStroke: "#1d5bbf",
    goalText: "#0a2540",
    okFill: "#cfe2ff",
    okStroke: "#0b3d91",
    okText: "#06204f",
    failFill: "#f1f5f9",
    failStroke: "#64748b",
    failText: "#475569",
    truncFill: "#dbeafe",
    truncStroke: "#3b82f6",
    truncText: "#1e3a8a",
    selectedStroke: "#020617",
  },
  "black-white": {
    bg: "#ffffff",
    edge: "#444444",
    edgeActive: "#000000",
    edgeFail: "#777777",
    badgeFill: "#000000",
    badgeText: "#ffffff",
    goalFill: "#ffffff",
    goalStroke: "#000000",
    goalText: "#000000",
    okFill: "#e5e5e5",
    okStroke: "#000000",
    okText: "#000000",
    failFill: "#f7f7f7",
    failStroke: "#666666",
    failText: "#333333",
    truncFill: "#eeeeee",
    truncStroke: "#333333",
    truncText: "#111111",
    selectedStroke: "#000000",
  },
};

// DOM refs
const statusDot = document.getElementById("status-dot");
const versionText = document.getElementById("version-text");
const newBtn = document.getElementById("new-btn");
const saveBtn = document.getElementById("save-btn");
const examplesBtn = document.getElementById("examples-btn");
const helpBtn = document.getElementById("help-btn");
const modalBackdrop = document.getElementById("modal-backdrop");
const examplesList = document.getElementById("examples-list");

const tabBtns = document.querySelectorAll(".tab-btn");
const programContainer = document.getElementById("program-container");
const canvasContainer = document.getElementById("canvas-container");
const maxDepthContainer = document.getElementById("max-depth-container");
const treeOptions = document.getElementById("tree-options");

const programEditor = document.getElementById("program-editor");
const lineGutter = document.getElementById("line-gutter");
const programState = document.getElementById("program-state");
const reconsultBtn = document.getElementById("reconsult");

const stratBtns = document.querySelectorAll(".strat-btn");
const maxAnswersInput = document.getElementById("max-answers");
const maxDepthInput = document.getElementById("max-depth");
const queryInput = document.getElementById("query-input");
const runQueryBtn = document.getElementById("run-query-btn");
const outputEl = document.getElementById("output");

const svgStage = document.getElementById("svg-stage");
const sldSvg = document.getElementById("sld-svg");
const showOrderToggle = document.getElementById("show-order-toggle");
const zoomInBtn = document.getElementById("zoom-in-btn");
const zoomOutBtn = document.getElementById("zoom-out-btn");
const zoomFitBtn = document.getElementById("zoom-fit-btn");
const nodeInspector = document.getElementById("node-inspector");
const themePills = document.querySelectorAll(".theme-pill");

const shareTitleInput = document.getElementById("share-title");
const generateLinkBtn = document.getElementById("generate-link-btn");
const shareResult = document.getElementById("share-result");
const shareUrlInput = document.getElementById("share-url");
const copyLinkBtn = document.getElementById("copy-link-btn");
const copyFeedback = document.getElementById("copy-feedback");

// State
let wasmReady = false;
let activeTab = "program";
let currentStrategy = "dfs";
let currentTheme = "default";

let hasConsulted = false;
let consultedProgram = null;
let isDirty = false;

// Active stepping session (press Enter repeatedly to request the next answer)
let activeSession = null;

// Query history (Up / Down arrow keys)
const queryHistory = [];
let historyCursor = -1;
let historyDraft = "";

// SLD tree state
let lastTreeResult = null;
let activeAnswerIndex = -1;
let selectedTreeNode = null;
let viewBox = { x: 0, y: 0, w: 800, h: 460 };
let baseBounds = { x: 0, y: 0, w: 800, h: 460 };
let isDragging = false;
let dragStart = { clientX: 0, clientY: 0, vx: 0, vy: 0 };

// Worker RPC
const worker = new Worker("./worker.js", { type: "module" });
let nextRpcId = 1;
const pendingRpc = new Map();
let workerErrorShown = false;

function showRuntimeError(message) {
  wasmReady = false;
  statusDot.className = "status-dot error";
  statusDot.title = message;
  versionText.textContent = "HProlog WASM (not loaded)";
  reconsultBtn.disabled = true;
  runQueryBtn.disabled = true;
  if (!workerErrorShown) {
    workerErrorShown = true;
    prependSystemMessage("runtime", message, "is-error");
  }
}

worker.onerror = (event) => {
  showRuntimeError(
    event.message ||
      "Failed to start the WASM worker (hprolog.wasm and ghc_wasm_jsffi.js are missing)."
  );
};

worker.onmessageerror = () => {
  showRuntimeError("Communication error with the WebAssembly worker.");
};

worker.onmessage = (event) => {
  const msg = event.data;
  if (msg.type === "status") {
    wasmReady = msg.status === "ready";
    statusDot.className =
      "status-dot" + (wasmReady ? " ready" : msg.status === "error" ? " error" : "");
    statusDot.title = msg.message || "";
    versionText.textContent =
      msg.status === "error" ? "HProlog WASM (not loaded)" : "HProlog 1.0.0.0 (WASM)";
    reconsultBtn.disabled = !wasmReady;
    runQueryBtn.disabled = !wasmReady;

    if (wasmReady && !hasConsulted && programEditor.value.trim().length > 0) {
      consultProgram();
    } else if (msg.status === "error") {
      showRuntimeError(msg.message || "Failed to load hprolog.wasm.");
    }
    return;
  }

  const resolver = pendingRpc.get(msg.id);
  if (!resolver) return;
  pendingRpc.delete(msg.id);
  if (msg.ok) resolver.resolve(msg.data);
  else resolver.reject(new Error(msg.error));
};

function callWasm(action, payload) {
  return new Promise((resolve, reject) => {
    const id = nextRpcId++;
    pendingRpc.set(id, { resolve, reject });
    worker.postMessage({ id, action, payload });
  });
}

// ============================================================================
// Utilities
// ============================================================================

function escapeHtml(str) {
  return String(str)
    .replaceAll("&", "&amp;")
    .replaceAll("<", "&lt;")
    .replaceAll(">", "&gt;")
    .replaceAll('"', "&quot;");
}

function stripTrailingDot(str) {
  return str.endsWith(".") ? str.slice(0, -1) : str;
}

function encodeSharePayload(obj) {
  const json = JSON.stringify(obj);
  const bytes = new TextEncoder().encode(json);
  let binary = "";
  for (const b of bytes) binary += String.fromCharCode(b);
  return btoa(binary).replaceAll("+", "-").replaceAll("/", "_").replaceAll("=", "");
}

function decodeSharePayload(hashStr) {
  if (!hashStr || !hashStr.startsWith("#s=")) return null;
  try {
    let b64 = hashStr.slice(3).replaceAll("-", "+").replaceAll("_", "/");
    while (b64.length % 4) b64 += "=";
    const binary = atob(b64);
    const bytes = Uint8Array.from(binary, (c) => c.charCodeAt(0));
    return JSON.parse(new TextDecoder().decode(bytes));
  } catch {
    return null;
  }
}

// ============================================================================
// Editor gutter & state
// ============================================================================

function syncLineNumbers() {
  const lines = programEditor.value.split("\n").length;
  let out = "";
  for (let i = 1; i <= lines; i++) out += i + (i < lines ? "\n" : "");
  lineGutter.textContent = out;
  lineGutter.scrollTop = programEditor.scrollTop;
}

function clearActiveSession() {
  if (activeSession && activeSession.nextBtn) {
    activeSession.nextBtn.remove();
    activeSession.nextBtn = null;
  }
  activeSession = null;
}

function updateProgramStateUI(kind, text) {
  programState.textContent = text;
  programState.className = "program-state" + (kind ? " " + kind : "");
  reconsultBtn.textContent = hasConsulted ? "Reconsult program" : "Consult program";
  reconsultBtn.classList.toggle("needs-consult", !hasConsulted || isDirty);
}

programEditor.addEventListener("input", () => {
  userEditedEditor = true;
  syncLineNumbers();
  if (hasConsulted && programEditor.value !== consultedProgram) {
    isDirty = true;
    updateProgramStateUI("dirty", "modified *");
  } else if (hasConsulted) {
    isDirty = false;
    updateProgramStateUI("", "consulted");
  } else {
    updateProgramStateUI("", "not consulted");
  }
});

programEditor.addEventListener("scroll", () => {
  lineGutter.scrollTop = programEditor.scrollTop;
});

programEditor.addEventListener("keydown", (e) => {
  if (e.key === "Tab") {
    e.preventDefault();
    const start = programEditor.selectionStart;
    const end = programEditor.selectionEnd;
    programEditor.setRangeText("  ", start, end, "end");
    programEditor.dispatchEvent(new Event("input"));
  } else if ((e.ctrlKey || e.metaKey) && e.key === "Enter" && wasmReady) {
    e.preventDefault();
    consultProgram().then((ok) => {
      if (ok && queryInput.value.trim()) {
        runQueryFromInput(true);
      }
    });
  }
});

// ============================================================================
// Tabs & Modals
// ============================================================================

function switchTab(tab) {
  activeTab = tab;
  tabBtns.forEach((btn) => {
    btn.classList.toggle("selected-section", btn.dataset.tab === tab);
  });
  const isDeriv = tab === "derivation";
  programContainer.classList.toggle("active", !isDeriv);
  programContainer.hidden = isDeriv;
  canvasContainer.classList.toggle("active", isDeriv);
  canvasContainer.hidden = !isDeriv;
  maxDepthContainer.hidden = !isDeriv;
  treeOptions.hidden = !isDeriv;
  if (isDeriv && lastTreeResult) {
    renderSvgTree(true);
  }
}

tabBtns.forEach((btn) => {
  btn.addEventListener("click", () => switchTab(btn.dataset.tab));
});

function closeAllModals() {
  document.querySelectorAll(".sandbox-modal").forEach((m) => (m.hidden = true));
  modalBackdrop.hidden = true;
}

function openModal(id) {
  closeAllModals();
  const modal = document.getElementById(id);
  if (!modal) return;
  modal.hidden = false;
  modalBackdrop.hidden = false;
}

modalBackdrop.addEventListener("click", closeAllModals);
document.querySelectorAll(".modal-close").forEach((btn) => {
  btn.addEventListener("click", closeAllModals);
});
window.addEventListener("keydown", (e) => {
  if (e.key === "Escape") closeAllModals();
});

newBtn.addEventListener("click", () => {
  programEditor.value = "";
  syncLineNumbers();
  queryInput.value = "";
  outputEl.innerHTML = "";
  hasConsulted = false;
  consultedProgram = null;
  isDirty = false;
  clearActiveSession();
  lastTreeResult = null;
  activeAnswerIndex = -1;
  selectedTreeNode = null;
  sldSvg.innerHTML = "";
  nodeInspector.textContent = "Click a node in the tree to inspect its details.";
  history.replaceState(null, "", window.location.pathname + window.location.search);
  updateProgramStateUI("", "not consulted");
  programEditor.focus();
});

saveBtn.addEventListener("click", () => {
  shareResult.hidden = true;
  copyFeedback.hidden = true;
  openModal("save-modal");
});

generateLinkBtn.addEventListener("click", () => {
  const payload = {
    t: shareTitleInput.value.trim(),
    p: programEditor.value,
    q: queryInput.value,
    s: currentStrategy,
  };
  const encoded = encodeSharePayload(payload);
  const url = `${window.location.origin}${window.location.pathname}#s=${encoded}`;
  history.replaceState(null, "", `#s=${encoded}`);
  shareUrlInput.value = url;
  shareResult.hidden = false;
  copyFeedback.hidden = true;
  shareUrlInput.select();
});

copyLinkBtn.addEventListener("click", async () => {
  try {
    await navigator.clipboard.writeText(shareUrlInput.value);
    copyFeedback.hidden = false;
  } catch {
    shareUrlInput.select();
    document.execCommand("copy");
    copyFeedback.hidden = false;
  }
});

examplesBtn.addEventListener("click", () => openModal("examples-modal"));
helpBtn.addEventListener("click", () => openModal("help-modal"));

function renderExamplesModal() {
  examplesList.innerHTML = "";
  for (const entry of exampleEntries) {
    const btn = document.createElement("button");
    btn.type = "button";
    btn.className = "example-item";
    btn.innerHTML =
      `<span class="example-item-title">${escapeHtml(entry.file)}</span>` +
      `<span class="example-item-desc">${escapeHtml(entry.desc)}</span>`;
    btn.addEventListener("click", async () => {
      closeAllModals();
      await loadExampleEntry(entry, { autoConsult: true });
    });
    examplesList.appendChild(btn);
  }
  if (usingFallbackExamples) {
    const note = document.createElement("p");
    note.className = "modal-note";
    note.textContent = "Showing built-in fallback because ./examples/index.json was not found.";
    examplesList.appendChild(note);
  }
}

async function fetchExampleEntries() {
  try {
    const res = await fetch("./examples/index.json", { cache: "no-cache" });
    if (!res.ok) return false;
    const files = await res.json();
    if (!Array.isArray(files)) return false;
    const plFiles = files.filter((f) => typeof f === "string" && f.endsWith(".pl"));
    if (plFiles.length === 0) return false;

    exampleEntries = plFiles.map((file) => {
      const meta = EXAMPLE_META[file] || {};
      return {
        file,
        desc: meta.desc || `Example file loaded from examples/${file}.`,
        defaultQuery: meta.defaultQuery || "",
        url: `./examples/${encodeURIComponent(file)}`,
      };
    });
    usingFallbackExamples = false;
    renderExamplesModal();
    return true;
  } catch {
    return false;
  }
}

async function loadExampleEntry(entry, { autoConsult = false } = {}) {
  if (!entry) return false;
  let code = entry.code;
  if (typeof code !== "string" && entry.url) {
    try {
      const res = await fetch(entry.url, { cache: "no-cache" });
      if (!res.ok) throw new Error(`HTTP ${res.status}`);
      code = await res.text();
    } catch (err) {
      prependSystemMessage(`load ${entry.file}`, `Failed to load ${entry.url}: ${err.message}`, "is-error");
      return false;
    }
  }
  programEditor.value = code || "";
  syncLineNumbers();
  queryInput.value = entry.defaultQuery || "";
  isDirty = hasConsulted;
  clearActiveSession();
  updateProgramStateUI("", hasConsulted ? "modified *" : "not consulted");
  if (autoConsult && wasmReady) {
    await consultProgram();
  }
  return true;
}

// Clickable snippets in Help modal
document.querySelectorAll(".snippet-chip").forEach((chip) => {
  chip.addEventListener("click", () => {
    const txt = chip.textContent;
    if (chip.dataset.insert === "query") {
      queryInput.value = txt;
      closeAllModals();
      queryInput.focus();
    } else {
      const cur = programEditor.value;
      const sep = cur.length > 0 && !cur.endsWith("\n") ? "\n" : "";
      programEditor.value = cur + sep + txt + "\n";
      syncLineNumbers();
      programEditor.dispatchEvent(new Event("input"));
      closeAllModals();
      programEditor.focus();
    }
  });
});

// Strategy & Tree Theme
stratBtns.forEach((btn) => {
  btn.addEventListener("click", () => {
    currentStrategy = btn.dataset.strategy;
    stratBtns.forEach((b) => b.classList.toggle("active", b === btn));
    clearActiveSession();
  });
});

themePills.forEach((pill) => {
  pill.addEventListener("click", () => {
    currentTheme = pill.dataset.theme;
    themePills.forEach((p) => p.classList.toggle("active", p === pill));
    renderSvgTree(false);
  });
});

// ============================================================================
// Output Stream Helpers (reverse chronological order)
// ============================================================================

function createGoalCard(promptText) {
  const lastDiv = document.createElement("div");
  lastDiv.className = "last";
  lastDiv.textContent = promptText;

  const goalDiv = document.createElement("div");
  goalDiv.className = "goal";

  const bodyDiv = document.createElement("div");
  bodyDiv.className = "goal-answers";
  goalDiv.appendChild(bodyDiv);

  outputEl.prepend(goalDiv);
  outputEl.prepend(lastDiv);
  outputEl.scrollTop = 0;

  return { lastDiv, goalDiv, bodyDiv };
}

function prependLine(container, text, extraClass = "") {
  if (container.childNodes.length > 0) {
    const hr = document.createElement("hr");
    hr.className = "sep";
    container.prepend(hr);
  }
  const div = document.createElement("div");
  div.className = "answer" + (extraClass ? " " + extraClass : "");
  div.textContent = text;
  container.prepend(div);
  return div;
}

function prependSystemMessage(label, text, cls = "") {
  const { bodyDiv } = createGoalCard(`?- ${label}`);
  prependLine(bodyDiv, text, cls);
}

// ============================================================================
// Consult & Query Lifecycle
// ============================================================================

async function consultProgram() {
  if (!wasmReady) return false;
  const source = programEditor.value;
  try {
    const res = await callWasm("query", {
      program: source,
      goal: "hp_consult_probe.",
      strategy: "dfs",
      maxAnswers: 1,
      maxDepth: 1,
    });
    const { bodyDiv } = createGoalCard("?- consult");
    if (!res.ok) {
      updateProgramStateUI("error", "syntax error");
      prependLine(bodyDiv, res.error, "is-error");
      return false;
    }
    hasConsulted = true;
    consultedProgram = source;
    isDirty = false;
    clearActiveSession();
    const word = res.clauseCount === 1 ? "clause" : "clauses";
    updateProgramStateUI("", `${res.clauseCount} ${word}`);
    prependLine(bodyDiv, `parsing program: ok! (${res.clauseCount} ${word})`);
    return true;
  } catch (err) {
    updateProgramStateUI("error", "error");
    prependSystemMessage("consult", err.message, "is-error");
    return false;
  }
}

reconsultBtn.addEventListener("click", () => consultProgram());

function recordHistory(q) {
  if (q && queryHistory[0] !== q) {
    queryHistory.unshift(q);
    if (queryHistory.length > 40) queryHistory.pop();
  }
  historyCursor = -1;
  historyDraft = "";
}

function updateNextInlineButton(session) {
  if (session.nextBtn) {
    session.nextBtn.remove();
    session.nextBtn = null;
  }
  if (!session.exhausted && session.metaDiv) {
    const btn = document.createElement("button");
    btn.type = "button";
    btn.className = "next-inline-btn";
    btn.textContent = "next (;)";
    btn.title = "You can also press ENTER without editing the query";
    btn.addEventListener("click", () => stepActiveSession(session));
    session.metaDiv.appendChild(btn);
    session.nextBtn = btn;
  }
}

function stepActiveSession(session) {
  if (session.cursor < session.answers.length) {
    const ans = session.answers[session.cursor];
    const text = stripTrailingDot(ans.pretty);
    const isTrueOnly = text === "true";
    prependLine(session.bodyDiv, text, isTrueOnly ? "is-true" : "");
    activeAnswerIndex = session.cursor;
    session.cursor++;

    if (activeTab === "derivation" && session.treeResult) {
      lastTreeResult = session.treeResult;
      renderSvgTree(false);
    }
    updateNextInlineButton(session);
    return;
  }

  // Exhausted buffered answers
  session.exhausted = true;
  if (session.truncated) {
    prependLine(
      session.bodyDiv,
      `limit reached (max: ${session.maxAnswers})`,
      "is-limit"
    );
  } else {
    prependLine(session.bodyDiv, "false", "is-false");
  }
  updateNextInlineButton(session);
}

async function runSpecialCommand(raw) {
  const isUnify = raw === ":unify" || raw.startsWith(":unify ");
  const arg = raw.slice(isUnify ? 6 : 4).trim();
  const { bodyDiv } = createGoalCard(`?- ${raw}`);

  if (!arg) {
    prependLine(
      bodyDiv,
      isUnify ? "Usage: :unify t1 = t2, ..." : "Usage: :ast <term>",
      "is-error"
    );
    return;
  }

  if (isUnify) {
    const res = await callWasm("unify", { equations: arg });
    if (!res.ok) {
      prependLine(bodyDiv, res.error, "is-error");
      return;
    }
    if (!res.unified) {
      prependLine(bodyDiv, "false (failed to unify / occurs check)", "is-false");
      return;
    }
    const pretty = stripTrailingDot(res.pretty);
    prependLine(bodyDiv, pretty === "true" ? "true" : `MGU: ${pretty}`, "is-true");
    return;
  }

  const res = await callWasm("ast", { term: arg });
  if (!res.ok) {
    prependLine(bodyDiv, res.error, "is-error");
    return;
  }
  const box = document.createElement("div");
  box.className = "write-box";
  box.textContent = `Prolog : ${res.prolog}\nHaskell: ${res.haskell}`;
  bodyDiv.prepend(box);
}

async function runQueryFromInput(forceNew = false) {
  if (!wasmReady) return;
  const raw = queryInput.value.trim();
  if (!raw) return;

  // Special REPL commands (:unify / :ast) work even without consulting a program
  if (
    raw === ":unify" ||
    raw.startsWith(":unify ") ||
    raw === ":ast" ||
    raw.startsWith(":ast ")
  ) {
    clearActiveSession();
    recordHistory(raw);
    try {
      await runSpecialCommand(raw);
    } catch (err) {
      prependSystemMessage(raw, err.message, "is-error");
    }
    return;
  }

  const maxAnswers = Math.max(1, Math.min(200, parseInt(maxAnswersInput.value, 10) || 20));
  const maxDepth = Math.max(1, Math.min(15, parseInt(maxDepthInput.value, 10) || 6));

  // Pressing Enter again without changing the query advances the active session
  if (
    !forceNew &&
    activeSession &&
    activeSession.rawQuery === raw &&
    activeSession.strategy === currentStrategy &&
    activeSession.maxAnswers === maxAnswers &&
    activeSession.maxDepth === maxDepth &&
    activeSession.tab === activeTab
  ) {
    stepActiveSession(activeSession);
    return;
  }

  if (!hasConsulted) {
    const { bodyDiv } = createGoalCard(`?- ${raw}`);
    prependLine(
      bodyDiv,
      'No program consulted yet. Click "Consult program" first.',
      "is-error"
    );
    return;
  }

  recordHistory(raw);
  const t0 = performance.now();
  try {
    const res = await callWasm("query", {
      program: consultedProgram,
      goal: raw,
      strategy: currentStrategy,
      maxAnswers,
      maxDepth,
    });
    const ms = (performance.now() - t0).toFixed(1);
    const { goalDiv, bodyDiv } = createGoalCard(`?- ${raw}`);

    if (!res.ok) {
      clearActiveSession();
      prependLine(bodyDiv, `error parsing query: ${res.error}`, "is-error");
      return;
    }

    clearActiveSession();

    const hr = document.createElement("hr");
    hr.className = "sep";
    goalDiv.appendChild(hr);

    const metaDiv = document.createElement("div");
    metaDiv.className = "goal-meta";
    const metaText = document.createElement("span");
    metaText.textContent = `parsing query: ok! · ${res.strategy} · ${res.steps} steps · ${ms} ms`;
    metaDiv.appendChild(metaText);
    goalDiv.appendChild(metaDiv);

    const session = {
      rawQuery: raw,
      strategy: currentStrategy,
      maxAnswers,
      maxDepth,
      tab: activeTab,
      answers: res.answers,
      truncated: res.truncated,
      cursor: 0,
      exhausted: false,
      bodyDiv,
      metaDiv,
      nextBtn: null,
      treeResult: res,
    };
    activeSession = session;

    if (activeTab === "derivation") {
      selectedTreeNode = null;
      lastTreeResult = res;
      activeAnswerIndex = res.answers.length > 0 ? 0 : -1;
      nodeInspector.textContent = "Click a node in the tree to inspect its details.";
      renderSvgTree(true);
    }

    if (res.answers.length === 0) {
      session.exhausted = true;
      prependLine(
        bodyDiv,
        res.truncated ? "no solutions found within the exploration limit" : "false",
        res.truncated ? "is-limit" : "is-false"
      );
      return;
    }

    // Show first answer immediately
    stepActiveSession(session);
  } catch (err) {
    clearActiveSession();
    prependSystemMessage(raw, err.message, "is-error");
  }
}

runQueryBtn.addEventListener("click", () => runQueryFromInput(false));

queryInput.addEventListener("keydown", (e) => {
  if (e.key === "Enter") {
    e.preventDefault();
    runQueryFromInput(false);
  } else if (e.key === "ArrowUp") {
    if (queryHistory.length === 0) return;
    e.preventDefault();
    if (historyCursor === -1) historyDraft = queryInput.value;
    if (historyCursor < queryHistory.length - 1) {
      historyCursor++;
      queryInput.value = queryHistory[historyCursor];
    }
  } else if (e.key === "ArrowDown") {
    if (historyCursor === -1) return;
    e.preventDefault();
    if (historyCursor > 0) {
      historyCursor--;
      queryInput.value = queryHistory[historyCursor];
    } else {
      historyCursor = -1;
      queryInput.value = historyDraft;
    }
  }
});

// ============================================================================
// Interactive SLD Derivation Tree (SVG)
// ============================================================================

function annotateTreeTraversal(root, strategy) {
  const nodeMeta = new Map();
  const successOrder = [];
  let visitCounter = 1;

  function recordVisit(node) {
    nodeMeta.set(node, { visitOrder: visitCounter++ });
    if (node.kind === "success") successOrder.push(node);
  }

  if (strategy === "bfs") {
    const queue = [root];
    while (queue.length > 0) {
      const curr = queue.shift();
      recordVisit(curr);
      if (curr.children) {
        for (const child of curr.children) queue.push(child);
      }
    }
  } else {
    function dfs(node) {
      recordVisit(node);
      if (node.children) {
        for (const child of node.children) dfs(child);
      }
    }
    dfs(root);
  }
  return { nodeMeta, successOrder };
}

function findPathToTarget(root, target) {
  const pathNodes = new Set();
  const pathEdges = new Set();
  function dfs(node) {
    if (node === target) {
      pathNodes.add(node);
      return true;
    }
    if (node.children) {
      for (const child of node.children) {
        if (dfs(child)) {
          pathNodes.add(node);
          pathEdges.add(child);
          return true;
        }
      }
    }
    return false;
  }
  if (target) dfs(root);
  return { pathNodes, pathEdges };
}

function truncateText(str, maxLen) {
  if (!str) return "";
  return str.length > maxLen ? str.slice(0, maxLen - 1) + "…" : str;
}

function layoutTree(root) {
  const NODE_H = 42;
  const H_GAP = 22;
  const V_GAP = 56;
  const CHAR_W = 7.4;
  const PAD_X = 24;

  function measure(node) {
    let topText = "";
    let subText = "";
    if (node.kind === "success") {
      topText = "□";
      subText = stripTrailingDot(node.pretty);
    } else if (node.kind === "fail") {
      topText = "✗";
      subText = node.goal;
    } else if (node.kind === "truncated") {
      topText = "…";
      subText = node.goal;
    } else {
      topText = node.goal;
      subText = "";
    }

    const dispTop = truncateText(topText, 30);
    const dispSub = truncateText(subText, 30);
    const longest = Math.max(dispTop.length, dispSub.length, 6);
    const w = Math.max(82, Math.min(260, Math.round(longest * CHAR_W + PAD_X)));
    const children = (node.children || []).map(measure);
    let subtreeW = w;
    if (children.length > 0) {
      const totalChildren =
        children.reduce((acc, c) => acc + c.subtreeW, 0) + H_GAP * (children.length - 1);
      subtreeW = Math.max(w, totalChildren);
    }
    return { node, dispTop, dispSub, w, h: NODE_H, subtreeW, children, x: 0, y: 0 };
  }

  const measured = measure(root);

  function assignCoords(item, leftX, depth) {
    item.x = leftX + item.subtreeW / 2;
    item.y = depth * (NODE_H + V_GAP) + 32;
    if (item.children.length > 0) {
      const totalChildren =
        item.children.reduce((acc, c) => acc + c.subtreeW, 0) +
        H_GAP * (item.children.length - 1);
      let cursor = item.x - totalChildren / 2;
      for (const child of item.children) {
        assignCoords(child, cursor, depth + 1);
        cursor += child.subtreeW + H_GAP;
      }
    }
  }

  assignCoords(measured, 0, 0);

  let minX = Infinity;
  let maxX = -Infinity;
  let minY = Infinity;
  let maxY = -Infinity;
  const items = [];
  const edges = [];

  function collect(item) {
    items.push(item);
    minX = Math.min(minX, item.x - item.w / 2);
    maxX = Math.max(maxX, item.x + item.w / 2);
    minY = Math.min(minY, item.y - item.h / 2);
    maxY = Math.max(maxY, item.y + item.h / 2);
    for (const child of item.children) {
      edges.push({ from: item, to: child });
      collect(child);
    }
  }

  collect(measured);

  const margin = 36;
  return {
    items,
    edges,
    bounds: {
      x: minX - margin,
      y: minY - margin,
      w: Math.max(360, maxX - minX + margin * 2),
      h: Math.max(240, maxY - minY + margin * 2),
    },
  };
}

function applyViewBox() {
  sldSvg.setAttribute("viewBox", `${viewBox.x} ${viewBox.y} ${viewBox.w} ${viewBox.h}`);
}

function renderSvgTree(resetCamera = true) {
  const theme = TREE_THEMES[currentTheme] || TREE_THEMES.default;
  svgStage.style.background = theme.bg;
  sldSvg.innerHTML = "";
  if (!lastTreeResult || !lastTreeResult.ok || !lastTreeResult.tree) return;

  const root = lastTreeResult.tree;
  const stratKey = (lastTreeResult.strategy || "DFS").toLowerCase();
  const { nodeMeta, successOrder } = annotateTreeTraversal(root, stratKey);
  const activeLeaf =
    activeAnswerIndex >= 0 && activeAnswerIndex < successOrder.length
      ? successOrder[activeAnswerIndex]
      : null;
  const { pathNodes, pathEdges } = findPathToTarget(root, activeLeaf);
  const { items, edges, bounds } = layoutTree(root);

  baseBounds = bounds;
  if (resetCamera) {
    viewBox = { ...bounds };
    applyViewBox();
  }

  const NS = "http://www.w3.org/2000/svg";
  const showOrder = showOrderToggle.checked;

  // Edges with circular visit-order badges
  const edgeGroup = document.createElementNS(NS, "g");
  for (const edge of edges) {
    const x1 = edge.from.x;
    const y1 = edge.from.y + edge.from.h / 2;
    const x2 = edge.to.x;
    const y2 = edge.to.y - edge.to.h / 2;
    const onActive = pathEdges.has(edge.to.node);
    const isFail = edge.to.node.kind === "fail";

    const line = document.createElementNS(NS, "line");
    line.setAttribute("x1", x1);
    line.setAttribute("y1", y1);
    line.setAttribute("x2", x2);
    line.setAttribute("y2", y2);
    line.setAttribute("stroke", onActive ? theme.edgeActive : isFail ? theme.edgeFail : theme.edge);
    line.setAttribute("stroke-width", onActive ? "2.4" : "1.5");
    if (isFail && !onActive) line.setAttribute("stroke-dasharray", "4 3");
    edgeGroup.appendChild(line);

    if (showOrder) {
      const meta = nodeMeta.get(edge.to.node);
      if (meta) {
        const mx = (x1 + x2) / 2;
        const my = (y1 + y2) / 2;
        const circle = document.createElementNS(NS, "circle");
        circle.setAttribute("cx", mx);
        circle.setAttribute("cy", my);
        circle.setAttribute("r", "10");
        circle.setAttribute("fill", theme.badgeFill);
        edgeGroup.appendChild(circle);

        const bt = document.createElementNS(NS, "text");
        bt.setAttribute("x", mx);
        bt.setAttribute("y", my + 3.5);
        bt.setAttribute("text-anchor", "middle");
        bt.setAttribute("fill", theme.badgeText);
        bt.setAttribute("font-family", "Inconsolata, monospace");
        bt.setAttribute("font-size", "10.5");
        bt.setAttribute("font-weight", "700");
        bt.textContent = String(meta.visitOrder);
        edgeGroup.appendChild(bt);
      }
    }
  }
  sldSvg.appendChild(edgeGroup);

  // Rectangular derivation nodes
  const nodeGroup = document.createElementNS(NS, "g");
  for (const item of items) {
    const kind = item.node.kind;
    const isSelected = selectedTreeNode === item.node;
    const isOnPath = pathNodes.has(item.node);

    let fill = theme.goalFill;
    let stroke = theme.goalStroke;
    let textColor = theme.goalText;
    if (kind === "success") {
      fill = theme.okFill;
      stroke = theme.okStroke;
      textColor = theme.okText;
    } else if (kind === "fail") {
      fill = theme.failFill;
      stroke = theme.failStroke;
      textColor = theme.failText;
    } else if (kind === "truncated") {
      fill = theme.truncFill;
      stroke = theme.truncStroke;
      textColor = theme.truncText;
    }

    const g = document.createElementNS(NS, "g");
    g.style.cursor = "pointer";
    g.addEventListener("click", (e) => {
      e.stopPropagation();
      selectedTreeNode = item.node;
      updateNodeInspector(item.node, nodeMeta.get(item.node));
      renderSvgTree(false);
    });

    const rect = document.createElementNS(NS, "rect");
    rect.setAttribute("x", item.x - item.w / 2);
    rect.setAttribute("y", item.y - item.h / 2);
    rect.setAttribute("width", item.w);
    rect.setAttribute("height", item.h);
    rect.setAttribute("fill", fill);
    rect.setAttribute("stroke", isSelected ? theme.selectedStroke : stroke);
    rect.setAttribute("stroke-width", isSelected || isOnPath ? "2.5" : "1.5");
    g.appendChild(rect);

    const t1 = document.createElementNS(NS, "text");
    t1.setAttribute("x", item.x);
    t1.setAttribute("y", item.dispSub ? item.y - 3 : item.y + 4.5);
    t1.setAttribute("text-anchor", "middle");
    t1.setAttribute("fill", textColor);
    t1.setAttribute("font-family", "Inconsolata, monospace");
    t1.setAttribute("font-size", "13");
    t1.setAttribute("font-weight", "700");
    t1.textContent = item.dispTop;
    g.appendChild(t1);

    if (item.dispSub) {
      const t2 = document.createElementNS(NS, "text");
      t2.setAttribute("x", item.x);
      t2.setAttribute("y", item.y + 13);
      t2.setAttribute("text-anchor", "middle");
      t2.setAttribute("fill", textColor);
      t2.setAttribute("font-family", "Inconsolata, monospace");
      t2.setAttribute("font-size", "12");
      t2.textContent = item.dispSub;
      g.appendChild(t2);
    }

    nodeGroup.appendChild(g);
  }
  sldSvg.appendChild(nodeGroup);
}

function updateNodeInspector(node, meta) {
  if (!node) {
    nodeInspector.textContent = "Click a node in the tree to inspect its details.";
    return;
  }
  const step = meta ? `[#${meta.visitOrder}] ` : "";
  if (node.kind === "success") {
    nodeInspector.textContent = `${step}Success: ${stripTrailingDot(node.pretty)}`;
  } else if (node.kind === "fail") {
    nodeInspector.textContent = `${step}Failure: no clause unified with ${node.goal}`;
  } else if (node.kind === "truncated") {
    nodeInspector.textContent = `${step}Depth limit reached: ${node.goal}`;
  } else {
    nodeInspector.textContent = `${step}Goal: ${node.goal}`;
  }
}

// Pan & Zoom
svgStage.addEventListener("mousedown", (e) => {
  isDragging = true;
  dragStart = { clientX: e.clientX, clientY: e.clientY, vx: viewBox.x, vy: viewBox.y };
});
window.addEventListener("mousemove", (e) => {
  if (!isDragging) return;
  const rect = sldSvg.getBoundingClientRect();
  if (!rect.width || !rect.height) return;
  viewBox.x = dragStart.vx - ((e.clientX - dragStart.clientX) / rect.width) * viewBox.w;
  viewBox.y = dragStart.vy - ((e.clientY - dragStart.clientY) / rect.height) * viewBox.h;
  applyViewBox();
});
window.addEventListener("mouseup", () => {
  isDragging = false;
});
svgStage.addEventListener(
  "wheel",
  (e) => {
    e.preventDefault();
    zoomBy(e.deltaY > 0 ? 1.12 : 0.89);
  },
  { passive: false }
);

function zoomBy(factor) {
  const cx = viewBox.x + viewBox.w / 2;
  const cy = viewBox.y + viewBox.h / 2;
  viewBox.w = Math.max(180, Math.min(4000, viewBox.w * factor));
  viewBox.h = Math.max(120, Math.min(3000, viewBox.h * factor));
  viewBox.x = cx - viewBox.w / 2;
  viewBox.y = cy - viewBox.h / 2;
  applyViewBox();
}

zoomInBtn.addEventListener("click", () => zoomBy(0.82));
zoomOutBtn.addEventListener("click", () => zoomBy(1.22));
zoomFitBtn.addEventListener("click", () => {
  viewBox = { ...baseBounds };
  applyViewBox();
});
showOrderToggle.addEventListener("change", () => renderSvgTree(false));

// ============================================================================
// Initial Load (shared URL fragment or default example)
// ============================================================================

renderExamplesModal();

const shared = decodeSharePayload(window.location.hash);
if (shared && typeof shared.p === "string") {
  programEditor.value = shared.p;
  queryInput.value = typeof shared.q === "string" ? shared.q : "";
  shareTitleInput.value = typeof shared.t === "string" ? shared.t : "";
  if (shared.s === "bfs" || shared.s === "dfs") {
    currentStrategy = shared.s;
    stratBtns.forEach((b) => b.classList.toggle("active", b.dataset.strategy === currentStrategy));
  }
  syncLineNumbers();
  updateProgramStateUI("", "not consulted");
  fetchExampleEntries();
} else {
  // Show fallback immediately while fetching ./examples/index.json from CI/Pages
  loadExampleEntry(exampleEntries[0]);
  fetchExampleEntries().then(async (loaded) => {
    if (!loaded || userEditedEditor) return;
    const preferred =
      exampleEntries.find((e) => e.file === "peano.pl") || exampleEntries[0];
    await loadExampleEntry(preferred, { autoConsult: wasmReady });
  });
}
