const EXAMPLES = {
  peano: {
    file: "peano.pl",
    code: `% Aritmética de Peano (ideal para comparar DFS vs BFS)

peano(z).
peano(s(N)) :-
  peano(N).

add(z, Y, Y).
add(s(X), Y, s(Z)) :-
  add(X, Y, Z).`,
    queries: [
      "add(s(z), s(s(z)), R).",
      "peano(N).",
      "add(X, Y, s(s(z))).",
    ],
  },
  familia: {
    file: "familia.pl",
    code: `hombre(juan).
hombre(jose).
hombre(pedro).

mujer(maria).
mujer(ana).

progenitor(juan, jose).
progenitor(maria, jose).
progenitor(maria, ana).
progenitor(pedro, juan).

esMadre(X) :- mujer(X), progenitor(X, _).
esPadre(X) :- hombre(X), progenitor(X, _).
hijoDe(X, Y) :- progenitor(Y, X).
abueloDe(X, Y) :- hombre(X), progenitor(X, Z), progenitor(Z, Y).

ancestro(X, X).
ancestro(X, Y) :- progenitor(X, Z), ancestro(Z, Y).`,
    queries: [
      "abueloDe(X, jose).",
      "esMadre(X).",
      "ancestro(pedro, Quien).",
    ],
  },
  listas: {
    file: "listas.pl",
    code: `% Predicados puros sobre listas

member(X, [X | _]).
member(X, [_ | T]) :-
  member(X, T).

append([], Ys, Ys).
append([X | Xs], Ys, [X | Zs]) :-
  append(Xs, Ys, Zs).`,
    queries: [
      "append([1, 2], [3, 4], R).",
      "append(A, B, [a, b, c]).",
      "member(X, [uno, dos, tres]).",
    ],
  },
  readme: {
    file: "README.pl",
    code: `% Hechos descriptivos de HProlog

question(hell_yeah).
made_by(jotaBello, hprolog).

written_in(hprolog, pure_haskell).
purpose(hprolog, declarative_programming_course).

faq(is_this_haskell, hell_yeah).
faq(search_strategies, [dfs, bfs]).
faq(supports_occurs_check, yes).
faq(cuts_or_side_effects, none_pure_sld_only).
faq(why_haskell, lazy_evaluation_gives_infinite_sld_trees_for_free).`,
    queries: [
      "faq(Tema, Respuesta).",
      "written_in(hprolog, Que).",
    ],
  },
};

// DOM references
const statusDot = document.getElementById("status-dot");
const statusText = document.getElementById("status-text");
const exampleSelect = document.getElementById("example-select");
const programEditor = document.getElementById("program-editor");
const lineGutter = document.getElementById("line-gutter");
const editorFileLabel = document.getElementById("editor-file-label");
const clauseCountLabel = document.getElementById("clause-count-label");
const resetExampleBtn = document.getElementById("reset-example-btn");

const goalInput = document.getElementById("goal-input");
const runQueryBtn = document.getElementById("run-query-btn");
const stratButtons = document.querySelectorAll(".seg-btn[data-strategy]");
const suggestedQueries = document.getElementById("suggested-queries");
const maxAnswersInput = document.getElementById("max-answers");
const maxDepthInput = document.getElementById("max-depth");

const answersStats = document.getElementById("answers-stats");
const answersList = document.getElementById("answers-list");
const nextAnswerBtn = document.getElementById("next-answer-btn");
const showAllBtn = document.getElementById("show-all-btn");

const sldSvg = document.getElementById("sld-svg");
const svgStage = document.getElementById("svg-stage");
const showOrderToggle = document.getElementById("show-order-toggle");
const zoomInBtn = document.getElementById("zoom-in-btn");
const zoomOutBtn = document.getElementById("zoom-out-btn");
const zoomFitBtn = document.getElementById("zoom-fit-btn");
const nodeInspectorText = document.getElementById("node-inspector-text");

const unifyInput = document.getElementById("unify-input");
const runUnifyBtn = document.getElementById("run-unify-btn");
const unifyResult = document.getElementById("unify-result");

const astInput = document.getElementById("ast-input");
const runAstBtn = document.getElementById("run-ast-btn");
const astResult = document.getElementById("ast-result");

const helpBtn = document.getElementById("help-btn");
const helpDialog = document.getElementById("help-dialog");
const closeHelpBtn = document.getElementById("close-help-btn");

// State
let wasmReady = false;
let currentStrategy = "dfs";
let lastQueryResult = null;
let shownAnswerCount = 0;
let activeAnswerIndex = 0;
let selectedTreeNode = null;

// SVG pan/zoom state
let viewBox = { x: 0, y: 0, w: 800, h: 460 };
let baseBounds = { x: 0, y: 0, w: 800, h: 460 };
let isDragging = false;
let dragStart = { clientX: 0, clientY: 0, vx: 0, vy: 0 };

// Worker RPC
const worker = new Worker("./worker.js", { type: "module" });
let nextRpcId = 1;
const pendingRpc = new Map();

worker.onmessage = (event) => {
  const msg = event.data;
  if (msg.type === "status") {
    statusText.textContent = msg.status === "ready" ? "Listo (WASM)" : msg.message;
    statusDot.className = "status-dot " + (msg.status === "ready" ? "ready" : msg.status === "error" ? "error" : "");
    wasmReady = msg.status === "ready";
    runQueryBtn.disabled = !wasmReady;
    runUnifyBtn.disabled = !wasmReady;
    runAstBtn.disabled = !wasmReady;
    if (wasmReady && !lastQueryResult) {
      executeQuery();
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

// Editor gutter & keyboard ergonomics
function syncLineNumbers() {
  const lines = programEditor.value.split("\n").length;
  let out = "";
  for (let i = 1; i <= lines; i++) {
    out += i + (i < lines ? "\n" : "");
  }
  lineGutter.textContent = out;
  lineGutter.scrollTop = programEditor.scrollTop;
}

programEditor.addEventListener("input", syncLineNumbers);
programEditor.addEventListener("scroll", () => {
  lineGutter.scrollTop = programEditor.scrollTop;
});
programEditor.addEventListener("keydown", (e) => {
  if (e.key === "Tab") {
    e.preventDefault();
    const start = programEditor.selectionStart;
    const end = programEditor.selectionEnd;
    programEditor.setRangeText("  ", start, end, "end");
    syncLineNumbers();
  } else if ((e.ctrlKey || e.metaKey) && e.key === "Enter" && wasmReady) {
    e.preventDefault();
    executeQuery();
  }
});

// Examples
function loadExample(key, runImmediately = false) {
  const ex = EXAMPLES[key] || EXAMPLES.peano;
  editorFileLabel.textContent = ex.file;
  programEditor.value = ex.code;
  syncLineNumbers();
  goalInput.value = ex.queries[0];
  clauseCountLabel.textContent = "Editable";

  suggestedQueries.innerHTML = "";
  for (const q of ex.queries) {
    const btn = document.createElement("button");
    btn.type = "button";
    btn.className = "chip";
    btn.textContent = q;
    btn.onclick = () => {
      goalInput.value = q;
      if (wasmReady) executeQuery();
    };
    suggestedQueries.appendChild(btn);
  }
  if (runImmediately && wasmReady) {
    executeQuery();
  }
}

exampleSelect.addEventListener("change", () => loadExample(exampleSelect.value, true));
resetExampleBtn.addEventListener("click", () => loadExample(exampleSelect.value, true));

// Tabs
document.querySelectorAll(".tab-btn").forEach((btn) => {
  btn.addEventListener("click", () => {
    document.querySelectorAll(".tab-btn").forEach((b) => b.classList.remove("active"));
    document.querySelectorAll(".lab-pane").forEach((p) => p.classList.remove("active"));
    btn.classList.add("active");
    document.getElementById("pane-" + btn.dataset.tab).classList.add("active");
  });
});

// Strategy Switch
stratButtons.forEach((btn) => {
  btn.addEventListener("click", () => {
    currentStrategy = btn.dataset.strategy;
    stratButtons.forEach((b) => b.classList.toggle("active", b === btn));
    if (wasmReady) executeQuery();
  });
});

// Help dialog
helpBtn.addEventListener("click", () => helpDialog.showModal());
closeHelpBtn.addEventListener("click", () => helpDialog.close());
helpDialog.addEventListener("click", (e) => {
  if (e.target === helpDialog) helpDialog.close();
});

// Compute DFS/BFS visit order & map answers to Success nodes
function annotateTreeTraversal(root, strategy) {
  const nodeMeta = new Map();
  const successOrder = [];
  let visitCounter = 1;

  function recordVisit(node) {
    nodeMeta.set(node, { visitOrder: visitCounter++ });
    if (node.kind === "success") {
      successOrder.push(node);
    }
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

// Tidy SVG Tree Layout
function truncateText(str, maxLen) {
  if (!str) return "";
  return str.length > maxLen ? str.slice(0, maxLen - 1) + "…" : str;
}

function nodeLabel(node) {
  if (node.kind === "success") return "✓ " + node.pretty;
  if (node.kind === "fail") return "✗ " + node.goal;
  if (node.kind === "truncated") return "… " + node.goal;
  return "?- " + node.goal;
}

function layoutTree(root) {
  const NODE_H = 34;
  const H_GAP = 22;
  const V_GAP = 54;
  const CHAR_W = 7.4;
  const PAD_X = 22;

  function measure(node) {
    const raw = nodeLabel(node);
    const display = truncateText(raw, 34);
    const w = Math.max(92, Math.min(280, Math.round(display.length * CHAR_W + PAD_X)));
    const children = (node.children || []).map(measure);
    let subtreeW = w;
    if (children.length > 0) {
      const totalChildren =
        children.reduce((acc, c) => acc + c.subtreeW, 0) +
        H_GAP * (children.length - 1);
      subtreeW = Math.max(w, totalChildren);
    }
    return { node, display, raw, w, h: NODE_H, subtreeW, children, x: 0, y: 0 };
  }

  const measured = measure(root);

  function assignCoords(item, leftX, depth) {
    item.x = leftX + item.subtreeW / 2;
    item.y = depth * (NODE_H + V_GAP) + 28;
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
  const bounds = {
    x: minX - margin,
    y: minY - margin,
    w: Math.max(360, maxX - minX + margin * 2),
    h: Math.max(240, maxY - minY + margin * 2),
  };

  return { items, edges, bounds };
}

function applyViewBox() {
  sldSvg.setAttribute("viewBox", `${viewBox.x} ${viewBox.y} ${viewBox.w} ${viewBox.h}`);
}

function fitTreeView() {
  viewBox = { ...baseBounds };
  applyViewBox();
}

function renderSvgTree(resetCamera = true) {
  sldSvg.innerHTML = "";
  if (!lastQueryResult || !lastQueryResult.ok || !lastQueryResult.tree) {
    return;
  }

  const root = lastQueryResult.tree;
  const stratKey = (lastQueryResult.strategy || "DFS").toLowerCase();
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

  // Draw edges first
  const edgeGroup = document.createElementNS(NS, "g");
  for (const edge of edges) {
    const x1 = edge.from.x;
    const y1 = edge.from.y + edge.from.h / 2;
    const x2 = edge.to.x;
    const y2 = edge.to.y - edge.to.h / 2;
    const midY = (y1 + y2) / 2;

    const path = document.createElementNS(NS, "path");
    path.setAttribute("d", `M ${x1} ${y1} C ${x1} ${midY}, ${x2} ${midY}, ${x2} ${y2}`);
    path.setAttribute("fill", "none");

    const onActivePath = pathEdges.has(edge.to.node);
    const isFail = edge.to.node.kind === "fail";
    path.setAttribute("stroke", onActivePath ? "#1d4ed8" : isFail ? "#fca5a5" : "#94a3b8");
    path.setAttribute("stroke-width", onActivePath ? "2.4" : "1.4");
    if (isFail && !onActivePath) {
      path.setAttribute("stroke-dasharray", "4 3");
    }
    edgeGroup.appendChild(path);
  }
  sldSvg.appendChild(edgeGroup);

  // Draw nodes
  const nodeGroup = document.createElementNS(NS, "g");
  const showOrder = showOrderToggle.checked;

  for (const item of items) {
    const kind = item.node.kind;
    const isSelected = selectedTreeNode === item.node;
    const isOnPath = pathNodes.has(item.node);

    const g = document.createElementNS(NS, "g");
    g.style.cursor = "pointer";
    g.addEventListener("click", (e) => {
      e.stopPropagation();
      selectedTreeNode = item.node;
      updateNodeInspector(item.node, nodeMeta.get(item.node));
      renderSvgTree(false);
    });

    let fill = "#ffffff";
    let stroke = "#1d4ed8";
    let textColor = "#0f172a";
    let strokeDash = "";

    if (kind === "success") {
      fill = "#ecfdf5";
      stroke = "#15803d";
      textColor = "#15803d";
    } else if (kind === "fail") {
      fill = "#fef2f2";
      stroke = "#b91c1c";
      textColor = "#b91c1c";
      strokeDash = "4 2";
    } else if (kind === "truncated") {
      fill = "#fffbeb";
      stroke = "#b45309";
      textColor = "#b45309";
      strokeDash = "3 2";
    }

    const rect = document.createElementNS(NS, "rect");
    rect.setAttribute("x", item.x - item.w / 2);
    rect.setAttribute("y", item.y - item.h / 2);
    rect.setAttribute("width", item.w);
    rect.setAttribute("height", item.h);
    rect.setAttribute("rx", "6");
    rect.setAttribute("fill", fill);
    rect.setAttribute("stroke", isSelected ? "#0f172a" : stroke);
    rect.setAttribute("stroke-width", isSelected || isOnPath ? "2.3" : "1.3");
    if (strokeDash) rect.setAttribute("stroke-dasharray", strokeDash);
    g.appendChild(rect);

    const text = document.createElementNS(NS, "text");
    text.setAttribute("x", item.x);
    text.setAttribute("y", item.y + 4.5);
    text.setAttribute("text-anchor", "middle");
    text.setAttribute("fill", textColor);
    text.setAttribute("font-family", "IBM Plex Mono, monospace");
    text.setAttribute("font-size", "12");
    text.setAttribute("font-weight", kind === "success" || isOnPath ? "600" : "500");
    text.textContent = item.display;
    g.appendChild(text);

    if (showOrder) {
      const meta = nodeMeta.get(item.node);
      if (meta) {
        const badgeW = String(meta.visitOrder).length * 7 + 12;
        const bx = item.x - item.w / 2 - 4;
        const by = item.y - item.h / 2 - 9;
        const badge = document.createElementNS(NS, "rect");
        badge.setAttribute("x", bx);
        badge.setAttribute("y", by);
        badge.setAttribute("width", badgeW);
        badge.setAttribute("height", 16);
        badge.setAttribute("rx", "4");
        badge.setAttribute("fill", isOnPath ? "#1d4ed8" : "#334155");
        g.appendChild(badge);

        const bText = document.createElementNS(NS, "text");
        bText.setAttribute("x", bx + badgeW / 2);
        bText.setAttribute("y", by + 11.5);
        bText.setAttribute("text-anchor", "middle");
        bText.setAttribute("fill", "#ffffff");
        bText.setAttribute("font-family", "IBM Plex Mono, monospace");
        bText.setAttribute("font-size", "10");
        bText.setAttribute("font-weight", "600");
        bText.textContent = `#${meta.visitOrder}`;
        g.appendChild(bText);
      }
    }

    nodeGroup.appendChild(g);
  }
  sldSvg.appendChild(nodeGroup);
}

function updateNodeInspector(node, meta) {
  if (!node) {
    nodeInspectorText.textContent = "Haz clic en un nodo del árbol para ver su detalle completo.";
    return;
  }
  const orderStr = meta ? `<span class="stat-tag">Paso #${meta.visitOrder}</span> ` : "";
  if (node.kind === "success") {
    nodeInspectorText.innerHTML = `${orderStr}<strong>Éxito:</strong> <code>${escapeHtml(node.pretty)}</code>`;
  } else if (node.kind === "fail") {
    nodeInspectorText.innerHTML = `${orderStr}<strong>Fallo:</strong> ninguna cláusula unificó con <code>${escapeHtml(node.goal)}</code>`;
  } else if (node.kind === "truncated") {
    nodeInspectorText.innerHTML = `${orderStr}<strong>Límite de profundidad:</strong> <code>${escapeHtml(node.goal)}</code>`;
  } else {
    nodeInspectorText.innerHTML = `${orderStr}<strong>Meta pendiente:</strong> <code>${escapeHtml(node.goal)}</code>`;
  }
}

// SVG Pan & Zoom
svgStage.addEventListener("mousedown", (e) => {
  isDragging = true;
  dragStart = { clientX: e.clientX, clientY: e.clientY, vx: viewBox.x, vy: viewBox.y };
});
window.addEventListener("mousemove", (e) => {
  if (!isDragging) return;
  const rect = sldSvg.getBoundingClientRect();
  if (!rect.width || !rect.height) return;
  const dx = ((e.clientX - dragStart.clientX) / rect.width) * viewBox.w;
  const dy = ((e.clientY - dragStart.clientY) / rect.height) * viewBox.h;
  viewBox.x = dragStart.vx - dx;
  viewBox.y = dragStart.vy - dy;
  applyViewBox();
});
window.addEventListener("mouseup", () => {
  isDragging = false;
});
svgStage.addEventListener(
  "wheel",
  (e) => {
    e.preventDefault();
    const factor = e.deltaY > 0 ? 1.12 : 0.89;
    zoomBy(factor);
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
zoomFitBtn.addEventListener("click", fitTreeView);
showOrderToggle.addEventListener("change", () => renderSvgTree(false));

// Answers rendering
function renderAnswers() {
  answersList.innerHTML = "";
  if (!lastQueryResult) return;

  if (!lastQueryResult.ok) {
    const errDiv = document.createElement("div");
    errDiv.className = "answer-error";
    errDiv.textContent = lastQueryResult.error;
    answersList.appendChild(errDiv);
    nextAnswerBtn.style.display = "none";
    showAllBtn.style.display = "none";
    return;
  }

  const answers = lastQueryResult.answers;
  if (answers.length === 0) {
    const falseDiv = document.createElement("div");
    falseDiv.className = "answer-false";
    falseDiv.textContent = lastQueryResult.truncated
      ? "Sin soluciones dentro del límite de exploración."
      : "false.";
    answersList.appendChild(falseDiv);
    nextAnswerBtn.style.display = "none";
    showAllBtn.style.display = "none";
    return;
  }

  const slice = answers.slice(0, shownAnswerCount);
  slice.forEach((ans, idx) => {
    const btn = document.createElement("button");
    btn.type = "button";
    btn.className = "answer-item" + (idx === activeAnswerIndex ? " active" : "");
    btn.innerHTML = `<span class="answer-idx">#${idx + 1}</span><span>${escapeHtml(ans.pretty)}</span>`;
    btn.title = "Resaltar este camino en el árbol SLD";
    btn.onclick = () => {
      activeAnswerIndex = idx;
      renderAnswers();
      renderSvgTree(false);
    };
    answersList.appendChild(btn);
  });

  if (shownAnswerCount < answers.length) {
    nextAnswerBtn.style.display = "inline-block";
    showAllBtn.style.display = "inline-block";
    nextAnswerBtn.textContent = `Siguiente (;) (${shownAnswerCount}/${answers.length})`;
  } else {
    nextAnswerBtn.style.display = "none";
    showAllBtn.style.display = "none";
  }
}

async function executeQuery() {
  answersStats.textContent = "Resolviendo consulta...";
  const t0 = performance.now();
  try {
    const res = await callWasm("query", {
      program: programEditor.value,
      goal: goalInput.value,
      strategy: currentStrategy,
      maxAnswers: parseInt(maxAnswersInput.value, 10) || 10,
      maxDepth: parseInt(maxDepthInput.value, 10) || 6,
    });
    const ms = (performance.now() - t0).toFixed(1);
    lastQueryResult = res;
    selectedTreeNode = null;

    if (!res.ok) {
      answersStats.textContent = "Error de sintaxis";
      sldSvg.innerHTML = "";
      updateNodeInspector(null, null);
      renderAnswers();
      return;
    }

    clauseCountLabel.textContent = `${res.clauseCount} cláusulas`;
    shownAnswerCount = Math.min(1, res.answers.length);
    activeAnswerIndex = res.answers.length > 0 ? 0 : -1;

    answersStats.innerHTML =
      `<span>Estrategia <span class="stat-tag">${res.strategy}</span></span>` +
      `<span>Pasos <span class="stat-tag">${res.steps}</span></span>` +
      `<span>Tiempo <span class="stat-tag">${ms} ms</span></span>` +
      (res.truncated ? `<span>(límite alcanzado)</span>` : "");

    renderAnswers();
    renderSvgTree(true);
    updateNodeInspector(null, null);
  } catch (err) {
    answersStats.textContent = "Error de ejecución";
    answersList.innerHTML = `<div class="answer-error">${escapeHtml(err.message)}</div>`;
  }
}

runQueryBtn.addEventListener("click", executeQuery);
goalInput.addEventListener("keydown", (e) => {
  if (e.key === "Enter" && wasmReady) executeQuery();
});
nextAnswerBtn.addEventListener("click", () => {
  if (!lastQueryResult || !lastQueryResult.ok) return;
  if (shownAnswerCount < lastQueryResult.answers.length) {
    activeAnswerIndex = shownAnswerCount;
    shownAnswerCount++;
    renderAnswers();
    renderSvgTree(false);
  }
});
showAllBtn.addEventListener("click", () => {
  if (!lastQueryResult || !lastQueryResult.ok) return;
  shownAnswerCount = lastQueryResult.answers.length;
  activeAnswerIndex = shownAnswerCount - 1;
  renderAnswers();
  renderSvgTree(false);
});

// Unify Lab
async function executeUnify() {
  try {
    const res = await callWasm("unify", { equations: unifyInput.value });
    if (!res.ok) {
      unifyResult.innerHTML = `<div class="answer-error">${escapeHtml(res.error)}</div>`;
      return;
    }
    if (!res.unified) {
      unifyResult.innerHTML = `
        <div class="result-banner fail">
          <strong>Unificación fallida.</strong> Los términos son incompatibles o fueron rechazados por <em>occurs check</em> (término cíclico).
        </div>`;
      return;
    }
    if (res.bindings.length === 0) {
      unifyResult.innerHTML = `
        <div class="result-banner success">
          <strong>Unificación trivial (true).</strong> Ambos términos ya son idénticos sin nuevas sustituciones.
        </div>`;
      return;
    }
    const rows = res.bindings
      .map((b) => `<tr><td>${escapeHtml(b.var)}</td><td>${escapeHtml(b.value)}</td></tr>`)
      .join("");
    unifyResult.innerHTML = `
      <div class="result-banner success" style="margin-bottom:12px;">
        <strong>MGU encontrado:</strong> <code>${escapeHtml(res.pretty)}</code>
      </div>
      <table class="binding-table">
        <thead><tr><th>Variable</th><th>Sustitución</th></tr></thead>
        <tbody>${rows}</tbody>
      </table>`;
  } catch (err) {
    unifyResult.innerHTML = `<div class="answer-error">${escapeHtml(err.message)}</div>`;
  }
}

runUnifyBtn.addEventListener("click", executeUnify);
unifyInput.addEventListener("keydown", (e) => {
  if (e.key === "Enter" && wasmReady) executeUnify();
});
document.querySelectorAll(".unify-preset").forEach((btn) => {
  btn.addEventListener("click", () => {
    unifyInput.value = btn.dataset.eq;
    if (wasmReady) executeUnify();
  });
});

// AST Inspector
function renderAstNodeHtml(node) {
  if (node.kind === "var") {
    return `<li><span class="ast-pill var">Var "${escapeHtml(node.name)}"</span></li>`;
  }
  const isCons = node.name === "." && node.args.length === 2;
  const cls = isCons ? "ast-pill cons" : "ast-pill";
  const label = `Struct "${escapeHtml(node.name)}"` + (node.args.length === 0 ? " []" : "");
  const childrenHtml =
    node.args.length > 0
      ? `<ul>${node.args.map(renderAstNodeHtml).join("")}</ul>`
      : "";
  return `<li><span class="${cls}">${label}</span>${childrenHtml}</li>`;
}

async function executeAst() {
  try {
    const res = await callWasm("ast", { term: astInput.value });
    if (!res.ok) {
      astResult.innerHTML = `<div class="answer-error">${escapeHtml(res.error)}</div>`;
      return;
    }
    astResult.innerHTML = `
      <div class="ast-grid">
        <div class="ast-panel">
          <h3>Árbol estructural del término</h3>
          <div class="ast-tree"><ul>${renderAstNodeHtml(res.ast)}</ul></div>
        </div>
        <div class="ast-panel">
          <h3>Representación textual</h3>
          <pre class="ast-code"><strong>Prolog :</strong> ${escapeHtml(res.prolog)}\n\n<strong>Haskell:</strong> ${escapeHtml(res.haskell)}</pre>
        </div>
      </div>`;
  } catch (err) {
    astResult.innerHTML = `<div class="answer-error">${escapeHtml(err.message)}</div>`;
  }
}

runAstBtn.addEventListener("click", executeAst);
astInput.addEventListener("keydown", (e) => {
  if (e.key === "Enter" && wasmReady) executeAst();
});
document.querySelectorAll(".ast-preset").forEach((btn) => {
  btn.addEventListener("click", () => {
    astInput.value = btn.dataset.term;
    if (wasmReady) executeAst();
  });
});

function escapeHtml(str) {
  return String(str)
    .replaceAll("&", "&amp;")
    .replaceAll("<", "&lt;")
    .replaceAll(">", "&gt;")
    .replaceAll('"', "&quot;");
}

// Initial load
loadExample("peano", false);
