// ============================================================================
// HProlog Web UI — Thin client over the real Haskell WASM REPL worker
// ============================================================================

const EXAMPLE_STRATEGY = {
  "cruzar_rio.pl": "BFS",
};

const CANCELLED = Symbol("cancelled");

const KIND_CLASS = {
  plain: "term-plain",
  info: "term-info",
  true: "term-true",
  false: "term-false",
  answer: "term-answer",
  limit: "term-limit",
  error: "term-error",
  tree: "term-tree",
  listing: "term-tree",
};

(() => {
  const outputEl = document.getElementById("terminal-output");
  const formEl = document.getElementById("terminal-form");
  const inputEl = document.getElementById("terminal-input");
  const promptEl = document.getElementById("prompt-tag");
  const btnRun = document.getElementById("btn-run");
  const btnNext = document.getElementById("btn-next");
  const btnStop = document.getElementById("btn-stop");
  const btnClear = document.getElementById("btn-clear");
  const btnResetKb = document.getElementById("btn-reset-kb");
  const kbEditor = document.getElementById("kb-editor");
  const kbStatus = document.getElementById("kb-status");
  const versionEl = document.getElementById("project-version");
  const tabsEl = document.getElementById("example-tabs");
  const strategyBtns = Array.from(document.querySelectorAll(".strategy-btn"));
  const themeToggleBtn = document.getElementById("theme-toggle");
  const themeIconSun = document.getElementById("theme-icon-sun");
  const themeIconMoon = document.getElementById("theme-icon-moon");
  const themeLabelEl = document.getElementById("theme-label");

  const i18n = window.HPrologI18n;
  const t = (key, params) => i18n.t(key, params);

  // =========================================================================
  // Theme controller (system preference on load; no localStorage)
  // =========================================================================

  function getCurrentTheme() {
    return document.documentElement.getAttribute("data-theme") === "dark"
      ? "dark"
      : "light";
  }

  function applyTheme(theme) {
    const isDark = theme === "dark";
    document.documentElement.setAttribute("data-theme", isDark ? "dark" : "light");
    if (themeToggleBtn) {
      themeToggleBtn.setAttribute("aria-pressed", String(isDark));
      themeToggleBtn.setAttribute(
        "aria-label",
        t(isDark ? "theme.toLightAria" : "theme.toDarkAria")
      );
    }
    if (themeIconSun) themeIconSun.toggleAttribute("hidden", !isDark);
    if (themeIconMoon) themeIconMoon.toggleAttribute("hidden", isDark);
    if (themeLabelEl) {
      themeLabelEl.textContent = t(isDark ? "theme.light" : "theme.dark");
    }
  }

  applyTheme(getCurrentTheme());

  if (themeToggleBtn) {
    themeToggleBtn.addEventListener("click", () => {
      applyTheme(getCurrentTheme() === "dark" ? "light" : "dark");
    });
  }

  let worker = null;
  let nextRpcId = 1;
  const pendingRpc = new Map();

  let wasmReady = false;
  let isBusy = false;
  let waitingForMore = false;
  let currentPrompt = " ?- ";
  let strategy = "DFS";
  let showStrategy = false;
  let lastKbError = null;
  let lastKbStatus = { kind: "key", key: "status.loading", state: "loading" };
  let fatalErrorShown = false;

  // Replay buffers used solely to restore session state after Stop terminates the worker.
  let replayAsserts = [];

  const examples = new Map();
  let currentExample = null;
  let editorDirty = false;
  let debounceTimer = null;

  const cmdHistory = [];
  let historyIdx = -1;

  // =========================================================================
  // Terminal rendering helpers
  // =========================================================================

  function scrollTerminal() {
    outputEl.scrollTop = outputEl.scrollHeight;
  }

  function appendLine(className, text) {
    const div = document.createElement("div");
    div.className = `term-entry ${className}`;
    div.textContent = text;
    outputEl.appendChild(div);
    scrollTerminal();
  }

  function appendPromptEcho(cmd) {
    const div = document.createElement("div");
    div.className = "term-entry";
    const p = document.createElement("span");
    p.className = "term-prompt";
    p.textContent = currentPrompt;
    const c = document.createElement("span");
    c.className = "term-cmd";
    c.textContent = cmd;
    div.appendChild(p);
    div.appendChild(c);
    outputEl.appendChild(div);
    scrollTerminal();
  }

  function renderItems(items) {
    if (!Array.isArray(items)) return;
    for (const item of items) {
      appendLine(KIND_CLASS[item.kind] || "term-plain", item.text);
    }
  }

  function setKbStatus(text, state = "") {
    kbStatus.textContent = text;
    kbStatus.classList.toggle("is-error", state === "error");
    kbStatus.classList.toggle("is-loading", state === "loading");
  }

  function setKbStatusKey(key, state = "") {
    lastKbStatus = { kind: "key", key, state };
    setKbStatus(t(key), state);
  }

  function setKbStatusClauses(count, asserted) {
    lastKbStatus = { kind: "clauses", count, asserted };
    setKbStatus(t("status.clauses", { count, asserted }));
  }

  function setKbStatusError(errorText) {
    lastKbStatus = { kind: "error", text: errorText };
    setKbStatus(errorText, "error");
  }

  function renderKbStatus() {
    if (lastKbStatus.kind === "key") {
      setKbStatus(t(lastKbStatus.key), lastKbStatus.state);
    } else if (lastKbStatus.kind === "clauses") {
      setKbStatus(t("status.clauses", { count: lastKbStatus.count, asserted: lastKbStatus.asserted }));
    } else if (lastKbStatus.kind === "error") {
      setKbStatus(lastKbStatus.text, "error");
    }
  }

  i18n.onChange(() => {
    renderKbStatus();
    applyTheme(getCurrentTheme());
  });

  function syncControls() {
    btnRun.disabled = !wasmReady || isBusy;
    btnNext.disabled = !wasmReady || isBusy || !waitingForMore;
    btnStop.disabled = !isBusy;
    btnResetKb.disabled = !currentExample;
  }

  function applyState(res, { preserveReplay = false } = {}) {
    if (!res) return;
    if (typeof res.version === "string" && versionEl) {
      versionEl.textContent = res.version;
    }
    if (!preserveReplay && typeof res.prompt === "string") {
      currentPrompt = res.prompt;
      promptEl.textContent = currentPrompt;
    }
    if (!preserveReplay && typeof res.strategy === "string") {
      strategy = res.strategy;
      strategyBtns.forEach((btn) => {
        btn.setAttribute("aria-pressed", btn.dataset.strategy === strategy ? "true" : "false");
      });
    }
    if (!preserveReplay && typeof res.showStrategy === "boolean") {
      showStrategy = res.showStrategy;
    }
    if (typeof res.waitingForMore === "boolean") {
      waitingForMore = res.waitingForMore;
    }
    if (res.clear) {
      outputEl.innerHTML = "";
    }
    if (!preserveReplay && res.assertedCount === 0) {
      replayAsserts = [];
    }
    if (res.ok === false && res.error) {
      lastKbError = res.error;
      setKbStatusError(res.error);
    } else if (typeof res.clauseCount === "number") {
      lastKbError = null;
      setKbStatusClauses(res.clauseCount, res.assertedCount || 0);
    }
    syncControls();
  }

  // =========================================================================
  // Worker lifecycle & RPC
  // =========================================================================

  function rejectAllPending(reason) {
    for (const [, entry] of pendingRpc) {
      entry.reject(reason);
    }
    pendingRpc.clear();
  }

  function showFatalError(message) {
    wasmReady = false;
    isBusy = false;
    waitingForMore = false;
    setKbStatusKey("status.unavailable", "error");
    syncControls();
    if (!fatalErrorShown) {
      fatalErrorShown = true;
      appendLine("term-error", message);
    }
  }

  function callWorker(action, payload = {}, { trackBusy = true } = {}) {
    if (!worker) {
      return Promise.reject(new Error(t("msg.workerNotInit")));
    }
    return new Promise((resolve, reject) => {
      const id = nextRpcId++;
      pendingRpc.set(id, { resolve, reject });
      if (trackBusy) {
        isBusy = true;
        syncControls();
      }
      worker.postMessage({ id, action, payload });
    }).finally(() => {
      if (trackBusy && pendingRpc.size === 0) {
        isBusy = false;
        syncControls();
      }
    });
  }

  function startWorker({ isRestart = false } = {}) {
    wasmReady = false;
    isBusy = false;
    waitingForMore = false;
    setKbStatusKey(isRestart ? "status.restarting" : "status.loading", "loading");
    syncControls();

    const w = new Worker("./worker.js", { type: "module" });
    worker = w;

    w.onerror = (event) => {
      if (worker !== w) return;
      rejectAllPending(new Error(event.message || t("msg.workerFailed")));
      showFatalError(event.message || t("msg.workerFailed"));
    };

    w.onmessageerror = () => {
      if (worker !== w) return;
      rejectAllPending(new Error(t("msg.workerCommError")));
      showFatalError(t("msg.workerCommError"));
    };

    w.onmessage = async (event) => {
      if (worker !== w) return;
      const msg = event.data;

      if (msg.type === "status") {
        if (msg.status === "loading") {
          setKbStatusKey(isRestart ? "status.restarting" : "status.loading", "loading");
          return;
        }
        if (msg.status === "error") {
          showFatalError(msg.message || t("msg.wasmLoadFailed"));
          return;
        }
        if (msg.status === "ready") {
          fatalErrorShown = false;
          wasmReady = true;
          if (!isRestart) {
            applyState(msg.data);
            renderItems(msg.data.items);
          }
          await syncSessionToWorker({ isRestart });
          syncControls();
          return;
        }
        return;
      }

      const resolver = pendingRpc.get(msg.id);
      if (!resolver) return;
      pendingRpc.delete(msg.id);
      if (msg.ok) resolver.resolve(msg.data);
      else resolver.reject(new Error(msg.error));
    };
  }

  async function syncSessionToWorker({ isRestart }) {
    // Capture prior session state before loadProgram runs on the fresh worker.
    const savedStrategy = isRestart
      ? strategy
      : (currentExample && EXAMPLE_STRATEGY[currentExample]) || strategy;
    const savedShowStrategy = isRestart && showStrategy;
    const savedAsserts = isRestart ? [...replayAsserts] : [];

    try {
      if (kbEditor.value.length > 0 || currentExample) {
        const name = currentExample || "buffer.pl";
        const loadRes = await callWorker(
          "loadProgram",
          { name, source: kbEditor.value },
          { trackBusy: false }
        );
        editorDirty = false;
        applyState(loadRes, { preserveReplay: isRestart });
      }

      if (isRestart && savedAsserts.length > 0) {
        replayAsserts = [];
        for (const cmd of savedAsserts) {
          const res = await callWorker("eval", { input: cmd }, { trackBusy: false });
          applyState(res, { preserveReplay: true });
          trackAssertIfNeeded(cmd, res);
        }
      }

      if (savedStrategy === "BFS" || (isRestart && savedStrategy === "DFS")) {
        const res = await callWorker(
          "eval",
          { input: savedStrategy === "BFS" ? ":bfs" : ":dfs" },
          { trackBusy: false }
        );
        applyState(res, { preserveReplay: savedShowStrategy });
      }

      if (savedShowStrategy) {
        const res = await callWorker(
          "eval",
          { input: ":strategy show" },
          { trackBusy: false }
        );
        applyState(res);
      }
    } catch (err) {
      if (err !== CANCELLED) {
        appendLine("term-error", err.message || String(err));
      }
    }
  }

  function stopExecution() {
    if (!worker || !isBusy) return;
    const oldWorker = worker;
    worker = null;
    oldWorker.terminate();
    rejectAllPending(CANCELLED);
    isBusy = false;
    waitingForMore = false;
    appendLine("term-info", t("msg.stopped"));
    startWorker({ isRestart: true });
  }

  // =========================================================================
  // Knowledge Base & Examples loading
  // =========================================================================

  async function consultKB({ silent = true, clearAsserts = false } = {}) {
    if (!wasmReady) return false;
    clearTimeout(debounceTimer);
    debounceTimer = null;
    const name = currentExample || "buffer.pl";
    try {
      if (clearAsserts) {
        await callWorker("eval", { input: ":reset" }, { trackBusy: false });
        replayAsserts = [];
      }
      const res = await callWorker(
        "loadProgram",
        { name, source: kbEditor.value },
        { trackBusy: false }
      );
      editorDirty = false;
      applyState(res);
      if (!res.ok && !silent) {
        appendLine("term-error", res.error);
      }
      return res.ok;
    } catch (err) {
      if (err !== CANCELLED) {
        appendLine("term-error", err.message || String(err));
      }
      return false;
    }
  }

  function renderTabs(fileNames) {
    tabsEl.innerHTML = "";
    for (const file of fileNames) {
      const btn = document.createElement("button");
      btn.type = "button";
      btn.role = "tab";
      btn.className = "example-tab";
      btn.dataset.example = file;
      btn.textContent = file;
      btn.setAttribute("aria-selected", file === currentExample ? "true" : "false");
      btn.addEventListener("click", () => selectExample(file, true));
      tabsEl.appendChild(btn);
    }
  }

  async function selectExample(file, announce) {
    const code = examples.get(file);
    if (typeof code !== "string") return;

    currentExample = file;
    kbEditor.value = code;
    editorDirty = false;
    clearTimeout(debounceTimer);
    debounceTimer = null;

    Array.from(tabsEl.children).forEach((tab) => {
      tab.setAttribute("aria-selected", tab.dataset.example === file ? "true" : "false");
    });
    syncControls();

    if (!wasmReady) return;

    const desiredStrategy = EXAMPLE_STRATEGY[file] || "DFS";
    const ok = await consultKB({ silent: true, clearAsserts: announce });
    if (announce && ok) {
      appendLine("term-info", t("msg.loaded", { file }));
    }
    if (desiredStrategy !== strategy) {
      try {
        const res = await callWorker(
          "eval",
          { input: desiredStrategy === "BFS" ? ":bfs" : ":dfs" },
          { trackBusy: false }
        );
        applyState(res);
        if (announce) {
          renderItems(res.items);
        }
      } catch (err) {
        if (err !== CANCELLED) {
          appendLine("term-error", err.message || String(err));
        }
      }
    }
  }

  async function loadExamples() {
    try {
      const res = await fetch("./examples/index.json", { cache: "no-cache" });
      if (!res.ok) {
        throw new Error(`HTTP ${res.status}`);
      }
      const list = await res.json();
      if (!Array.isArray(list)) {
        throw new Error(t("msg.invalidExamplesIndex"));
      }
      const files = list.filter((f) => typeof f === "string" && f.endsWith(".pl"));
      if (files.length === 0) {
        throw new Error(t("msg.noPlFiles"));
      }

      const loaded = await Promise.all(
        files.map(async (file) => {
          const r = await fetch(`./examples/${encodeURIComponent(file)}`, {
            cache: "no-cache",
          });
          if (!r.ok) {
            throw new Error(t("msg.exampleFetchFailed", { file, status: r.status }));
          }
          return [file, await r.text()];
        })
      );

      for (const [file, code] of loaded) {
        examples.set(file, code);
      }

      const defaultFile = examples.has("familia.pl") ? "familia.pl" : files[0];
      currentExample = defaultFile;
      renderTabs(files);
      await selectExample(defaultFile, false);
    } catch (err) {
      appendLine(
        "term-error",
        t("msg.examplesFailed", { detail: err?.message || String(err) })
      );
    }
  }

  // =========================================================================
  // Terminal actions
  // =========================================================================

  function trackAssertIfNeeded(trimmed, res) {
    if (
      /^:\s*(assert|a)\s+/.test(trimmed) &&
      res.items?.some((it) => it.kind === "info")
    ) {
      replayAsserts.push(trimmed);
    }
  }

  async function stepNext() {
    if (!wasmReady || isBusy || !waitingForMore) return;
    try {
      const res = await callWorker("next");
      applyState(res);
      renderItems(res.items);
    } catch (err) {
      if (err !== CANCELLED) {
        appendLine("term-error", err.message || String(err));
      }
    }
  }

  async function runCommand(raw) {
    if (!wasmReady || isBusy) return;
    const trimmed = raw.trim();

    if (waitingForMore && trimmed === "") {
      try {
        const res = await callWorker("dismiss", {}, { trackBusy: false });
        applyState(res);
      } catch (err) {
        if (err !== CANCELLED) {
          appendLine("term-error", err.message || String(err));
        }
      }
      return;
    }

    if (waitingForMore && trimmed === ";") {
      await stepNext();
      return;
    }

    if (!trimmed) return;

    cmdHistory.push(trimmed);
    historyIdx = cmdHistory.length;
    appendPromptEcho(trimmed);

    const isMeta = trimmed.startsWith(":");
    if (!isMeta && (editorDirty || lastKbError)) {
      const ok = await consultKB({ silent: false });
      if (!ok) return;
    }

    try {
      const res = await callWorker("eval", { input: trimmed });
      trackAssertIfNeeded(trimmed, res);
      applyState(res);
      renderItems(res.items);
    } catch (err) {
      if (err !== CANCELLED) {
        appendLine("term-error", err.message || String(err));
      }
    }
  }

  // =========================================================================
  // Event listeners
  // =========================================================================

  strategyBtns.forEach((btn) => {
    btn.addEventListener("click", () => {
      if (!wasmReady || isBusy) return;
      const cmd = btn.dataset.strategy === "BFS" ? ":bfs" : ":dfs";
      runCommand(cmd);
    });
  });

  formEl.addEventListener("submit", (e) => {
    e.preventDefault();
    const val = inputEl.value;
    inputEl.value = "";
    runCommand(val);
  });

  inputEl.addEventListener("keydown", (e) => {
    if (e.key === "ArrowUp" && cmdHistory.length > 0) {
      e.preventDefault();
      historyIdx = Math.max(0, historyIdx - 1);
      inputEl.value = cmdHistory[historyIdx];
    } else if (e.key === "ArrowDown" && cmdHistory.length > 0) {
      e.preventDefault();
      historyIdx = Math.min(cmdHistory.length, historyIdx + 1);
      inputEl.value = historyIdx === cmdHistory.length ? "" : cmdHistory[historyIdx];
    }
  });

  btnNext.addEventListener("click", () => {
    stepNext();
    inputEl.focus();
  });

  btnStop.addEventListener("click", () => {
    stopExecution();
    inputEl.focus();
  });

  btnClear.addEventListener("click", async () => {
    outputEl.innerHTML = "";
    if (wasmReady && waitingForMore && !isBusy) {
      try {
        const res = await callWorker("dismiss", {}, { trackBusy: false });
        applyState(res);
      } catch (err) {
        if (err !== CANCELLED) {
          appendLine("term-error", err.message || String(err));
        }
      }
    }
    inputEl.focus();
  });

  btnResetKb.addEventListener("click", async () => {
    if (!currentExample) return;
    kbEditor.value = examples.get(currentExample) || "";
    editorDirty = true;
    const ok = await consultKB({ silent: false, clearAsserts: true });
    if (ok) {
      appendLine("term-info", t("msg.reset", { file: currentExample }));
    }
  });

  kbEditor.addEventListener("input", () => {
    editorDirty = true;
    clearTimeout(debounceTimer);
    debounceTimer = setTimeout(() => {
      consultKB({ silent: true });
    }, 220);
  });

  // Copy buttons in Install section
  document.querySelectorAll(".copy-btn").forEach((btn) => {
    btn.addEventListener("click", () => {
      const text = btn.dataset.copy || "";
      const markCopied = () => {
        btn.textContent = t("install.copied");
        setTimeout(() => {
          btn.textContent = t("install.copy");
        }, 1400);
      };
      if (navigator.clipboard && navigator.clipboard.writeText) {
        navigator.clipboard
          .writeText(text)
          .then(markCopied)
          .catch(() => {
            const ta = document.createElement("textarea");
            ta.value = text;
            document.body.appendChild(ta);
            ta.select();
            document.execCommand("copy");
            document.body.removeChild(ta);
            markCopied();
          });
      } else {
        const ta = document.createElement("textarea");
        ta.value = text;
        document.body.appendChild(ta);
        ta.select();
        document.execCommand("copy");
        document.body.removeChild(ta);
        markCopied();
      }
    });
  });

  // Initialize worker and real examples in parallel
  startWorker({ isRestart: false });
  loadExamples();
})();
