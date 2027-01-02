// ============================================================================
// HProlog UI Translations (EN / ES) — Web chrome only (REPL output stays 1:1 CLI)
// ============================================================================

(() => {
  const MESSAGES = {
    en: {
      "meta.title": "HProlog — Pure Prolog interpreter in Haskell",
      "meta.description":
        "HProlog is a minimalist logic programming interpreter written in pure Haskell. Pure SLD resolution over Horn clauses, unification, lazy derivation trees, and selectable DFS/BFS search.",

      "nav.brandAria": "HProlog home",
      "nav.primaryAria": "Primary",
      "nav.demo": "Demo",
      "nav.features": "Features",
      "nav.install": "Install",
      "nav.langAria": "Language",
      "theme.light": "Light",
      "theme.dark": "Dark",
      "theme.toLightAria": "Switch to light mode",
      "theme.toDarkAria": "Switch to dark mode",

      "hero.desc":
        "A minimalist logic programming interpreter written in pure Haskell. Implements pure SLD resolution over definite Horn clauses, equation-based unification, lazy derivation trees, and selectable DFS or BFS search.",
      "hero.try": "Try it below",
      "hero.install": "Install with Cabal",
      "hero.source": "Source code",
      "hero.metaAria": "Project details",
      "hero.version": "Version",
      "hero.language": "Language",
      "hero.languageValue": "Pure Haskell (GHC2021)",
      "hero.license": "License",

      "demo.title": "Interactive demo",
      "demo.leadHtml":
        "Edit the knowledge base on the right and run Prolog queries on the left. Press <code>Enter</code> to query, <code>;</code> for the next solution, or try <code>:tree</code>, <code>:unify</code>, <code>:dfs</code>, and <code>:bfs</code>.",
      "demo.terminal": "Terminal",
      "demo.strategyAria": "Search strategy",
      "demo.outputAria": "Prolog terminal output",
      "demo.inputPlaceholder": "Type a query or :help",
      "demo.inputAria": "Prolog query or command",
      "demo.run": "Run",
      "demo.next": "Next (;)",
      "demo.stop": "Stop",
      "demo.clear": "Clear",
      "demo.kb": "Knowledge Base",
      "demo.reset": "Reset",
      "demo.examplesAria": "Example programs",
      "demo.editorAria": "Prolog knowledge base editor",
      "demo.autoConsult": "Auto-consults on edit",

      "features.title": "Features",
      "features.lead":
        "Built for clarity in declarative programming: pure Horn clauses without cuts, side effects, or hidden state.",
      "features.c1.tag": "01 · Core",
      "features.c1.title": "Pure SLD resolution",
      "features.c1.bodyHtml":
        "Evaluates definite Horn clauses strictly by logical resolution—no cuts (<code>!</code>), no <code>is</code> arithmetic, and no imperative built-ins.",
      "features.c2.title": "Equation-based unification",
      "features.c2.bodyHtml":
        "Computes most general unifiers with occurs check. Test term equations directly from the REPL with <code>:unify</code>.",
      "features.c3.title": "Selectable DFS and BFS",
      "features.c3.bodyHtml":
        "Switch between depth-first (<code>:dfs</code>) and breadth-first (<code>:bfs</code>) traversal over lazy SLD trees to avoid left-recursive loops.",
      "features.c4.title": "SLD tree visualizer",
      "features.c4.bodyHtml":
        "Inspect derivation steps, substitutions, and branch outcomes inline using <code>:tree [depth] &lt;goal&gt;</code>.",
      "features.c5.title": "Prolog syntax and lists",
      "features.c5.bodyHtml":
        "Supports facts, rules (<code>:-</code>), single-quoted atoms, anonymous variables (<code>_</code>), <code>%</code> comments, and list sugar (<code>[]</code>, <code>[H | T]</code>).",
      "features.c6.title": "Interactive CLI and WASM",
      "features.c6.bodyHtml":
        "Ships with a <code>haskeline</code> REPL supporting answer stepping (<code>;</code>) and <code>:assert</code>, plus a GHC WebAssembly reactor target.",

      "install.title": "Install",
      "install.lead":
        "Build and run HProlog locally with GHC and Cabal, or load one of the bundled example programs.",
      "install.buildTitle": "Build from source",
      "install.execTitle": "Install executable",
      "install.copy": "Copy",
      "install.copied": "Copied",
      "install.requirements": "Requirements",
      "install.compiler": "Compiler",
      "install.buildTool": "Build tool",

      "footer.creditHtml":
        'HProlog · MIT License · Written in pure Haskell by <a href="https://github.com/jotaBello" target="_blank" rel="noopener noreferrer">jotaBello</a>',

      "status.loading": "Loading WASM...",
      "status.restarting": "Restarting WASM...",
      "status.unavailable": "WASM unavailable",
      "status.clauses": ({ count, asserted }) => {
        const word = count === 1 ? "clause" : "clauses";
        const extra = asserted > 0 ? ` (${asserted} asserted)` : "";
        return `${count} ${word} loaded${extra}`;
      },

      "msg.stopped": "Execution stopped.",
      "msg.loaded": ({ file }) => `Loaded ${file}.`,
      "msg.reset": ({ file }) => `Reset ${file}.`,
      "msg.workerNotInit": "WASM worker is not initialized.",
      "msg.workerFailed":
        "Failed to start the WASM worker (hprolog.wasm and ghc_wasm_jsffi.js are missing).",
      "msg.workerCommError": "Communication error with the WebAssembly worker.",
      "msg.wasmLoadFailed": "Failed to load hprolog.wasm.",
      "msg.examplesFailed": ({ detail }) => `Could not load examples: ${detail}`,
      "msg.invalidExamplesIndex": "Invalid examples index.",
      "msg.noPlFiles": "No .pl files listed in examples/index.json.",
      "msg.exampleFetchFailed": ({ file, status }) =>
        `Failed to load examples/${file} (HTTP ${status})`,
    },

    es: {
      "meta.title": "HProlog — Intérprete de Prolog puro en Haskell",
      "meta.description":
        "HProlog es un intérprete minimalista de programación lógica escrito en Haskell puro. Resolución SLD pura sobre cláusulas de Horn, unificación, árboles de derivación perezosos y búsqueda DFS/BFS seleccionable.",

      "nav.brandAria": "Inicio de HProlog",
      "nav.primaryAria": "Navegación principal",
      "nav.demo": "Demo",
      "nav.features": "Características",
      "nav.install": "Instalación",
      "nav.langAria": "Idioma",
      "theme.light": "Claro",
      "theme.dark": "Oscuro",
      "theme.toLightAria": "Cambiar a modo claro",
      "theme.toDarkAria": "Cambiar a modo oscuro",

      "hero.desc":
        "Un intérprete minimalista de programación lógica escrito en Haskell puro. Implementa resolución SLD pura sobre cláusulas de Horn definidas, unificación basada en ecuaciones, árboles de derivación perezosos y búsqueda DFS o BFS seleccionable.",
      "hero.try": "Pruébalo abajo",
      "hero.install": "Instalar con Cabal",
      "hero.source": "Código fuente",
      "hero.metaAria": "Detalles del proyecto",
      "hero.version": "Versión",
      "hero.language": "Lenguaje",
      "hero.languageValue": "Haskell puro (GHC2021)",
      "hero.license": "Licencia",

      "demo.title": "Demo interactiva",
      "demo.leadHtml":
        "Edita la base de conocimiento a la derecha y ejecuta consultas Prolog a la izquierda. Pulsa <code>Enter</code> para consultar, <code>;</code> para la siguiente solución, o prueba <code>:tree</code>, <code>:unify</code>, <code>:dfs</code> y <code>:bfs</code>.",
      "demo.terminal": "Terminal",
      "demo.strategyAria": "Estrategia de búsqueda",
      "demo.outputAria": "Salida de la terminal Prolog",
      "demo.inputPlaceholder": "Escribe una consulta o :help",
      "demo.inputAria": "Consulta o comando Prolog",
      "demo.run": "Ejecutar",
      "demo.next": "Siguiente (;)",
      "demo.stop": "Detener",
      "demo.clear": "Limpiar",
      "demo.kb": "Base de conocimiento",
      "demo.reset": "Restablecer",
      "demo.examplesAria": "Programas de ejemplo",
      "demo.editorAria": "Editor de base de conocimiento Prolog",
      "demo.autoConsult": "Auto-consulta al editar",

      "features.title": "Características",
      "features.lead":
        "Pensado para la claridad en programación declarativa: cláusulas de Horn puras sin cortes, efectos secundarios ni estado oculto.",
      "features.c1.tag": "01 · Núcleo",
      "features.c1.title": "Resolución SLD pura",
      "features.c1.bodyHtml":
        "Evalúa cláusulas de Horn definidas estrictamente por resolución lógica: sin cortes (<code>!</code>), sin aritmética <code>is</code> y sin predicados imperativos.",
      "features.c2.title": "Unificación basada en ecuaciones",
      "features.c2.bodyHtml":
        "Calcula los unificadores más generales con comprobación de ocurrencia (occurs check). Prueba ecuaciones directamente desde el REPL con <code>:unify</code>.",
      "features.c3.title": "DFS y BFS seleccionables",
      "features.c3.bodyHtml":
        "Alterna entre recorrido en profundidad (<code>:dfs</code>) y en anchura (<code>:bfs</code>) sobre árboles SLD perezosos para evitar bucles por recursión izquierda.",
      "features.c4.title": "Visualizador de árboles SLD",
      "features.c4.bodyHtml":
        "Inspecciona pasos de derivación, sustituciones y resultados de cada rama directamente con <code>:tree [depth] &lt;goal&gt;</code>.",
      "features.c5.title": "Sintaxis Prolog y listas",
      "features.c5.bodyHtml":
        "Soporta hechos, reglas (<code>:-</code>), átomos entre comillas simples, variables anónimas (<code>_</code>), comentarios <code>%</code> y azúcar sintáctico de listas (<code>[]</code>, <code>[H | T]</code>).",
      "features.c6.title": "CLI interactiva y WASM",
      "features.c6.bodyHtml":
        "Incluye un REPL con <code>haskeline</code> compatible con avance paso a paso (<code>;</code>) y <code>:assert</code>, además de un target reactor WebAssembly con GHC.",

      "install.title": "Instalación",
      "install.lead":
        "Compila y ejecuta HProlog localmente con GHC y Cabal, o carga uno de los programas de ejemplo incluidos.",
      "install.buildTitle": "Compilar desde el código fuente",
      "install.execTitle": "Instalar ejecutable",
      "install.copy": "Copiar",
      "install.copied": "Copiado",
      "install.requirements": "Requisitos",
      "install.compiler": "Compilador",
      "install.buildTool": "Herramienta de build",

      "footer.creditHtml":
        'HProlog · Licencia MIT · Escrito en Haskell puro por <a href="https://github.com/jotaBello" target="_blank" rel="noopener noreferrer">jotaBello</a>',

      "status.loading": "Cargando WASM...",
      "status.restarting": "Reiniciando WASM...",
      "status.unavailable": "WASM no disponible",
      "status.clauses": ({ count, asserted }) => {
        const word = count === 1 ? "cláusula cargada" : "cláusulas cargadas";
        const extra =
          asserted > 0
            ? ` (${asserted} ${asserted === 1 ? "agregada" : "agregadas"})`
            : "";
        return `${count} ${word}${extra}`;
      },

      "msg.stopped": "Ejecución detenida.",
      "msg.loaded": ({ file }) => `Cargado ${file}.`,
      "msg.reset": ({ file }) => `Restablecido ${file}.`,
      "msg.workerNotInit": "El worker WASM no está inicializado.",
      "msg.workerFailed":
        "No se pudo iniciar el worker WASM (faltan hprolog.wasm y ghc_wasm_jsffi.js).",
      "msg.workerCommError": "Error de comunicación con el worker WebAssembly.",
      "msg.wasmLoadFailed": "No se pudo cargar hprolog.wasm.",
      "msg.examplesFailed": ({ detail }) => `No se pudieron cargar los ejemplos: ${detail}`,
      "msg.invalidExamplesIndex": "Índice de ejemplos inválido.",
      "msg.noPlFiles": "No hay archivos .pl en examples/index.json.",
      "msg.exampleFetchFailed": ({ file, status }) =>
        `No se pudo cargar examples/${file} (HTTP ${status})`,
    },
  };

  function detectLang() {
    const langs = Array.isArray(navigator.languages) && navigator.languages.length > 0
      ? navigator.languages
      : [navigator.language || ""];
    for (const raw of langs) {
      const code = String(raw).toLowerCase();
      if (code.startsWith("es")) return "es";
      if (code.startsWith("en")) return "en";
    }
    return "en";
  }

  let currentLang = detectLang();
  const listeners = new Set();

  function t(key, params = {}) {
    const dict = MESSAGES[currentLang] || MESSAGES.en;
    const entry = dict[key] ?? MESSAGES.en[key];
    if (typeof entry === "function") return entry(params);
    return entry ?? key;
  }

  function applyTranslations() {
    document.documentElement.lang = currentLang;
    document.title = t("meta.title");

    const descMeta = document.querySelector('meta[name="description"]');
    if (descMeta) descMeta.setAttribute("content", t("meta.description"));

    document.querySelectorAll("[data-i18n]").forEach((el) => {
      el.textContent = t(el.dataset.i18n);
    });

    document.querySelectorAll("[data-i18n-html]").forEach((el) => {
      el.innerHTML = t(el.dataset.i18nHtml);
    });

    document.querySelectorAll("[data-i18n-placeholder]").forEach((el) => {
      el.setAttribute("placeholder", t(el.dataset.i18nPlaceholder));
    });

    document.querySelectorAll("[data-i18n-aria-label]").forEach((el) => {
      el.setAttribute("aria-label", t(el.dataset.i18nAriaLabel));
    });

    document.querySelectorAll(".lang-btn").forEach((btn) => {
      btn.setAttribute("aria-pressed", btn.dataset.lang === currentLang ? "true" : "false");
    });

    for (const fn of listeners) fn(currentLang);
  }

  function setLang(lang) {
    if (!MESSAGES[lang] || lang === currentLang) return;
    currentLang = lang;
    applyTranslations();
  }

  function onChange(fn) {
    listeners.add(fn);
  }

  document.querySelectorAll(".lang-btn").forEach((btn) => {
    btn.addEventListener("click", () => setLang(btn.dataset.lang));
  });

  window.HPrologI18n = {
    t,
    setLang,
    getLang: () => currentLang,
    onChange,
    apply: applyTranslations,
  };

  applyTranslations();
})();
