// Minimal client-side interactions for the HProlog landing page.

const tabs = Array.from(document.querySelectorAll(".repl-tab"));
const panels = Array.from(document.querySelectorAll(".repl-code"));

function activateTab(targetTab) {
  const key = targetTab.dataset.tab;
  for (const tab of tabs) {
    const active = tab === targetTab;
    tab.classList.toggle("is-active", active);
    tab.setAttribute("aria-selected", String(active));
  }
  for (const panel of panels) {
    panel.hidden = panel.id !== `panel-${key}`;
  }
}

tabs.forEach((tab, index) => {
  tab.addEventListener("click", () => activateTab(tab));
  tab.addEventListener("keydown", (event) => {
    if (event.key !== "ArrowRight" && event.key !== "ArrowLeft") return;
    event.preventDefault();
    const delta = event.key === "ArrowRight" ? 1 : -1;
    const next = tabs[(index + delta + tabs.length) % tabs.length];
    next.focus();
    activateTab(next);
  });
});

for (const btn of document.querySelectorAll(".copy-btn")) {
  btn.addEventListener("click", async () => {
    const text = btn.dataset.copy;
    if (!text) return;
    const reset = () => {
      btn.textContent = "Copy";
      btn.classList.remove("is-copied");
    };
    try {
      await navigator.clipboard.writeText(text);
    } catch {
      const area = document.createElement("textarea");
      area.value = text;
      area.style.position = "fixed";
      area.style.opacity = "0";
      document.body.appendChild(area);
      area.select();
      document.execCommand("copy");
      area.remove();
    }
    btn.textContent = "Copied";
    btn.classList.add("is-copied");
    window.setTimeout(reset, 1600);
  });
}
