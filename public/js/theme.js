(() => {
  const button = document.getElementById("theme-toggle");
  if (!button) return;
  const root = document.documentElement;
  function sync() {
    const light = root.classList.contains("light");
    button.setAttribute("aria-pressed", String(light));
    button.title = light ? "Switch to dark mode" : "Switch to light mode";
  }
  sync();
  button.addEventListener("click", () => {
    const light = root.classList.toggle("light");
    try {
      localStorage.setItem("theme", light ? "light" : "dark");
    } catch {
      // This page can still change palettes with storage disabled.
    }
    sync();
  });
  window.addEventListener("storage", (event) => {
    if (event.key === "theme" || event.key === null) {
      root.classList.toggle("light", event.newValue === "light");
      sync();
    }
  });

  // Markdown task markers announce their state just before the task text.
  for (const box of document.querySelectorAll(".prose .task > input[disabled]")) {
    box.setAttribute("aria-label", "Task status");
  }

  // Give keyboard readers a tab stop only when a table or code block scrolls.
  const blocks = document.querySelectorAll(".prose table, .prose pre");
  if (blocks.length && "ResizeObserver" in window) {
    const observer = new ResizeObserver(entries => {
      for (const { target } of entries) {
        if (target.scrollWidth > target.clientWidth) target.tabIndex = 0;
        else target.removeAttribute("tabindex");
      }
    });
    for (const block of blocks) observer.observe(block);
  }
})();
