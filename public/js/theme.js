(function () {
  var btn = document.getElementById("theme-toggle");

  function readStoredTheme() {
    try {
      return localStorage.getItem("theme");
    } catch (_) {
      return null;
    }
  }

  function syncAria() {
    if (!btn) return;
    var isDark = document.documentElement.classList.contains("dark");
    btn.setAttribute("aria-pressed", String(isDark));
  }

  syncAria();

  if (btn) {
    btn.addEventListener("click", function () {
      var isDark = document.documentElement.classList.toggle("dark");
      try {
        localStorage.setItem("theme", isDark ? "dark" : "light");
      } catch (_) {}
      syncAria();
    });
  }

  var schemeQuery =
    window.matchMedia && window.matchMedia("(prefers-color-scheme: dark)");
  if (schemeQuery) {
    var onSystemChange = function (ev) {
      var stored = readStoredTheme();
      if (stored !== "dark" && stored !== "light") {
        document.documentElement.classList.toggle("dark", !!ev.matches);
        syncAria();
      }
    };
    if (schemeQuery.addEventListener) {
      schemeQuery.addEventListener("change", onSystemChange);
    } else if (schemeQuery.addListener) {
      schemeQuery.addListener(onSystemChange);
    }
  }
})();
