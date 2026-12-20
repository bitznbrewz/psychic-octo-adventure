(function () {
  var btn = document.getElementById("theme-toggle");
  if (!btn) return;

  function syncAria() {
    var isDark = document.documentElement.classList.contains("dark");
    btn.setAttribute("aria-pressed", String(isDark));
  }

  syncAria();

  btn.addEventListener("click", function () {
    var isDark = document.documentElement.classList.toggle("dark");
    try {
      localStorage.setItem("theme", isDark ? "dark" : "light");
    } catch (_) {}
    syncAria();
  });
})();
