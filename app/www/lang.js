// Psychometric Planetarium — language switch (English / 日本語 / both).
// R sends option labels and placeholders as "English ｜ 日本語"; this file relabels them.
window.PP = window.PP || {};
(function () {
  const SEP = " ｜ ";
  function readLang() { try { return localStorage.getItem("pp-lang") || "both"; } catch (e) { return "both"; } }
  PP.lang = readLang();
  function split(s) { s = String(s == null ? "" : s); const k = s.indexOf(SEP); return k < 0 ? [s, s] : [s.slice(0, k), s.slice(k + SEP.length)]; }
  PP.t = function (e, j) { if (e === j) return e; return PP.lang === "en" ? e : PP.lang === "ja" ? j : e + " · " + j; };
  function relabel(root) {
    root = root || document;
    root.querySelectorAll("select option").forEach(function (o) {
      if (!o.dataset.en && o.textContent.indexOf(SEP) >= 0) { const p = split(o.textContent); o.dataset.en = p[0]; o.dataset.ja = p[1]; }
      if (o.dataset.en) o.textContent = PP.t(o.dataset.en, o.dataset.ja);
    });
    root.querySelectorAll("[placeholder]").forEach(function (el) {
      const ph = el.getAttribute("placeholder") || "";
      if (!el.dataset.phen && ph.indexOf(SEP) >= 0) { const p = split(ph); el.dataset.phen = p[0]; el.dataset.phja = p[1]; }
      if (el.dataset.phen) el.setAttribute("placeholder", PP.t(el.dataset.phen, el.dataset.phja));
    });
  }
  function mark() { document.querySelectorAll(".lang-btn").forEach(function (b) { b.classList.toggle("active", b.dataset.lang === PP.lang); }); }
  PP.setLang = function (l) {
    PP.lang = l;
    try { localStorage.setItem("pp-lang", l); } catch (e) {}
    const h = document.documentElement;
    h.classList.remove("lang-en", "lang-ja", "lang-both"); h.classList.add("lang-" + l);
    relabel(); mark();
    if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue("lang", l);
    // plotly charts keep their size when hidden text changes; nudge them to re-layout
    setTimeout(function () { window.dispatchEvent(new Event("resize")); }, 60);
  };
  PP.go = function (v) {
    const a = document.querySelector('.navbar a[data-value="' + v + '"]');
    if (a) { a.click(); window.scrollTo({ top: 0, behavior: "smooth" }); }
  };
  new MutationObserver(function (muts) {
    for (const m of muts) for (const n of m.addedNodes) if (n.nodeType === 1 && n.querySelectorAll) relabel(n.tagName === "OPTION" ? n.parentNode : n);
  }).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener("DOMContentLoaded", function () { relabel(); mark(); });
  document.addEventListener("shiny:connected", function () { Shiny.setInputValue("lang", PP.lang); });
})();
