// Repérage d'un élément de la page et de son contexte (rubrique, collectivité,
// tuile), pour le bêta test (www/beta_test.js).
window.MBLReperage = (function () {
  function adresse() { return location.hash || "#accueil"; }
  function visible(n) { return !!n && n.offsetParent !== null; }
  function court(t, n) { t = (t || "").replace(/\s+/g, " ").trim(); return t.length > n ? t.slice(0, n - 1) + "…" : t; }
  function collectivite() {
    var l = document.querySelectorAll(".ve-nom");
    for (var i = 0; i < l.length; i++) if (visible(l[i]) && l[i].firstChild) return court(l[i].firstChild.nodeValue, 80);
    return "";
  }
  function rubrique() {
    var h = adresse().replace(/^#/, "").split("/");
    return h[1] || h[0] || "";
  }
  function tuile(n) {
    var c = n.closest(".ve-carte");
    var t = c && c.querySelector(".ve-titre");
    return t ? court(t.textContent, 100) : "";
  }
  function decrire(n) {
    var cls = (typeof n.className === "string" ? n.className : (n.getAttribute("class") || "")).trim().split(/\s+/)[0];
    var nom = n.getAttribute("aria-label") || n.getAttribute("title") || "";
    return n.tagName.toLowerCase() + (cls ? "." + cls : "") + (nom ? " [" + court(nom, 60) + "]" : "");
  }
  // Chemin CSS depuis l'ancêtre le plus proche qui a un identifiant
  function selecteur(n) {
    var parts = [];
    while (n && n.nodeType === 1 && n !== document.body) {
      if (n.id && !/^\d/.test(n.id)) { parts.unshift("#" + CSS.escape(n.id)); break; }
      var p = n.parentElement, k = 1;
      for (var s = n.previousElementSibling; s; s = s.previousElementSibling) k++;
      parts.unshift(n.tagName.toLowerCase() + ":nth-child(" + k + ")");
      n = p;
    }
    return parts.join(" > ");
  }
  return { adresse: adresse, visible: visible, court: court, collectivite: collectivite,
           rubrique: rubrique, tuile: tuile, decrire: decrire, selecteur: selecteur };
})();
