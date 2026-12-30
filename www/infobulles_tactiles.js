// Infobulles au toucher (téléphone, tablette). À la souris, les bulles
// s'ouvrent au survol (data-info : www/recettes_depenses.js ; title : le
// navigateur). Au doigt, il n'y a pas de survol : un toucher ouvre la bulle
// de l'élément touché, un autre toucher ailleurs la ferme.
//  - graphiques : le point, la barre ou le repère le plus proche du doigt
//    (les points font quelques pixels, trop petits pour être visés) ;
//  - autres éléments à attribut title (pastilles, feux, règles de Comparer,
//    libellés tronqués), sauf les commandes, dont le toucher agit déjà.
(function () {
  var dernierToucher = 0;
  var ouverte = null; // élément dont la bulle est ouverte
  window.mblToucherRecent = function () { return Date.now() - dernierToucher < 800; };

  var ZONES = ".rd-scene, .rd-tableau, .sf, .ve-carte";
  var COMMANDES = "button, a, input, select, textarea, label, summary, [role=button], [role=link], [onclick], [tabindex]";
  var PORTEE = 26; // distance maximale au doigt (px)

  function distance(r, x, y) {
    var dx = Math.max(r.left - x, 0, x - r.right);
    var dy = Math.max(r.top - y, 0, y - r.bottom);
    return Math.sqrt(dx * dx + dy * dy);
  }

  // Élément de graphique le plus proche : les petites marques (points,
  // barres fines) passent devant les grandes zones de fond
  function plusProche(svg, x, y) {
    var meilleur = null, score = Infinity;
    svg.querySelectorAll("[data-info]").forEach(function (el) {
      var r = el.getBoundingClientRect();
      if (r.width === 0 && r.height === 0) return; // série masquée
      var d = distance(r, x, y);
      if (d > PORTEE) return;
      var s = d + (r.width * r.height > 6000 ? PORTEE + 1 : 0);
      if (s < score) { score = s; meilleur = el; }
    });
    return meilleur;
  }

  function cibleDuToucher(ev) {
    var t = ev.target;
    if (!t.closest) return null;
    var svg = t.closest("svg");
    if (svg && svg.closest(ZONES)) {
      var el = plusProche(svg, ev.clientX, ev.clientY);
      if (el) return { el: el, texte: el.getAttribute("data-info") };
    }
    var info = t.closest("[data-info]");
    if (info && info.closest(ZONES)) return { el: info, texte: info.getAttribute("data-info") };
    var titre = t.closest("[title]");
    if (titre && titre.title && !titre.closest(COMMANDES)) return { el: titre, texte: titre.title };
    return null;
  }

  function placer(b, x, y) {
    var l = b.offsetWidth, h = b.offsetHeight;
    // Au-dessus du doigt, pour ne pas être cachée par lui
    var top = y - h - 22;
    if (top < 8) top = y + 26;
    b.style.left = Math.max(8, Math.min(x - l / 2, window.innerWidth - l - 8)) + "px";
    b.style.top = Math.min(top, window.innerHeight - h - 8) + "px";
  }

  function fermer() {
    if (ouverte) ouverte.classList.remove("mbl-touche");
    ouverte = null;
    if (window.mblBulle) window.mblBulle.masquer();
  }

  document.addEventListener("pointerdown", function (ev) {
    if (ev.pointerType !== "touch" && ev.pointerType !== "pen") return;
    dernierToucher = Date.now();
    var c = cibleDuToucher(ev);
    if (!c || !window.mblBulle) { fermer(); return; }
    // Second toucher sur le même élément : refermer
    if (c.el === ouverte) { fermer(); return; }
    fermer();
    ouverte = c.el;
    ouverte.classList.add("mbl-touche");
    placer(window.mblBulle.remplir(c.texte), ev.clientX, ev.clientY);
  }, true);

  // Défilement : la bulle ne suivrait pas son élément
  window.addEventListener("scroll", fermer, true);
  window.addEventListener("hashchange", fermer);
  if (window.jQuery) window.jQuery(document).on("shiny:value", fermer);
})();
