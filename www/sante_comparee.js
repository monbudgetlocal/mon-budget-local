// Lecture animée du graphe de Klopfer (rubrique « Comparer la santé
// financière des collectivités », R/sante_comparee.R) : les positions de
// chaque exercice sont dans le SVG (data-pos des éléments .kl-anime), le
// déplacement se fait ici, sans aller-retour avec le serveur.
(function () {
  var reduit = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  var DUREE_PAS = 1100;    // déplacement d'un exercice au suivant (ms)
  var PAUSE = 650;         // arrêt sur chaque exercice pendant la lecture
  var DUREE_SAUT = 380;    // déplacement après un geste sur le curseur

  function lire(el, attr) {
    try { return JSON.parse(el.getAttribute(attr) || "null"); } catch (e) { return null; }
  }
  function adoucir(f) { return f < 0.5 ? 2 * f * f : 1 - Math.pow(-2 * f + 2, 2) / 2; }

  function initialiser(carte) {
    var svg = carte.querySelector(".kl-svg--anime");
    if (!svg || carte.getAttribute("data-kl-pret")) return;
    carte.setAttribute("data-kl-pret", "1");
    var annees = lire(svg, "data-annees") || [];
    var mobiles = Array.prototype.map.call(svg.querySelectorAll(".kl-anime"), function (el) {
      return { el: el, pos: lire(el, "data-pos") || [], infos: lire(el, "data-infos") };
    });
    var curseur = carte.querySelector(".kl-curseur");
    var bouton = carte.querySelector(".kl-lecture");
    var vues = carte.querySelectorAll(".kl-vues button[data-input]");
    var fond = svg.querySelector(".kl-annee-fond");
    var titre = carte.querySelector(".kl-titre-annee");
    var bilans = carte.querySelectorAll(".kl-bilan-annee");
    var etat = { t: 0, k: 0, lecture: false, raf: null, minuteur: null };

    // Exercice entier atteint : couleurs, infobulles, textes
    function exercice(k) {
      etat.k = k;
      mobiles.forEach(function (m) {
        var p = m.pos[k];
        if (p && p.length > 2) {
          m.el.classList.remove("kl-point--0", "kl-point--1", "kl-point--2");
          m.el.classList.add("kl-point--" + p[2]);
        }
        var inf = m.infos && m.infos[k];
        if (inf) {
          m.el.setAttribute("data-titre", inf.t);
          m.el.setAttribute("data-lignes", JSON.stringify(inf.l));
          m.el.setAttribute("data-note", inf.n || "");
          m.el.setAttribute("aria-label", inf.a || inf.t);
        }
      });
      var a = String(annees[k]);
      if (fond) fond.textContent = a;
      if (titre) titre.textContent = a;
      if (curseur) { curseur.value = k; curseur.setAttribute("aria-valuetext", a); }
      Array.prototype.forEach.call(bilans, function (b) { b.hidden = b.getAttribute("data-annee") !== a; });
    }

    // Position intermédiaire t (indice d'exercice, fractionnaire)
    function poser(t) {
      etat.t = t;
      var a = Math.floor(t), b = Math.min(a + 1, annees.length - 1), f = t - a;
      mobiles.forEach(function (m) {
        var pa = m.pos[a], pb = m.pos[b], p;
        if (pa && pb) p = [pa[0] + (pb[0] - pa[0]) * f, pa[1] + (pb[1] - pa[1]) * f];
        else p = pa || pb;
        if (p) m.el.setAttribute("transform", "translate(" + p[0].toFixed(1) + " " + p[1].toFixed(1) + ")");
        m.el.classList.toggle("kl-absent", !(f < 0.5 ? pa : pb));
      });
      var k = Math.round(t);
      if (k !== etat.k) exercice(k);
    }

    function arreterMouvement() {
      if (etat.raf) window.cancelAnimationFrame(etat.raf);
      if (etat.minuteur) window.clearTimeout(etat.minuteur);
      etat.raf = null; etat.minuteur = null;
    }
    function aller(cible, duree, fin) {
      arreterMouvement();
      var depart = etat.t, debut = null;
      if (reduit || duree <= 0 || depart === cible) { poser(cible); exercice(cible); if (fin) fin(); return; }
      function pas(horloge) {
        if (!carte.isConnected) return;
        if (debut === null) debut = horloge;
        var f = Math.min(1, (horloge - debut) / duree);
        poser(depart + (cible - depart) * adoucir(f));
        if (f < 1) etat.raf = window.requestAnimationFrame(pas);
        else { etat.raf = null; exercice(cible); if (fin) fin(); }
      }
      etat.raf = window.requestAnimationFrame(pas);
    }

    function majBouton() {
      if (!bouton) return;
      bouton.textContent = etat.lecture ? "❚❚ Pause" : (etat.k >= annees.length - 1 ? "↺ Rejouer" : "▶ Lire");
      bouton.setAttribute("aria-pressed", etat.lecture ? "true" : "false");
    }
    function suivant() {
      if (!etat.lecture || !carte.isConnected) return;
      if (etat.k >= annees.length - 1) { etat.lecture = false; majBouton(); return; }
      aller(etat.k + 1, DUREE_PAS, function () {
        etat.minuteur = window.setTimeout(suivant, reduit ? 1200 : PAUSE);
      });
    }
    function lire_() {
      etat.lecture = true;
      majBouton();
      if (etat.k >= annees.length - 1) aller(0, DUREE_SAUT, function () { etat.minuteur = window.setTimeout(suivant, PAUSE); });
      else suivant();
    }
    function pause() { etat.lecture = false; arreterMouvement(); poser(Math.round(etat.t)); majBouton(); }

    if (bouton) bouton.addEventListener("click", function () { if (etat.lecture) pause(); else lire_(); });
    if (curseur) curseur.addEventListener("input", function () {
      etat.lecture = false;
      aller(+curseur.value, DUREE_SAUT);
      majBouton();
    });
    // Quitter l'animation : la vue choisie reprend l'exercice atteint
    Array.prototype.forEach.call(vues, function (b) {
      if (b.classList.contains("actif")) return;
      b.addEventListener("click", function () {
        pause();
        if (window.Shiny) window.Shiny.setInputValue(b.getAttribute("data-input"), b.getAttribute("data-vue") + ":" + annees[etat.k], { priority: "event" });
      });
    });

    exercice(0);
    poser(0);
    // Lecture lancée d'elle-même, sauf mouvement réduit
    if (!reduit) etat.minuteur = window.setTimeout(lire_, 500);
    majBouton();
  }

  function balayer() {
    document.querySelectorAll(".kl-carte--anime:not([data-kl-pret])").forEach(initialiser);
  }
  new MutationObserver(balayer).observe(document.documentElement, { childList: true, subtree: true });
  document.addEventListener("DOMContentLoaded", balayer);
})();
