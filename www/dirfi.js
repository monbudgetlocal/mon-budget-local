// Panneau « Comprendre » (R/dirfi.R) : vue zoom. Au clic sur le bouton (ou Entrée), la
// tuile elle-même (pas une copie : ses bascules et infobulles continuent de
// fonctionner) glisse et s'agrandit au centre de l'écran, et le panneau de
// définition, de l'analyse et des précautions s'affiche à côté (panneau seul,
// sans la tuile, si le bouton porte data-zoom="non"). Fermeture par ×, Échap ou clic sur le fond : la
// tuile revient à sa place dans la rubrique. Les liens « À voir aussi »
// ferment la vue et ouvrent la rubrique visée.
(function () {
  var ICONE_X = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" ' +
    'stroke-linecap="round" aria-hidden="true"><line x1="5" y1="5" x2="19" y2="19"/>' +
    '<line x1="19" y1="5" x2="5" y2="19"/></svg>';
  var DUREE_OUVERTURE = 480, DUREE_FERMETURE = 420;
  var COURBE = "cubic-bezier(.22, .8, .24, 1)";
  var etat = null;

  function sansAnimation() {
    return !Element.prototype.animate ||
      window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  }
  function signalerRedimension() {
    try { window.dispatchEvent(new Event("resize")); } catch (e) { /* ancien navigateur */ }
  }
  // Transformation qui ramène la tuile du rectangle « vers » au rectangle « depuis »
  function transformation(depuis, vers) {
    var s = depuis.width / vers.width;
    return "translate(" + (depuis.left - vers.left) + "px, " + (depuis.top - vers.top) + "px) scale(" + s + ")";
  }

  // Animation par « fantôme » : une copie figée de la tuile vole d'un
  // rectangle à l'autre au-dessus de tout (rien ne la rogne), puis s'efface
  // sur la vraie tuile, déjà en place et dans son style final : ni coupure
  // pendant le trajet, ni saut de mise en forme à l'arrivée.
  function fantome(carte, rect, zoom) {
    var f = carte.cloneNode(true);
    f.removeAttribute("id");
    f.querySelectorAll("[id]").forEach(function (n) { n.removeAttribute("id"); });
    // Une copie n'est pas une sortie Shiny (voir delierShiny, export_image.js)
    [f].concat(Array.prototype.slice.call(f.querySelectorAll(".shiny-bound-output, .shiny-bound-input")))
      .forEach(function (n) { n.classList.remove("shiny-bound-output", "shiny-bound-input"); });
    f.classList.add("dirfi-fantome");
    if (zoom) f.classList.add("dirfi-fantome--zoom");
    f.setAttribute("aria-hidden", "true");
    f.style.left = rect.left + "px";
    f.style.top = rect.top + "px";
    f.style.width = rect.width + "px";
    return f;
  }
  function envoler(f, de, vers, reelle, duree, fin) {
    var options = { duration: duree, easing: COURBE, fill: "forwards" };
    f.animate([{ transform: "none" }, { transform: transformation(vers, de) }], options);
    // Fondu enchaîné sur la fin du trajet : la vraie tuile apparaît dessous,
    // puis la copie s'efface
    reelle.animate([{ opacity: 0 }, { opacity: 0, offset: 0.62 }, { opacity: 1, offset: 0.63 }, { opacity: 1 }],
                   { duration: duree });
    var fondu = f.animate([{ opacity: 1 }, { opacity: 1, offset: 0.62 }, { opacity: 0 }],
                          { duration: duree, fill: "forwards" });
    fondu.onfinish = function () { f.remove(); if (fin) fin(); };
  }

  function ouvrir(bouton) {
    if (etat) return;
    var bulle = bouton.querySelector(".dirfi-bulle");
    if (!bulle) return;
    var carte = bouton.dataset.zoom === "non" ? null : bouton.closest(".ve-carte");
    var titreCarte = bouton.closest(".ve-carte");

    var vue = document.createElement("div");
    vue.className = "dirfi-zoom";
    vue.setAttribute("role", "dialog");
    vue.setAttribute("aria-modal", "true");
    vue.setAttribute("aria-label", "Comprendre");
    vue.innerHTML = '<div class="dirfi-zoom-fond"></div>' +
      '<button type="button" class="dirfi-zoom-fermer" aria-label="Fermer et revenir à la rubrique" ' +
      'title="Fermer (Échap)">' + ICONE_X + '</button>' +
      '<div class="dirfi-zoom-scene"></div>';
    var scene = vue.querySelector(".dirfi-zoom-scene");
    // La vue est posée sur <body> : elle reprend la couleur du mode courant
    // (citoyen, pro…), définie sur la page de la rubrique
    var styleBouton = window.getComputedStyle(bouton);
    ["--mbl-accent", "--mbl-ink"].forEach(function (v) {
      var val = styleBouton.getPropertyValue(v);
      if (val) vue.style.setProperty(v, val.trim());
    });

    // Panneau de la Dirfi : contenu de la bulle, sous-titré du titre de la tuile
    var panneau = document.createElement("aside");
    panneau.className = "dirfi-panneau";
    panneau.innerHTML = bulle.innerHTML;
    var titre = titreCarte && titreCarte.querySelector(".ve-titre");
    var entete = panneau.querySelector(".dirfi-entete");
    if (entete) {
      var texte = document.createElement("span");
      texte.className = "dirfi-entete-texte";
      Array.prototype.slice.call(entete.childNodes).forEach(function (n) {
        if (n.nodeName.toLowerCase() !== "svg") texte.appendChild(n);
      });
      if (titre) {
        var sous = document.createElement("span");
        sous.className = "dirfi-entete-sujet";
        sous.textContent = titre.textContent;
        texte.appendChild(sous);
      }
      entete.appendChild(texte);
    }

    var depart = null, repere = null, copie = null;
    var anime = carte && !sansAnimation();
    if (carte) {
      depart = carte.getBoundingClientRect();
      if (anime) copie = fantome(carte, depart, false);
      // Repère à la place de la tuile, pour que la rubrique ne bouge pas
      repere = document.createElement("div");
      repere.className = "dirfi-repere";
      var style = window.getComputedStyle(carte);
      repere.style.height = depart.height + "px";
      repere.style.gridColumn = style.gridColumn;
      repere.style.gridRow = style.gridRow;
      carte.parentNode.insertBefore(repere, carte);
      var cadre = document.createElement("div");
      cadre.className = "dirfi-zoom-carte";
      cadre.appendChild(carte);
      scene.appendChild(cadre);
    } else {
      scene.classList.add("dirfi-zoom-scene--seule");
    }
    scene.appendChild(panneau);

    document.body.appendChild(vue);
    document.body.classList.add("dirfi-zoom-actif");
    bouton.classList.add("dirfi--ouvert");
    bouton.setAttribute("aria-expanded", "true");
    etat = { bouton: bouton, carte: carte, repere: repere, vue: vue, fermeture: false };

    if (anime) {
      vue.appendChild(copie);
      envoler(copie, depart, carte.getBoundingClientRect(), carte, DUREE_OUVERTURE);
    }
    signalerRedimension();
    vue.querySelector(".dirfi-zoom-fermer").focus({ preventScroll: true });
  }

  function fermer(immediat) {
    if (!etat || etat.fermeture) return;
    var e = etat;
    e.fermeture = true;
    function terminer() {
      if (e.carte && e.carte.parentNode && e.carte.closest(".dirfi-zoom")) {
        if (e.repere && e.repere.isConnected) e.repere.replaceWith(e.carte);
        else e.carte.remove(); // la rubrique a été recalculée entre-temps
      }
      e.vue.remove();
      document.body.classList.remove("dirfi-zoom-actif");
      e.bouton.classList.remove("dirfi--ouvert");
      e.bouton.setAttribute("aria-expanded", "false");
      etat = null;
      signalerRedimension();
      if (!immediat && e.bouton.isConnected) e.bouton.focus({ preventScroll: true });
    }
    if (immediat || sansAnimation()) return terminer();
    e.vue.classList.add("dirfi-zoom--fermeture");
    if (e.carte && e.repere && e.repere.isConnected) {
      // La copie part de la tuile agrandie ; la vraie tuile retrouve tout de
      // suite sa place (et son style) dans la rubrique, sous le fond qui s'efface
      var actuel = e.carte.getBoundingClientRect();
      var copie = fantome(e.carte, actuel, true);
      e.repere.replaceWith(e.carte);
      e.vue.appendChild(copie);
      envoler(copie, actuel, e.carte.getBoundingClientRect(), e.carte, DUREE_FERMETURE, terminer);
    } else {
      window.setTimeout(terminer, 260);
    }
  }

  function allerA(rubrique) {
    var liens = document.querySelectorAll('[id$="-menu_' + rubrique + '"]');
    for (var i = 0; i < liens.length; i++) {
      if (liens[i].offsetParent !== null || liens[i].closest(".mbl-menu")) { liens[i].click(); break; }
    }
    window.scrollTo({ top: 0, behavior: "smooth" });
  }

  document.addEventListener("click", function (e) {
    var cible = e.target;
    if (!cible.closest) return;
    var lien = cible.closest(".dirfi-lien");
    if (lien) {
      e.preventDefault();
      e.stopPropagation();
      fermer(true);
      allerA(lien.dataset.rubrique);
      return;
    }
    if (etat && (cible.closest(".dirfi-zoom-fermer") || cible.closest(".dirfi-zoom-fond") ||
                 cible.classList.contains("dirfi-zoom") || cible.classList.contains("dirfi-zoom-scene"))) {
      e.preventDefault();
      fermer();
      return;
    }
    var bouton = cible.closest(".dirfi");
    if (bouton) {
      e.preventDefault();
      e.stopPropagation();
      if (etat) fermer(); else ouvrir(bouton);
    }
  }, true);

  document.addEventListener("keydown", function (e) {
    if (etat && e.key === "Escape") { e.preventDefault(); fermer(); return; }
    var bouton = e.target.closest && e.target.closest(".dirfi");
    if (bouton && (e.key === "Enter" || e.key === " ")) {
      e.preventDefault();
      if (etat) fermer(); else ouvrir(bouton);
    }
  });

  // Le focus reste dans la vue zoom tant qu'elle est ouverte
  document.addEventListener("focusin", function (e) {
    if (etat && !etat.fermeture && !etat.vue.contains(e.target)) {
      etat.vue.querySelector(".dirfi-zoom-fermer").focus({ preventScroll: true });
    }
  });
})();
