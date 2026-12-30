// Animations des graphiques à l'ouverture d'une rubrique, sur le modèle de
// la tuile « Qui paie ses impôts ? » (www/impots_locaux.js) : les tuiles
// apparaissent l'une après l'autre, les barres poussent depuis l'axe colonne
// après colonne, les courbes se tracent de gauche à droite, puis les points
// et les valeurs apparaissent ; les jauges s'allongent, les anneaux se
// déroulent.
//
// Une rubrique s'anime quand on l'ouvre (ou qu'on change de collectivité),
// pas quand on change un réglage (unités, période…) : l'animation
// accompagne la découverte, elle ne retarde pas la lecture.
(function () {
  var REDUIT = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)");
  var PAS_TUILE = 70, MAX_TUILES = 8;   // décalage entre tuiles (ms)
  var PAS_COLONNE = 45;                 // décalage entre colonnes de barres (ms)
  var DUREE_BARRE = 550, DUREE_TRACE = 900;
  var dernier = { id: null, nom: null };

  function visible(n) { return !!n && n.offsetParent !== null; }

  // Sortie de la rubrique affichée (…-contenu), et collectivité affichée
  function rubriqueVisible() {
    var l = document.querySelectorAll('.shiny-html-output[id$="-contenu"]');
    for (var i = 0; i < l.length; i++) if (visible(l[i]) && l[i].querySelector(".ve-carte, svg.gt")) return l[i];
    return null;
  }
  function collectivite(sortie) {
    var t = sortie.querySelector(".ve-nom");
    return t && t.firstChild ? (t.firstChild.nodeValue || "").trim() : "";
  }

  function ms(x) { return Math.round(x) + "ms"; }

  // Barres : colonne après colonne, depuis la ligne du zéro
  function animerBarres(svg, depart) {
    var barres = svg.querySelectorAll(".gt-barre");
    if (!barres.length) return 0;
    var xs = [];
    barres.forEach(function (r) { var x = +r.getAttribute("x"); if (xs.indexOf(x) < 0) xs.push(x); });
    xs.sort(function (a, b) { return a - b; });
    var zero = svg.querySelector(".gt-zero");
    if (zero) svg.style.setProperty("--zero", (zero.getAttribute("y1") || 0) + "px");
    barres.forEach(function (r) {
      r.style.animationDelay = ms(depart + xs.indexOf(+r.getAttribute("x")) * PAS_COLONNE);
    });
    svg.classList.add("mba-pousse");
    return DUREE_BARRE + xs.length * PAS_COLONNE;
  }

  // Courbes : tracées de gauche à droite
  function animerCourbes(svg, depart) {
    var traits = svg.querySelectorAll("polyline");
    var n = 0;
    traits.forEach(function (p) {
      if (!p.getTotalLength) return;
      var l = 0;
      try { l = p.getTotalLength(); } catch (e) { l = 0; }
      if (!l) return;
      p.style.setProperty("--l", l.toFixed(1));
      p.style.animationDelay = ms(depart);
      n++;
    });
    if (n) svg.classList.add("mba-trace");
    return n ? DUREE_TRACE : 0;
  }

  function animerSvg(svg, depart) {
    var d = Math.max(animerBarres(svg, depart), animerCourbes(svg, depart));
    // Points, valeurs, étiquettes : à la fin du tracé
    svg.style.setProperty("--mba-fin", ms(depart + Math.max(d - 250, 200)));
    svg.classList.add("mba-svg");
    return d;
  }

  function animer(sortie) {
    if (REDUIT && REDUIT.matches) return;
    var cartes = Array.prototype.filter.call(sortie.querySelectorAll(".ve-carte"), visible);
    var fin = 0;
    cartes.forEach(function (carte, k) {
      var depart = Math.min(k, MAX_TUILES) * PAS_TUILE;
      carte.style.animationDelay = ms(depart);
      carte.classList.add("mba-entree");
      Array.prototype.forEach.call(carte.querySelectorAll("svg.gt"), function (svg) {
        if (!visible(svg) || svg.closest(".il-face[hidden]")) return;
        fin = Math.max(fin, depart + animerSvg(svg, depart + 150));
      });
      // Jauges (classement des impôts, base ou taux, missions, financement) : elles s'allongent
      carte.querySelectorAll(".il-palmares-jauge > span, .il-bilan-barre, .inv-fonction-barre > span, .sf-cent-barre").forEach(function (j, i) {
        j.style.animationDelay = ms(depart + 150 + Math.min(i, 12) * 35);
        j.classList.add("mba-allonge");
      });
      // Anneaux (impôts) : ils se déroulent
      if (window.ilDeroulerAnneau) {
        carte.querySelectorAll(".il-donut svg").forEach(function (svg) {
          if (visible(svg)) window.ilDeroulerAnneau(svg);
        });
      }
    });
    // Nettoyage : rien ne reste en place (survols, masquages, export)
    window.setTimeout(function () {
      sortie.querySelectorAll(".mba-entree, .mba-allonge").forEach(function (n) {
        n.classList.remove("mba-entree", "mba-allonge");
        n.style.animationDelay = "";
      });
      sortie.querySelectorAll("svg.mba-svg").forEach(function (svg) {
        svg.classList.remove("mba-svg", "mba-pousse", "mba-trace");
        svg.querySelectorAll(".gt-barre, polyline").forEach(function (n) { n.style.animationDelay = ""; });
      });
    }, fin + Math.min(cartes.length, MAX_TUILES) * PAS_TUILE + 900);
  }

  // Rubrique ouverte, ou autre collectivité : animation ; sinon rien
  function verifier() {
    var s = rubriqueVisible();
    if (!s) return;
    var nom = collectivite(s);
    if (s.id === dernier.id && nom === dernier.nom) return;
    dernier = { id: s.id, nom: nom };
    animer(s);
  }
  function plusTard() { window.setTimeout(verifier, 120); }

  window.addEventListener("hashchange", plusTard);
  document.addEventListener("click", function (e) {
    if (e.target.closest && e.target.closest(".mbl-navlink, [id*='-menu_'], .dirfi-lien")) plusTard();
  });
  if (window.jQuery) jQuery(document).on("shiny:value", plusTard);
})();
