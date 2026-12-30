// Cadrans de l'analyse dynamique des recettes et des dépenses (mode pro) :
// infobulle au survol, surbrillance croisée bulle ↔ ligne du tableau, tri du
// tableau, transition quand on descend ou remonte d'une maille, table de
// pilotabilité en vue zoom.
(function () {
  // ---- Infobulle ----
  var bulle = null;
  function infobulle() {
    if (!bulle) {
      bulle = document.createElement("div");
      bulle.className = "cad-infobulle";
      bulle.setAttribute("role", "tooltip");
      document.body.appendChild(bulle);
    }
    return bulle;
  }
  function remplir(point) {
    var b = infobulle();
    var lignes = [];
    try { lignes = JSON.parse(point.getAttribute("data-lignes") || "[]"); } catch (e) { /* données illisibles */ }
    var html = '<div class="cad-infobulle-titre"></div><table>';
    lignes.forEach(function () { html += "<tr><th></th><td></td></tr>"; });
    html += '</table><div class="cad-infobulle-note"></div>';
    b.innerHTML = html;
    b.querySelector(".cad-infobulle-titre").textContent = point.getAttribute("data-titre") || "";
    var cellules = b.querySelectorAll("tr");
    lignes.forEach(function (l, i) {
      cellules[i].children[0].textContent = l[0];
      cellules[i].children[1].textContent = l[1];
    });
    var note = point.getAttribute("data-note") || "";
    var n = b.querySelector(".cad-infobulle-note");
    n.textContent = note;
    n.style.display = note ? "" : "none";
    var carte = point.closest(".cad-carte");
    b.dataset.sens = carte ? carte.dataset.sens : "";
    b.classList.add("cad-infobulle--visible");
  }
  function placer(x, y) {
    var b = infobulle();
    var w = b.offsetWidth, h = b.offsetHeight;
    var gauche = x + 16, haut = y + 14;
    if (gauche + w > window.innerWidth - 8) gauche = x - w - 16;
    if (haut + h > window.innerHeight - 8) haut = y - h - 14;
    b.style.left = Math.max(8, gauche) + "px";
    b.style.top = Math.max(8, haut) + "px";
  }
  function cacher() { if (bulle) bulle.classList.remove("cad-infobulle--visible"); }

  // ---- Surbrillance croisée ----
  function surligner(carte, code, actif) {
    if (!carte) return;
    var svg = carte.querySelector(".cad-svg");
    if (svg) svg.classList.toggle("cad-svg--survol", actif);
    carte.querySelectorAll('[data-code]').forEach(function (el) {
      if (el.getAttribute("data-code") === code) el.classList.toggle("cad-surligne", actif);
      else if (actif) el.classList.remove("cad-surligne");
    });
  }

  document.addEventListener("mouseover", function (e) {
    var point = e.target.closest && e.target.closest(".cad-point");
    if (point) {
      remplir(point);
      placer(e.clientX, e.clientY);
      surligner(point.closest(".cad-carte"), point.getAttribute("data-code"), true);
      return;
    }
    var ligne = e.target.closest && e.target.closest(".cad-tableau tbody tr");
    if (ligne) surligner(ligne.closest(".cad-carte"), ligne.getAttribute("data-code"), true);
  });
  document.addEventListener("mousemove", function (e) {
    if (bulle && bulle.classList.contains("cad-infobulle--visible") && e.target.closest && e.target.closest(".cad-point")) {
      placer(e.clientX, e.clientY);
    }
  });
  document.addEventListener("mouseout", function (e) {
    var depuis = e.target.closest && (e.target.closest(".cad-point") || e.target.closest(".cad-tableau tbody tr"));
    if (!depuis) return;
    var vers = e.relatedTarget;
    if (vers && depuis.contains(vers)) return;
    if (depuis.classList.contains("cad-point")) cacher();
    surligner(depuis.closest(".cad-carte"), depuis.getAttribute("data-code"), false);
  });
  // Clavier : la bulle suit le focus ; Entrée détaille
  document.addEventListener("focusin", function (e) {
    var point = e.target.closest && e.target.closest(".cad-point");
    if (!point) return;
    remplir(point);
    var r = point.getBoundingClientRect();
    placer(r.right, r.top);
    surligner(point.closest(".cad-carte"), point.getAttribute("data-code"), true);
  });
  document.addEventListener("focusout", function (e) {
    var point = e.target.closest && e.target.closest(".cad-point");
    if (!point) return;
    cacher();
    surligner(point.closest(".cad-carte"), point.getAttribute("data-code"), false);
  });
  document.addEventListener("keydown", function (e) {
    var point = e.target.closest && e.target.closest(".cad-point[role=button]");
    if (point && (e.key === "Enter" || e.key === " ")) { e.preventDefault(); point.dispatchEvent(new MouseEvent("click", { bubbles: true })); }
  });

  // ---- Tri du tableau ----
  document.addEventListener("click", function (e) {
    var bouton = e.target.closest && e.target.closest(".cad-tri");
    if (!bouton) return;
    var th = bouton.closest("th"), table = bouton.closest("table");
    var col = Array.prototype.indexOf.call(th.parentNode.children, th);
    var texte = bouton.dataset.type === "texte";
    var sens = th.getAttribute("aria-sort") === "descending" ? 1 : -1;  // 1er clic : décroissant
    if (texte && !th.hasAttribute("aria-sort")) sens = 1;
    table.querySelectorAll("th").forEach(function (h) { h.removeAttribute("aria-sort"); });
    th.setAttribute("aria-sort", sens > 0 ? "ascending" : "descending");
    var corps = table.tBodies[0];
    var lignes = Array.prototype.slice.call(corps.rows);
    lignes.sort(function (a, b) {
      var va = a.children[col].getAttribute("data-tri"), vb = b.children[col].getAttribute("data-tri");
      if (va === "" || va === null) return 1;
      if (vb === "" || vb === null) return -1;
      if (texte) return sens * va.localeCompare(vb, "fr");
      return sens * (parseFloat(va) - parseFloat(vb));
    });
    lignes.forEach(function (l) { corps.appendChild(l); });
  });

  // ---- Transition à la descente et à la remontée ----
  // Au clic, on note d'où part le mouvement ; quand Shiny a redessiné le
  // cadran (nouveau <svg>), ses bulles éclatent depuis le poste cliqué
  // (descente) ou se recomposent autour du poste d'où l'on revient (remontée).
  var attente = null;
  function sansAnimation() {
    return !Element.prototype.animate || window.matchMedia("(prefers-reduced-motion: reduce)").matches;
  }
  function centre(point) {
    var c = point && point.querySelector("circle");
    return c ? { x: parseFloat(c.getAttribute("cx")), y: parseFloat(c.getAttribute("cy")) } : null;
  }
  document.addEventListener("click", function (e) {
    if (!e.target.closest) return;
    var carte = e.target.closest(".cad-carte");
    if (!carte) return;
    var svg = carte.querySelector(".cad-svg");
    var point = e.target.closest(".cad-point[role=button]");
    var lien = e.target.closest(".cad-lien");
    var fil = e.target.closest(".cad-fil-lien");
    if (point || lien) {
      var code = point ? point.getAttribute("data-code") : lien.closest("tr").getAttribute("data-code");
      var p = point || carte.querySelector('.cad-point[data-code="' + code + '"]');
      attente = { sens: carte.dataset.sens, ancien: svg, type: "descente", origine: centre(p) };
      cacher();
    } else if (fil) {
      attente = { sens: carte.dataset.sens, ancien: svg, type: "remontee", code: fil.dataset.retour };
      cacher();
    }
  }, true);

  function animer(svg, a) {
    var points = svg.querySelectorAll(".cad-point");
    var etiquettes = svg.querySelectorAll(".cad-etiquette-g");
    var cible = a.type === "remontee" && a.code ? svg.querySelector('.cad-point[data-code="' + a.code + '"]') : null;
    var origine = a.type === "descente" ? a.origine : centre(cible);
    points.forEach(function (pt, i) {
      var c = centre(pt);
      if (!c) return;
      var depart;
      if (a.type === "descente" && origine) {
        depart = "translate(" + (origine.x - c.x) + "px, " + (origine.y - c.y) + "px) scale(0.15)";
      } else if (pt === cible) {
        depart = "scale(0.35)";
      } else if (origine) {
        // Remontée : les postes voisins convergent depuis le poste quitté
        depart = "translate(" + (origine.x - c.x) * 0.35 + "px, " + (origine.y - c.y) * 0.35 + "px) scale(0.6)";
      } else {
        depart = "scale(0.5)";
      }
      pt.style.transformOrigin = c.x + "px " + c.y + "px";
      pt.animate([{ transform: depart, opacity: 0 }, { transform: "none", opacity: 1 }],
                 { duration: 520, delay: Math.min(i * 25, 250), easing: "cubic-bezier(.22, .8, .24, 1)", fill: "backwards" });
    });
    etiquettes.forEach(function (et) {
      et.animate([{ opacity: 0 }, { opacity: 0, offset: 0.55 }, { opacity: 1 }], { duration: 650, fill: "backwards" });
    });
    if (cible) {
      cible.classList.add("cad-surligne");
      window.setTimeout(function () { cible.classList.remove("cad-surligne"); }, 1400);
    }
  }


  // ---- Table de pilotabilité en vue zoom ----
  // Ouverture depuis le bouton du cadran ; fermeture par le bouton, le fond
  // ou Échap ; le focus reste dans la vue et revient au bouton à la sortie.
  // Quand Shiny redessine la table (choix d'un niveau), les chapitres dépliés
  // et la position de défilement sont conservés.
  var pil = null;   // { zoom, declencheur }
  function pilOuvrir(bouton) {
    var zoom = document.getElementById(bouton.getAttribute("data-pil-ouvrir"));
    if (!zoom) return;
    pil = { zoom: zoom, declencheur: bouton };
    zoom.hidden = false;
    zoom.classList.remove("pil-zoom--fermeture");
    document.body.classList.add("pil-zoom-actif");
    var r = bouton.getBoundingClientRect();
    var panneau = zoom.querySelector(".pil-zoom-panneau");
    var pr = panneau.getBoundingClientRect();
    if (!sansAnimation() && panneau.animate) {
      var dx = r.left + r.width / 2 - (pr.left + pr.width / 2), dy = r.top + r.height / 2 - (pr.top + pr.height / 2);
      panneau.animate([{ transform: "translate(" + dx + "px," + dy + "px) scale(0.12)", opacity: 0 },
                       { transform: "none", opacity: 1 }],
                      { duration: 380, easing: "cubic-bezier(.22, .8, .24, 1)" });
    }
    var fermer = zoom.querySelector(".pil-zoom-fermer");
    if (fermer) fermer.focus({ preventScroll: true });
  }
  function pilFermer() {
    if (!pil) return;
    var p = pil;
    pil = null;
    document.body.classList.remove("pil-zoom-actif");
    var fin = function () { p.zoom.hidden = true; p.zoom.classList.remove("pil-zoom--fermeture"); };
    if (sansAnimation()) fin();
    else { p.zoom.classList.add("pil-zoom--fermeture"); window.setTimeout(fin, 230); }
    // Le bouton a pu être redessiné entre-temps : on retrouve son équivalent
    var b = document.body.contains(p.declencheur) ? p.declencheur
      : document.querySelector('[data-pil-ouvrir="' + p.zoom.id + '"]');
    if (b) b.focus({ preventScroll: true });
  }
  document.addEventListener("click", function (e) {
    if (!e.target.closest) return;
    var ouvrir = e.target.closest("[data-pil-ouvrir]");
    if (ouvrir) { pilOuvrir(ouvrir); return; }
    if (e.target.closest("[data-pil-fermer]")) { pilFermer(); return; }
    var tout = e.target.closest("[data-pil-tout]");
    if (tout) {
      var table = tout.closest(".pil-table");
      var ouvert = tout.getAttribute("data-pil-tout") === "ouvrir";
      if (table) table.querySelectorAll("details.pil-chapitre").forEach(function (d) { d.open = ouvert; });
    }
  });
  document.addEventListener("keydown", function (e) {
    if (!pil) return;
    if (e.key === "Escape") { e.preventDefault(); pilFermer(); return; }
    if (e.key === "Tab") {
      var focusables = Array.prototype.filter.call(
        pil.zoom.querySelectorAll("button, select, a[href], input, summary, [tabindex]:not([tabindex='-1'])"),
        function (el) { return !el.disabled && el.offsetParent !== null; });
      if (focusables.length === 0) return;
      var premier = focusables[0], dernier = focusables[focusables.length - 1];
      if (e.shiftKey && document.activeElement === premier) { e.preventDefault(); dernier.focus(); }
      else if (!e.shiftKey && document.activeElement === dernier) { e.preventDefault(); premier.focus(); }
    }
  });
  // Conserver dépliage, défilement et focus quand la table est redessinée
  function etatTable(sortie) {
    var panneau = sortie.closest(".pil-zoom-panneau");
    var ouverts = Array.prototype.map.call(sortie.querySelectorAll("details.pil-chapitre[open]"),
                                           function (d) { return d.getAttribute("data-code"); });
    var actif = document.activeElement;
    var focus = null;
    if (actif && sortie.contains(actif)) {
      var ligne = actif.closest("[data-code]");
      if (ligne) focus = { selecteur: (ligne.tagName === "DETAILS" ? "details.pil-chapitre" : ".pil-ligne--compte") +
                                      '[data-code="' + ligne.getAttribute("data-code") + '"]' };
    }
    return { sens: (sortie.querySelector(".pil-table") || {}).className, ouverts: ouverts,
             defil: panneau ? panneau.scrollTop : 0, focus: focus };
  }
  if (window.jQuery) {
    window.jQuery(document).on("shiny:value", function (e) {
      if (!e.target || !/table_pil$/.test(e.target.id)) return;
      var sortie = e.target;
      var avant = etatTable(sortie);
      window.setTimeout(function () {
        var table = sortie.querySelector(".pil-table");
        if (!table || table.className !== avant.sens) return;   // autre sens : on repart du haut
        avant.ouverts.forEach(function (code) {
          var d = sortie.querySelector('details.pil-chapitre[data-code="' + code + '"]');
          if (d) d.open = true;
        });
        var panneau = sortie.closest(".pil-zoom-panneau");
        if (panneau) panneau.scrollTop = avant.defil;
        if (avant.focus) {
          var l = sortie.querySelector(avant.focus.selecteur);
          var cible = l && (l.querySelector("select") || l);
          if (cible) cible.focus({ preventScroll: true });
        }
      }, 0);
    });
  }

  new MutationObserver(function () {
    if (!attente) return;
    var carte = document.querySelector('.cad-carte[data-sens="' + attente.sens + '"]');
    var svg = carte && carte.querySelector(".cad-svg");
    if (!svg || svg === attente.ancien) return;
    var a = attente;
    attente = null;
    if (!sansAnimation()) animer(svg, a);
  }).observe(document.documentElement, { childList: true, subtree: true });
})();
