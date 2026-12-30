// Export d'une rubrique en PDF — voir R/barre_contexte.R (bouton_export()).
//
// Le bouton d'export de l'en-tête ouvre une fenêtre :
// - à gauche, l'aperçu du document, page par page ;
// - à droite, trois menus :
//   · « Tuiles » : les tuiles de la rubrique, à cocher et à ordonner ; chaque
//     tuile se déplie sur ses propres réglages (commandes de la tuile, textes
//     « Comprendre », notes) ;
//   · « Toutes les tuiles » : réglages de la rubrique (période, unités,
//     groupe de comparaison…) et textes communs ;
//   · « Document » : format, orientation, disposition, page de titre…
// Les commandes de rubrique et de tuile sont des copies des vraies, rejouées
// sur l'original (outils de www/export_image.js, window.mblExport).
// La pagination est calculée ici : chaque bloc (tuile, synthèse, sources)
// est mesuré à la largeur de la page, puis rangé page par page sans être
// coupé ; un bloc plus haut qu'une page est réduit. Le PDF est produit par
// l'impression du navigateur (« Enregistrer au format PDF »), qui garde le
// texte net et sélectionnable.
(function () {
  var X = null; // outils partagés, lus à la première ouverture
  var MM = 96 / 25.4; // pixels CSS par millimètre
  var FORMATS = { a4: [210, 297], a3: [297, 420] };
  var MARGES = { normales: 14, etroites: 8 };
  var ESPACE = 14; // écart entre blocs, en pixels
  var TETE = 26, PIED = 22; // hauteur de l'en-tête et du pied de page
  var SECTIONS = { definition: "Définition", analyse: "Analyse", precautions: "Précautions de lecture" };
  var ICONE_REGLAGES = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" ' +
    'stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M4 7h9M17 7h3M4 17h3M11 17h9"/>' +
    '<circle cx="15" cy="7" r="2"/><circle cx="9" cy="17" r="2"/></svg>';
  var etat = null;

  function el(b, c, t) { return X.el(b, c, t); }

  // -------------------------------------------------------- tuiles de la page
  function sortieDe(e) { return document.getElementById(e.sortie); }
  // Ce qui s'exporte : les tuiles ; dans Recettes et dépenses, qui n'en a
  // pas, la mosaïque ou le tableau
  var SCENES = ".rd-scene:not(.rd-scene--vide), .rd-tableau-cadre";
  function selecteurDe(s) { return s && !s.querySelector(".ve-carte") ? SCENES : ".ve-carte"; }
  function cartesVisibles(s) {
    var l = s ? s.querySelectorAll(selecteurDe(s)) : [];
    var r = [];
    for (var i = 0; i < l.length; i++) {
      if (l[i].parentElement && l[i].parentElement.closest(".ve-carte")) continue; // tuile dans une tuile
      if (X.visible(l[i])) r.push(i);
    }
    return r;
  }
  function titreScene(c) {
    var s = c.closest(".shiny-html-output[id]");
    return X.texteNet(s && s.querySelector(".rd-fil")) || "Recettes et dépenses";
  }
  function titreCarte(c) {
    if (c && c.matches(SCENES)) return titreScene(c);
    var t = c && (c.querySelector(".ve-titre") || c.querySelector("h3"));
    if (t) {
      var copie = t.cloneNode(true);
      copie.querySelectorAll(".dirfi, .ve-image, button").forEach(function (n) { n.remove(); });
      var s = X.texteNet(copie);
      if (s) return s;
    }
    var svg = c && c.querySelector("svg[aria-label]");
    return svg ? svg.getAttribute("aria-label") : "Tuile";
  }
  function carteDe(e, t) { return X.trouverCarte({ sortie: e.sortie, selecteur: selecteurDe(sortieDe(e)), rang: t.rang, carteInitiale: t.initiale }); }

  // ------------------------------------------------------------ les blocs
  // Textes « Comprendre » de la tuile, repris du panneau
  function blocComprendre(carte, niveau) {
    var bulle = carte.querySelector(".dirfi-bulle");
    if (!bulle || niveau === "aucun") return null;
    var ids = niveau === "analyse" ? ["analyse"] : ["definition", "analyse", "precautions"];
    var b = el("div", "exp-comprendre");
    ids.forEach(function (id) {
      var sec = bulle.querySelector(".dirfi-section--" + id);
      if (!sec) return;
      var ps = sec.querySelectorAll(":scope > p");
      if (!ps.length) return;
      var d = el("div", "exp-comprendre-section");
      if (ids.length > 1) d.appendChild(el("p", "exp-comprendre-titre", SECTIONS[id]));
      ps.forEach(function (p) { d.appendChild(el("p", null, X.texteNet(p))); });
      b.appendChild(d);
    });
    return b.children.length ? b : null;
  }

  function blocTuile(e, t) {
    var carte = carteDe(e, t);
    if (!carte) return null;
    var copie = X.copierElement(carte, true);
    // La mosaïque garde son propre style : ses cases s'y placent en absolu
    if (!carte.matches(SCENES)) copie.classList.add("exi-carte");
    copie.querySelectorAll(".dirfi-bulle").forEach(function (n) { n.remove(); });
    var cadre = el("div", "exi-cadre exi-sans-question exp-bloc exp-bloc--tuile" +
      (t.notes ? "" : " exi-sans-notes"));
    if (carte.matches(SCENES)) {
      // Titre et total, placés hors de la mosaïque dans la page
      var tete = el("div", "exp-scene-tete");
      tete.appendChild(el("h3", "ve-titre", titreScene(carte)));
      var total = sortieDe(e).querySelector(".rd-total");
      if (total) tete.appendChild(el("span", null, X.texteNet(total)));
      cadre.appendChild(tete);
    }
    cadre.appendChild(X.envelopper(carte, copie));
    var comp = t.comprendre ? blocComprendre(carte, e.doc.textes) : null;
    if (comp) cadre.appendChild(comp);
    return cadre;
  }

  function blocCopie(source, classe) {
    if (!source) return null;
    var c = X.copierElement(source, true);
    c.querySelectorAll("details").forEach(function (d) { d.open = true; });
    var b = el("div", "exp-bloc " + classe);
    b.appendChild(c);
    return b;
  }

  function blocTitre(e, sommaire) {
    var b = el("div", "exp-bloc exp-titre");
    b.appendChild(el("p", "exp-titre-marque", "Mon budget local"));
    b.appendChild(el("h1", null, e.ctx.nom || "Collectivité"));
    b.appendChild(el("p", "exp-titre-rubrique", [e.ctx.rubrique, e.ctx.periode].filter(Boolean).join(" · ")));
    if (e.ctx.description) b.appendChild(el("p", "exp-titre-description", e.ctx.description));
    if (sommaire && sommaire.length) {
      var ol = el("ol", "exp-sommaire");
      sommaire.forEach(function (s) {
        var li = el("li");
        li.appendChild(el("span", "exp-sommaire-titre", s.titre));
        li.appendChild(el("span", "exp-sommaire-page", s.page ? String(s.page) : ""));
        ol.appendChild(li);
      });
      b.appendChild(el("p", "exp-sommaire-tete", "Sommaire"));
      b.appendChild(ol);
    }
    var date = new Date().toLocaleDateString("fr-FR", { day: "numeric", month: "long", year: "numeric" });
    b.appendChild(el("p", "exp-titre-date", "Document édité le " + date + ", d'après les données de la DGFiP et de l'OFGL."));
    return b;
  }

  // ------------------------------------------------------------- la page
  function dimensions(d) {
    var f = FORMATS[d.format];
    var l = d.orientation === "paysage" ? f[1] : f[0];
    var h = d.orientation === "paysage" ? f[0] : f[1];
    var m = MARGES[d.marges];
    return {
      largeurMm: l, hauteurMm: h, margeMm: m,
      utile: Math.floor((l - 2 * m) * MM),
      // corps de page : hauteur utile moins en-tête et pied, avec une marge
      // de sûreté pour les arrondis de l'impression
      corps: Math.floor((h - 2 * m) * MM) - TETE - PIED - 6
    };
  }

  // Blocs du document, mesurés à leur largeur dans la page
  function construireBlocs(e, dim) {
    var d = e.doc;
    var s = sortieDe(e);
    var blocs = [];
    var colonnes = d.colonnes === 2 && d.disposition !== "page" ? 2 : 1;
    var largeurTuile = colonnes === 2 ? Math.floor((dim.utile - ESPACE) / 2) : dim.utile;
    if (d.bref) {
      var br = blocCopie(X.premierVisible(s, ".mbl-en-bref"), "exp-bloc--bref");
      if (br) blocs.push({ type: "plein", noeud: br });
    }
    e.tuiles.forEach(function (t) {
      if (!t.coche) return;
      var b = blocTuile(e, t);
      if (b) blocs.push({ type: "tuile", noeud: b, titre: t.titre });
    });
    if (d.sources) {
      var so = blocCopie(X.premierVisible(s, ".ve-sources"), "exp-bloc--sources");
      if (so) blocs.push({ type: "plein", noeud: so });
    }
    // Mesure : hors écran, à la largeur réelle
    var mesure = el("div", "exp-mesure ve");
    document.body.appendChild(mesure);
    blocs.forEach(function (b) {
      b.largeur = b.type === "tuile" ? largeurTuile : dim.utile;
      b.noeud.style.width = b.largeur + "px";
      mesure.appendChild(b.noeud);
    });
    blocs.forEach(function (b) {
      b.hauteur = b.noeud.offsetHeight;
      b.zoom = b.hauteur > dim.corps ? dim.corps / b.hauteur : 1;
      if (b.zoom < 1) { b.noeud.style.zoom = b.zoom; b.hauteur = dim.corps; }
    });
    mesure.remove();
    return { blocs: blocs, colonnes: colonnes };
  }

  // Rangement page par page ; deux colonnes : les tuiles vont par rangées
  function paginer(e, dim, r) {
    var pages = [], page = null, haut = 0;
    function nouvelle() { page = []; pages.push(page); haut = 0; }
    function placer(rangee, h) {
      if (!page || (page.length && haut + ESPACE + h > dim.corps) || (e.doc.disposition === "page" && page.length)) nouvelle();
      haut += (page.length ? ESPACE : 0) + h;
      page.push(rangee);
    }
    var attente = null;
    r.blocs.forEach(function (b) {
      if (b.type === "tuile" && r.colonnes === 2) {
        if (attente) { placer([attente, b], Math.max(attente.hauteur, b.hauteur)); attente = null; }
        else attente = b;
        return;
      }
      if (attente) { placer([attente], attente.hauteur); attente = null; }
      placer([b], b.hauteur);
    });
    if (attente) placer([attente], attente.hauteur);
    return pages;
  }

  function feuille(e, dim, numero, total, contenu) {
    var f = el("section", "exp-feuille ve");
    f.style.width = dim.largeurMm + "mm";
    f.style.height = (dim.hauteurMm - 0.4) + "mm";
    f.style.padding = dim.margeMm + "mm";
    var tete = el("div", "exp-tete");
    tete.style.height = TETE + "px";
    tete.appendChild(el("span", "exp-tete-nom", e.ctx.nom));
    tete.appendChild(el("span", null, [e.ctx.rubrique, e.ctx.periode].filter(Boolean).join(" · ")));
    var corps = el("div", "exp-corps");
    contenu.forEach(function (n) { corps.appendChild(n); });
    var pied = el("div", "exp-pied");
    pied.style.height = PIED + "px";
    pied.appendChild(el("span", null, "Mon budget local · DGFiP, OFGL"));
    pied.appendChild(el("span", null, "Page " + numero + " sur " + total));
    f.appendChild(tete);
    f.appendChild(corps);
    f.appendChild(pied);
    return f;
  }

  function rangee(r) {
    var div = el("div", "exp-rangee" + (r.length > 1 || r[0].type === "tuile" && etat.doc.colonnes === 2 && etat.doc.disposition !== "page" ? " exp-rangee--2" : ""));
    r.forEach(function (b) { b.noeud.style.width = ""; div.appendChild(b.noeud); });
    return div;
  }

  // Document complet : liste de feuilles
  function composer(e) {
    var dim = dimensions(e.doc);
    var r = construireBlocs(e, dim);
    var pages = paginer(e, dim, r);
    var decalage = e.doc.titre ? 1 : 0;
    var total = pages.length + decalage;
    var feuilles = [];
    if (e.doc.titre) {
      var sommaire = [];
      pages.forEach(function (p, k) {
        p.forEach(function (rg) { rg.forEach(function (b) { if (b.titre) sommaire.push({ titre: b.titre, page: k + 1 + decalage }); }); });
      });
      var t = blocTitre(e, sommaire);
      feuilles.push(feuille(e, dim, 1, total, [t]));
    }
    pages.forEach(function (p, k) {
      feuilles.push(feuille(e, dim, k + 1 + decalage, total, p.map(rangee)));
    });
    if (!feuilles.length) {
      var vide = el("p", "exp-vide", "Aucune tuile sélectionnée.");
      feuilles.push(feuille(e, dim, 1, 1, [vide]));
    }
    return { dim: dim, feuilles: feuilles, nbTuiles: r.blocs.filter(function (b) { return b.type === "tuile"; }).length };
  }

  // ------------------------------------------------------------- aperçu
  function dessinerApercu(e) {
    var doc = composer(e);
    e.dernier = doc;
    var largeurPx = doc.dim.largeurMm * MM;
    var place = e.apercu.clientWidth - 40;
    var echelle = Math.min(1, place / largeurPx);
    var defil = e.apercu.scrollTop;
    e.apercu.innerHTML = "";
    doc.feuilles.forEach(function (f) {
      var boite = el("div", "exp-apercu-page");
      var ech = el("div", "exp-apercu-echelle");
      ech.style.transform = "scale(" + echelle + ")";
      ech.style.width = largeurPx + "px";
      ech.appendChild(f);
      boite.appendChild(ech);
      e.apercu.appendChild(boite);
      boite.style.width = Math.ceil(largeurPx * echelle) + "px";
      boite.style.height = Math.ceil(f.offsetHeight * echelle) + "px";
    });
    e.apercu.scrollTop = defil;
    var n = doc.feuilles.length;
    e.message.textContent = doc.nbTuiles + (doc.nbTuiles > 1 ? " tuiles" : " tuile") + ", " + n + (n > 1 ? " pages" : " page") + ".";
  }

  // -------------------------------------------------------------- menus
  function boutonIcone(texte, titre, action) {
    var b = el("button", "exp-mini", texte);
    b.type = "button";
    b.title = titre;
    b.setAttribute("aria-label", titre);
    b.setAttribute("data-exp-action", action);
    return b;
  }

  function construireMenus(e) {
    var r = e.reglages;
    var defil = r.scrollTop;
    var ouverts = Object.assign(X.noterOuverts(e), e.ouverts || {});
    e.ouverts = null;
    r.innerHTML = "";
    e.miroirs = [];
    var d = e.doc;

    // Tuiles : choix, ordre, réglages propres
    var mT = X.menu("Tuiles");
    var tous = el("div", "exp-tous");
    tous.appendChild(boutonIcone("Toutes", "Cocher toutes les tuiles", "toutes"));
    tous.appendChild(boutonIcone("Aucune", "Décocher toutes les tuiles", "aucune"));
    mT.appendChild(tous);
    var liste = el("ol", "exp-liste");
    e.tuiles.forEach(function (t, k) {
      var li = el("li", "exp-tuile" + (t.coche ? "" : " exp-tuile--off"));
      li.dataset.expTuile = k;
      var tete = el("div", "exp-tuile-tete");
      var lab = el("label", "exp-tuile-nom");
      var c = el("input", "mbl-case");
      c.type = "checkbox";
      c.checked = t.coche;
      c.setAttribute("data-exp-champ", "coche");
      lab.appendChild(c);
      var nom = el("span", null, t.titre);
      nom.title = t.titre;
      lab.appendChild(nom);
      tete.appendChild(lab);
      var haut = boutonIcone("↑", "Monter la tuile", "monter");
      haut.disabled = k === 0;
      var bas = boutonIcone("↓", "Descendre la tuile", "descendre");
      bas.disabled = k === e.tuiles.length - 1;
      var regl = boutonIcone("", "Réglages de cette tuile", "deplier");
      regl.innerHTML = ICONE_REGLAGES;
      regl.setAttribute("aria-expanded", t.ouvert ? "true" : "false");
      tete.appendChild(haut);
      tete.appendChild(bas);
      tete.appendChild(regl);
      li.appendChild(tete);
      if (t.ouvert) {
        var det = el("div", "exp-tuile-reglages");
        var vus = {};
        X.COMMANDES_TUILE.forEach(function (cmd) {
          if (cmd.libelle && vus[cmd.libelle]) return;
          var m = X.miroir(e, function () { return X.premierVisible(carteDe(e, t), cmd.sel); });
          if (!m) return;
          if (cmd.libelle) vus[cmd.libelle] = true;
          det.appendChild(X.ligne(cmd.libelle || null, m, cmd.libelle ? null : "exi-ligne-bloc"));
        });
        var carte = carteDe(e, t);
        if (carte && carte.querySelector(".dirfi-bulle")) {
          det.appendChild(X.ligne("Textes « Comprendre »", caseTuile(t, "comprendre")));
        }
        if (carte && carte.querySelector(X.NOTES)) det.appendChild(X.ligne("Notes et précisions", caseTuile(t, "notes")));
        if (det.children.length === 0) det.appendChild(el("p", "exi-astuce", "Cette tuile n'a pas de réglage propre."));
        li.appendChild(det);
      }
      liste.appendChild(li);
    });
    mT.appendChild(liste);
    r.appendChild(mT);

    // Toutes les tuiles : réglages de la rubrique et textes communs
    var mR = X.menu("Toutes les tuiles");
    var entete = X.trouverEntete({ sortie: e.sortie }, carteDe(e, e.tuiles[0] || {}));
    var periode = X.miroir(e, function () { var h = X.trouverEntete({ sortie: e.sortie }, null); return h && h.querySelector(".mbl-periode-panneau"); });
    if (periode) mR.appendChild(X.ligne("Période", periode, "exi-ligne-bloc"));
    else {
      var exercice = X.miroir(e, function () {
        var h = X.trouverEntete({ sortie: e.sortie }, null); return h && h.querySelector(".mbl-pastille-annee:not(.mbl-periode)");
      });
      if (exercice) mR.appendChild(X.ligne("Exercice", exercice));
    }
    var affichage = X.miroir(e, function () { var h = X.trouverEntete({ sortie: e.sortie }, null); return h && h.querySelector(".mbl-affichage-menu"); });
    if (affichage) mR.appendChild(affichage);
    var groupe = X.miroir(e, function () { return X.premierVisible(sortieDe(e), ".cmp-segments"); });
    if (groupe) mR.appendChild(X.ligne("Comparer avec", groupe, "exi-ligne-bloc"));
    if (e.tuiles.some(function (t) { var c = carteDe(e, t); return c && c.querySelector(".dirfi-bulle"); })) {
      mR.appendChild(X.ligne("Textes « Comprendre »", X.segments(
        { aucun: "Aucun", analyse: "Analyse", complet: "Complets" }, d.textes,
        function (v) { d.textes = v; planifier(e); })));
    }
    mR.appendChild(X.ligne("Notes et précisions", X.caseMenu(e.tuiles.every(function (t) { return t.notes; }), function (v) {
      e.tuiles.forEach(function (t) { t.notes = v; }); rafraichir(e);
    })));
    r.appendChild(mR);

    // Document
    var mD = X.menu("Document");
    mD.appendChild(X.ligne("Format", X.segments({ a4: "A4", a3: "A3" }, d.format, function (v) { d.format = v; planifier(e); })));
    mD.appendChild(X.ligne("Orientation", X.segments({ portrait: "Portrait", paysage: "Paysage" }, d.orientation,
      function (v) { d.orientation = v; planifier(e); })));
    mD.appendChild(X.ligne("Disposition", X.segments({ suite: "À la suite", page: "Une par page" }, d.disposition,
      function (v) { d.disposition = v; rafraichir(e); })));
    if (d.disposition !== "page") {
      mD.appendChild(X.ligne("Colonnes", X.segments({ 1: "Une", 2: "Deux" }, String(d.colonnes),
        function (v) { d.colonnes = +v; planifier(e); })));
    }
    mD.appendChild(X.ligne("Marges", X.segments({ normales: "Normales", etroites: "Étroites" }, d.marges,
      function (v) { d.marges = v; planifier(e); })));
    mD.appendChild(X.ligne("Page de titre et sommaire", X.caseMenu(d.titre, function (v) { d.titre = v; planifier(e); })));
    if (X.premierVisible(sortieDe(e), ".mbl-en-bref")) {
      mD.appendChild(X.ligne("Synthèse « En bref »", X.caseMenu(d.bref, function (v) { d.bref = v; planifier(e); })));
    }
    if (X.premierVisible(sortieDe(e), ".ve-sources")) {
      mD.appendChild(X.ligne("Sources", X.caseMenu(d.sources, function (v) { d.sources = v; planifier(e); })));
    }
    r.appendChild(mD);

    e.miroirs.forEach(function (m, k) {
      m.copie.querySelectorAll("details").forEach(function (dd) {
        if (ouverts[k + ":" + (X.chemin(m.copie, dd) || []).join(".")]) dd.open = true;
      });
    });
    r.scrollTop = defil;
  }

  function caseTuile(t, champ) {
    var c = X.caseMenu(t[champ], function (v) { t[champ] = v; planifier(etat); });
    return c;
  }

  // Actions de la liste des tuiles
  function agirListe(e, ev) {
    var li = ev.target.closest("[data-exp-tuile]");
    if (!li || ev.target.closest("[data-exi-miroir]")) return false;
    var k = +li.dataset.expTuile;
    var t = e.tuiles[k];
    if (ev.type === "change" && ev.target.getAttribute("data-exp-champ") === "coche") {
      t.coche = ev.target.checked;
      li.classList.toggle("exp-tuile--off", !t.coche);
      planifier(e);
      return true;
    }
    if (ev.type !== "click") return false;
    var b = ev.target.closest("[data-exp-action]");
    if (!b) return false;
    var a = b.getAttribute("data-exp-action");
    if (a === "monter" && k > 0) e.tuiles.splice(k - 1, 0, e.tuiles.splice(k, 1)[0]);
    else if (a === "descendre" && k < e.tuiles.length - 1) e.tuiles.splice(k + 1, 0, e.tuiles.splice(k, 1)[0]);
    else if (a === "deplier") t.ouvert = !t.ouvert;
    rafraichir(e);
    return true;
  }

  // ---------------------------------------------------------- mise à jour
  function planifier(e) {
    if (!e) return;
    window.clearTimeout(e.minuteur);
    e.minuteur = window.setTimeout(function () { if (etat === e) rafraichir(e); }, 120);
  }

  // Liste des tuiles : mise à jour après un recalcul de la rubrique (les
  // rangs changent si une tuile apparaît ou disparaît), choix conservés
  function synchroniser(e) {
    var s = sortieDe(e);
    if (!s) return false;
    var rangs = cartesVisibles(s);
    if (!rangs.length) return false;
    var toutes = s.querySelectorAll(selecteurDe(s));
    var anciens = {};
    e.tuiles.forEach(function (t, k) { anciens[t.titre] = { t: t, ordre: k }; });
    var nouvelles = rangs.map(function (rang, k) {
      var titre = titreCarte(toutes[rang]);
      var a = anciens[titre];
      if (a) { a.t.rang = rang; a.t.initiale = toutes[rang]; return { t: a.t, ordre: a.ordre }; }
      return { t: { rang: rang, initiale: toutes[rang], titre: titre, coche: true, comprendre: true, notes: true, ouvert: false },
               ordre: 1000 + k };
    });
    // Tuile retournée (autre face) : même titre, rang différent, déjà traitée
    nouvelles.sort(function (a, b) { return a.ordre - b.ordre; });
    e.tuiles = nouvelles.map(function (n) { return n.t; });
    return true;
  }

  function rafraichir(e) {
    if (!synchroniser(e)) return; // rubrique en cours de calcul
    var entete = X.trouverEntete({ sortie: e.sortie }, null);
    e.ctx = X.contexte(entete, null);
    var desc = entete && entete.querySelector(".mbl-contexte-sous-titre, .ve-sous-titre");
    e.ctx.description = desc ? X.texteNet(desc) : "";
    construireMenus(e);
    dessinerApercu(e);
  }

  // ------------------------------------------------------------ ouverture
  function ouvrir(bouton) {
    X = window.mblExport;
    if (!X) { window.print(); return; }
    if (etat) fermer();
    var sortie = bouton.closest(".shiny-html-output[id]");
    if (!sortie) { window.print(); return; }
    var page = bouton.closest(".mbl-page") || document.body;

    var fond = el("div", "exi-fond exp-fond");
    var fenetre = el("div", "exi-fenetre exp-fenetre");
    fenetre.setAttribute("role", "dialog");
    fenetre.setAttribute("aria-modal", "true");
    fenetre.setAttribute("aria-label", "Exporter en PDF");
    var tete = el("div", "exi-tete");
    tete.appendChild(el("h2", null, "Exporter en PDF"));
    var fermerBtn = el("button", "exi-fermer");
    fermerBtn.type = "button";
    fermerBtn.setAttribute("aria-label", "Fermer");
    fermerBtn.title = "Fermer (Échap)";
    fermerBtn.innerHTML = X.ICONE_X;
    tete.appendChild(fermerBtn);
    var corps = el("div", "exi-corps");
    var apercu = el("div", "exi-apercu exp-apercu");
    var reglages = el("div", "exi-reglages");
    corps.appendChild(apercu);
    corps.appendChild(reglages);
    var pied = el("div", "exi-pied");
    var message = el("p", "exi-message");
    message.setAttribute("role", "status");
    var annuler = el("button", "exi-annuler", "Fermer");
    annuler.type = "button";
    var valider = el("button", "exi-valider exp-valider", "Imprimer en PDF");
    valider.type = "button";
    valider.title = "Ouvre l'impression. Choisissez « Enregistrer au format PDF » comme destination.";
    pied.appendChild(message);
    pied.appendChild(annuler);
    pied.appendChild(valider);
    fenetre.appendChild(tete);
    fenetre.appendChild(corps);
    fenetre.appendChild(pied);
    fond.appendChild(fenetre);
    page.appendChild(fond);
    document.body.classList.add("exi-actif");

    etat = {
      fond: fond, sortie: sortie.id, apercu: apercu, reglages: reglages, message: message, bouton: bouton,
      miroirs: [], tuiles: [],
      doc: { format: "a4", orientation: "portrait", disposition: "suite", colonnes: 1, marges: "normales",
             titre: true, bref: true, sources: true, textes: "analyse" }
    };
    var e = etat;
    e.planifier = planifier;
    rafraichir(e);

    ["click", "change", "input"].forEach(function (type) {
      reglages.addEventListener(type, function (ev) {
        if (agirListe(e, ev) || X.agir(e, ev)) ev.stopPropagation();
      });
    });
    var s = sortieDe(e);
    if (s && window.MutationObserver) {
      e.observateur = new MutationObserver(function (liste) {
        // Les mesures de l'aperçu touchent aussi la page : ignorées
        if (liste.every(function (m) { return m.target.closest && m.target.closest(".exp-mesure, .exi-fond"); })) return;
        planifier(e);
      });
      e.observateur.observe(s, { childList: true, subtree: true, attributes: true,
                                 attributeFilter: ["class", "aria-pressed", "hidden", "disabled"] });
    }
    fermerBtn.focus({ preventScroll: true });
  }

  function fermer() {
    if (!etat) return;
    var e = etat;
    if (e.observateur) e.observateur.disconnect();
    window.clearTimeout(e.minuteur);
    e.fond.remove();
    document.body.classList.remove("exi-actif");
    var sortie = sortieDe(e);
    if (sortie) sortie.querySelectorAll("details.mbl-affichage[open], details.mbl-periode[open], details.sf-comparer[open]")
      .forEach(function (d) { d.removeAttribute("open"); });
    etat = null;
    if (e.bouton && e.bouton.isConnected) e.bouton.focus({ preventScroll: true });
  }

  // iPhone et iPad : l'aperçu est dessiné après l'événement « afterprint »,
  // les feuilles doivent donc rester en place un moment
  var IOS = /iPhone|iPad|iPod/.test(navigator.userAgent) ||
    (/Macintosh/.test(navigator.userAgent) && navigator.maxTouchPoints > 1);
  var nettoyerImpression = null; // retrait des feuilles de l'impression précédente

  // Impression : les feuilles seules, format et orientation imposés
  function imprimer() {
    var e = etat;
    if (!e || !e.ctx) return; // rubrique en cours de calcul
    if (nettoyerImpression) nettoyerImpression();
    var doc = composer(e);
    var racine = el("div", "exp-impression");
    racine.id = "exp-impression";
    doc.feuilles.forEach(function (f) { racine.appendChild(f); });
    var style = el("style");
    style.id = "exp-impression-page";
    style.textContent = "@page { size: " + doc.dim.largeurMm + "mm " + doc.dim.hauteurMm + "mm; margin: 0; }";
    document.head.appendChild(style);
    document.body.appendChild(racine);
    document.body.classList.add("exp-imprime");
    var titreAvant = document.title;
    document.title = ["Mon budget local", e.ctx.nom, e.ctx.rubrique].filter(Boolean).join(" - ");
    var retrait = null;
    function nettoyer() {
      window.clearTimeout(retrait);
      window.removeEventListener("afterprint", apres);
      nettoyerImpression = null;
      racine.remove();
      style.remove();
      document.body.classList.remove("exp-imprime");
      document.title = titreAvant;
    }
    function apres() {
      if (!IOS) { nettoyer(); return; }
      window.clearTimeout(retrait);
      retrait = window.setTimeout(nettoyer, 60000);
    }
    nettoyerImpression = nettoyer;
    window.addEventListener("afterprint", apres);
    e.message.textContent = "Dans la fenêtre d'impression, choisissez « Enregistrer au format PDF ».";
    window.setTimeout(function () { window.print(); }, 50);
  }

  document.addEventListener("click", function (ev) {
    var t = ev.target;
    if (!t.closest) return;
    var b = t.closest(".mbl-export");
    if (b && !b.closest(".exi-fond")) {
      ev.preventDefault();
      ev.stopPropagation();
      ouvrir(b);
      return;
    }
    if (!etat) return;
    if (t.closest(".exp-fond .exi-fermer") || t.closest(".exp-fond .exi-annuler") || t === etat.fond) { fermer(); return; }
    if (t.closest(".exp-valider")) { imprimer(); return; }
    if (t.closest(".exp-apercu")) { ev.preventDefault(); ev.stopPropagation(); }
  }, true);
  document.addEventListener("click", function (ev) {
    if (!etat || !ev.target.closest) return;
    var a = ev.target.closest(".exp-tous [data-exp-action]");
    if (!a) return;
    var v = a.getAttribute("data-exp-action") === "toutes";
    etat.tuiles.forEach(function (t) { t.coche = v; });
    rafraichir(etat);
  }, true);
  document.addEventListener("keydown", function (ev) {
    if (etat && ev.key === "Escape") { ev.preventDefault(); fermer(); }
  });
  window.addEventListener("resize", function () { if (etat) planifier(etat); });
})();
