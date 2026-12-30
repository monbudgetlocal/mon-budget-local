// Rubrique « Impôts locaux » (et « Fiscalité » du mode pro), sans aller-retour
// avec le serveur :
//   - tuile « Quels impôts lui rapportent le plus ? » : année, tri, défilement
//     interne ;
//   - tuile « Comment se répartissent ses impôts ? » : année, anneau des
//     quatre catégories, détail d'une catégorie au clic ; bascule animée vers
//     les évolutions (barres empilées) et retour ;
//   - tuile « Qui paie ses impôts ? » : année, catégories retenues, anneau ;
//     même bascule vers les évolutions (barres empilées par type de
//     contribuable, dessinées ici selon les catégories retenues).
(function () {
  function cadreDe(carte) {
    return carte.querySelector(".il-palmares-cadre");
  }
  function anneeVisible(carte) {
    return carte.querySelector(".il-palmares-annee-bloc:not([hidden])");
  }

  // Listes défilantes : hauteur de quatre lignes exactement (mesurée, pour
  // rester juste quand un libellé passe sur deux lignes), la suite au défilement
  var LIGNES_VISIBLES = 4;
  function limiterLignes(conteneur, lignes, nombre) {
    var n = nombre || LIGNES_VISIBLES;
    if (!conteneur || conteneur.offsetParent === null) return;
    if (lignes.length <= n) { conteneur.style.maxHeight = ""; return; }
    var haut = conteneur.getBoundingClientRect().top - conteneur.scrollTop;
    var h = lignes[n].getBoundingClientRect().top - haut;
    if (h > 0) conteneur.style.maxHeight = Math.ceil(h) + "px";
  }

  // Flèche : vers le bas tant qu'il reste des lignes, vers le haut au bout
  function majFleche(carte) {
    var cadre = cadreDe(carte);
    if (!cadre) return;
    var d = cadre.querySelector(".il-palmares-defile");
    if (d.clientHeight === 0) return; // rubrique masquée : on attendra le survol
    var bloc = anneeVisible(carte);
    if (bloc) limiterLignes(d, bloc.querySelectorAll(".il-palmares-ligne"));
    var bout = d.scrollTop + d.clientHeight >= d.scrollHeight - 4;
    cadre.classList.toggle("il-au-bout", bout);
    cadre.classList.toggle("il-tout-visible", d.scrollHeight <= d.clientHeight + 4);
    var b = cadre.querySelector(".il-palmares-suite");
    var t = b.querySelector(".il-palmares-suite-texte");
    t.textContent = bout ? "Revenir en haut" : "Voir la suite";
    b.setAttribute("aria-label", bout ? "Revenir au début du classement" : "Voir la suite du classement");
  }

  // Tri : par montant (décroissant) ou par catégorie, puis montant
  function trier(carte, mode) {
    carte.querySelectorAll(".il-palmares-liste").forEach(function (liste) {
      var lignes = Array.prototype.slice.call(liste.children);
      lignes.sort(function (a, b) {
        if (mode === "categorie") {
          var r = (+a.dataset.rangBloc) - (+b.dataset.rangBloc);
          if (r !== 0) return r;
        }
        return (+b.dataset.montant) - (+a.dataset.montant);
      });
      var precedent = null;
      lignes.forEach(function (li) {
        li.classList.toggle("il-debut-bloc", mode === "categorie" && li.dataset.rangBloc !== precedent);
        precedent = li.dataset.rangBloc;
        liste.appendChild(li);
      });
    });
    carte.querySelectorAll(".il-palmares-tri button").forEach(function (b) {
      b.setAttribute("aria-pressed", b.dataset.tri === mode ? "true" : "false");
    });
    var d = carte.querySelector(".il-palmares-defile");
    d.scrollTo({ top: 0 });
    majFleche(carte);
  }

  // Sélecteur d'année propre à chaque tuile
  document.addEventListener("change", function (e) {
    var sel = e.target.closest(".il-palmares-annee");
    if (!sel) return;
    var carte = sel.closest(".ve-carte");
    carte.querySelectorAll("[data-annee]").forEach(function (el) {
      el.hidden = el.dataset.annee !== sel.value;
    });
    if (carte.classList.contains("il-carte-contribuables")) {
      dessinerContribuables(carte);
      return;
    }
    if (carte.classList.contains("il-carte-categories")) {
      dessinerCategories(carte);
      return;
    }
    carte.querySelector(".il-palmares-defile").scrollTo({ top: 0, behavior: "auto" });
    majFleche(carte);
  });

  // ---- Tuile « Quels taux vote-t-elle ? » : un panneau par impôt ---------
  document.addEventListener("change", function (e) {
    var sel = e.target.closest(".il-taux-impot");
    if (!sel) return;
    var carte = sel.closest(".ve-carte");
    var calme = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)").matches;
    carte.querySelectorAll(".il-taux-panneau").forEach(function (p) {
      var voir = p.dataset.impot === sel.value;
      p.hidden = !voir;
      if (voir && !calme) {
        p.classList.remove("il-entree");
        void p.offsetWidth;
        p.classList.add("il-entree");
      }
    });
  });

  // ---- Tuile « Qui paie ses impôts ? » -----------------------------------
  var NS_SVG = "http://www.w3.org/2000/svg";
  var R = 15.9155; // circonférence 100 : les longueurs d'arc sont des pourcentages

  function donneesDe(carte) {
    if (!carte._donnees) {
      try { carte._donnees = JSON.parse(carte.dataset.donnees); } catch (err) { carte._donnees = null; }
    }
    return carte._donnees;
  }
  function format(x, u) {
    return (x / u.diviseur).toLocaleString("fr-FR", {
      minimumFractionDigits: u.decimales, maximumFractionDigits: u.decimales
    }) + "\u00a0" + u.libelle;
  }
  function formatPct(x) {
    return x.toLocaleString("fr-FR", { minimumFractionDigits: 1, maximumFractionDigits: 1 }) + "\u00a0%";
  }
  function cercle(couleur, longueur, decalage, largeur) {
    var c = document.createElementNS(NS_SVG, "circle");
    c.setAttribute("cx", "21");
    c.setAttribute("cy", "21");
    c.setAttribute("r", R);
    c.setAttribute("fill", "none");
    c.setAttribute("stroke", couleur);
    c.setAttribute("stroke-width", largeur || 6.5);
    if (longueur !== undefined) {
      c.setAttribute("stroke-dasharray", longueur + " " + (100 - longueur));
      c.setAttribute("stroke-dashoffset", 25 - decalage);
    }
    return c;
  }

  function dessinerContribuables(carte, animer) {
    var d = donneesDe(carte);
    if (!d) return;
    var annee = carte.querySelector(".il-palmares-annee").value;
    var retenus = {};
    carte.querySelectorAll(".il-contrib-filtres button").forEach(function (b) {
      retenus[b.dataset.bloc] = b.getAttribute("aria-pressed") === "true";
    });
    var lignes = (d.annees[annee] || []).filter(function (l) { return retenus[l.b]; });
    var parType = {}, total = 0, negatifs = [], totalNegatif = 0;
    lignes.forEach(function (l) {
      if (l.m > 0) {
        (parType[l.t] = parType[l.t] || []).push(l);
        total += l.m;
      } else if (l.m < 0) {
        negatifs.push(l);
        totalNegatif += l.m;
      }
    });

    var zone = carte.querySelector(".il-donut");
    var legende = carte.querySelector(".il-contrib-legende");
    var note = carte.querySelector(".il-contrib-note");
    zone.innerHTML = "";
    legende.innerHTML = "";
    var svg = document.createElementNS(NS_SVG, "svg");
    svg.setAttribute("viewBox", "0 0 42 42");
    svg.appendChild(cercle("#f1ebe2"));
    var defs = document.createElementNS(NS_SVG, "defs");
    svg.appendChild(defs);
    var cumul = 0, sources = [], avecEstime = false;
    // Types rangés par montant décroissant : l'anneau et la légende commencent
    // par le plus gros contributeur
    var somme_ = function (t) { return (parType[t.id] || []).reduce(function (a, x) { return a + x.m; }, 0); };
    d.types.slice().sort(function (a, b) { return somme_(b) - somme_(a); }).forEach(function (t) {
      var l = parType[t.id];
      if (!l) return;
      var somme = l.reduce(function (a, x) { return a + x.m; }, 0);
      var estime = l.reduce(function (a, x) { return a + (x.e ? x.m : 0); }, 0);
      var part = 100 * somme / total;
      var partEstimee = 100 * estime / total;
      l.sort(function (a, b) { return b.m - a.m; });
      l.forEach(function (x) {
        if (x.e) avecEstime = true;
        if (x.s && sources.indexOf(x.s) < 0) sources.push(x.s);
      });
      var detail = l.slice(0, 6).map(function (x) {
        return "· " + x.l + " : " + format(x.m, d.unite) + (x.e ? " (estimé)" : "") + (x.s ? "\n   " + x.s : "");
      });
      if (l.length > 6) detail.push("· et " + (l.length - 6) + " autre(s)");
      var info = t.libelle + " : " + format(somme, d.unite) + " (" + formatPct(part) + ")" +
        (estime > 0 ? ", dont " + format(estime, d.unite) + " estimés (hachuré)" : "") + "\n" +
        t.explication + "\n" + detail.join("\n");
      var ajouterTitre = function (el) {
        var titre = document.createElementNS(NS_SVG, "title");
        titre.textContent = info;
        el.appendChild(titre);
      };
      // Petit blanc entre deux types, sauf s'il n'y en a qu'un ; part exacte
      // d'abord, puis part estimée hachurée (motif à la couleur du type)
      var blanc = part < 100 ? 0.6 : 0;
      var exacte = part - partEstimee;
      if (exacte > 0.05) {
        var arc = cercle(t.couleur, Math.max(exacte - (partEstimee > 0.05 ? 0 : blanc), 0.2), cumul);
        arc.setAttribute("data-type", t.id);
        ajouterTitre(arc);
        svg.appendChild(arc);
      }
      if (partEstimee > 0.05) {
        var motif = document.createElementNS(NS_SVG, "pattern");
        var idMotif = "il-hachure-" + t.id + "-" + Math.random().toString(36).slice(2, 8);
        motif.setAttribute("id", idMotif);
        motif.setAttribute("patternUnits", "userSpaceOnUse");
        motif.setAttribute("width", "1.4");
        motif.setAttribute("height", "1.4");
        motif.setAttribute("patternTransform", "rotate(45)");
        motif.innerHTML = '<rect width="1.4" height="1.4" fill="' + t.couleur + '" fill-opacity="0.35"/>' +
          '<rect width="0.75" height="1.4" fill="' + t.couleur + '"/>';
        defs.appendChild(motif);
        var hachure = cercle("url(#" + idMotif + ")", Math.max(partEstimee - blanc, 0.2), cumul + Math.max(exacte, 0));
        hachure.setAttribute("data-type", t.id);
        hachure.classList.add("il-estime");
        ajouterTitre(hachure);
        svg.appendChild(hachure);
      }
      cumul += part;

      var li = document.createElement("li");
      li.dataset.type = t.id;
      li.title = info;
      li.style.setProperty("--k", t.couleur);
      li.innerHTML = '<span class="il-pastille-k"></span><span class="il-contrib-nom"></span>' +
        '<span class="il-contrib-part"></span><strong></strong>';
      li.querySelector(".il-contrib-nom").textContent = t.libelle;
      li.querySelector(".il-contrib-part").textContent = formatPct(part);
      li.querySelector("strong").textContent = format(somme, d.unite);
      if (estime > 0) {
        var dont = document.createElement("span");
        dont.className = "il-contrib-dont";
        dont.textContent = "dont " + format(estime, d.unite) + " estimés";
        li.appendChild(dont);
        li.classList.add("il-a-estime");
      }
      legende.appendChild(li);
    });
    zone.appendChild(svg);
    if (animer) deroulerAnneau(svg);
    var centre = document.createElement("div");
    centre.className = "il-donut-centre";
    if (total > 0) {
      centre.innerHTML = "<strong></strong><span>perçus en " + annee + "</span>";
      centre.querySelector("strong").textContent = format(total, d.unite);
    } else {
      centre.innerHTML = "<span>" + (Object.values(retenus).some(Boolean) ?
        "Aucun impôt perçu dans cette sélection" : "Choisissez au moins une catégorie") + "</span>";
    }
    zone.appendChild(centre);

    var phrases = [];
    if (avecEstime) {
      phrases.push("Les parties hachurées sont estimées (taxe foncière bâtie et ordures ménagères réparties entre logements et " +
        "locaux professionnels).");
    }
    if (negatifs.length) {
      negatifs.sort(function (a, b) { return a.m - b.m; });
      phrases.push("L'anneau ne compte pas les " + format(-totalNegatif, d.unite) + " reversés ou prélevés (" +
        negatifs.slice(0, 2).map(function (x) { return x.l.charAt(0).toLowerCase() + x.l.slice(1); }).join(", ") +
        (negatifs.length > 2 ? "…" : "") + ").");
    }
    note.textContent = phrases.join(" ");
    note.title = sources.join("\n");
    note.hidden = phrases.length === 0;
  }

  // L'anneau se déroule depuis le haut, un arc après l'autre (repris par
  // www/animations.js à l'ouverture des rubriques)
  window.ilDeroulerAnneau = function (svg) { deroulerAnneau(svg); };
  function deroulerAnneau(svg) {
    var arcs = svg.querySelectorAll("circle[stroke-dasharray]");
    var cibles = [];
    arcs.forEach(function (c, i) {
      cibles.push(c.getAttribute("stroke-dasharray"));
      c.setAttribute("stroke-dasharray", "0 100");
      c.style.transitionDelay = (0.08 * i) + "s";
    });
    svg.classList.add("il-deroule");
    svg.getBoundingClientRect();
    arcs.forEach(function (c, i) { c.setAttribute("stroke-dasharray", cibles[i]); });
    setTimeout(function () {
      svg.classList.remove("il-deroule");
      arcs.forEach(function (c) { c.style.transitionDelay = ""; });
    }, 700 + 80 * arcs.length);
  }

  // Évolutions par type de contribuable : barres empilées (même dessin que
  // les graphiques du serveur, classes gt-*), catégories retenues seulement
  function el(nom, attributs) {
    var e = document.createElementNS(NS_SVG, nom);
    for (var k in attributs) e.setAttribute(k, attributs[k]);
    return e;
  }
  function pasRond(x) {
    var p = Math.pow(10, Math.floor(Math.log10(x)));
    var r = x / p;
    return (r <= 1 ? 1 : r <= 2 ? 2 : r <= 2.5 ? 2.5 : r <= 5 ? 5 : 10) * p;
  }
  function graduation(v, u) {
    var x = v / u.diviseur;
    return x.toLocaleString("fr-FR", { maximumFractionDigits: Number.isInteger(x) ? 0 : 1 }) + "\u00a0" + u.libelle;
  }
  function retenusDe(carte) {
    var r = {};
    carte.querySelectorAll(".il-contrib-filtres button").forEach(function (b) {
      r[b.dataset.bloc] = b.getAttribute("aria-pressed") === "true";
    });
    return r;
  }
  function dessinerBarresContribuables(carte) {
    var d = donneesDe(carte);
    var zone = carte.querySelector(".il-contrib-barres");
    var legende = carte.querySelector(".il-contrib-legende-barres");
    if (!d || !zone) return;
    var retenus = retenusDe(carte);
    var annees = Object.keys(d.annees).sort();
    var tab = annees.map(function (a) {
      var s = {}, detail = {}, total = 0;
      (d.annees[a] || []).forEach(function (l) {
        if (!retenus[l.b] || !(l.m > 0)) return;
        s[l.t] = (s[l.t] || 0) + l.m;
        (detail[l.t] = detail[l.t] || []).push(l);
        total += l.m;
      });
      return { a: a, s: s, detail: detail, total: total };
    });
    var max = Math.max.apply(null, [0].concat(tab.map(function (x) { return x.total; })));
    zone.innerHTML = "";
    legende.innerHTML = "";
    if (!(max > 0)) {
      zone.innerHTML = '<p class="il-contrib-vide">' + (Object.values(retenus).some(Boolean) ?
        "Aucun impôt perçu dans cette sélection." : "Choisissez au moins une catégorie.") + "</p>";
      return;
    }
    var L = 760, H = 270;
    var pas = pasRond(max * 1.05 / 5);
    var haut = Math.ceil(max * 1.05 / pas) * pas;
    var grads = [];
    for (var g = 0; g <= haut + pas / 1000; g += pas) grads.push(g);
    var libelles = grads.map(function (v) { return graduation(v, d.unite); });
    var m = { h: 14, d: 18, b: 30, g: 16 + 7 * Math.max.apply(null, libelles.map(function (x) { return x.length; })) };
    var n = annees.length;
    var lg = (L - m.g - m.d) / n;
    var lb = Math.min(26, lg * 0.62);
    var cx = function (i) { return m.g + (i + 0.5) * lg; };
    var py = function (v) { return m.h + (haut - v) / haut * (H - m.h - m.b); };
    var svg = el("svg", { "class": "gt", viewBox: "0 0 " + L + " " + H, role: "img", preserveAspectRatio: "xMidYMid meet" });
    grads.forEach(function (v, k) {
      svg.appendChild(el("line", { x1: m.g, x2: L - m.d, y1: py(v).toFixed(1), y2: py(v).toFixed(1),
                                   "class": v === 0 ? "gt-zero" : "gt-grille" }));
      var t = el("text", { x: m.g - 8, y: (py(v) + 4).toFixed(1), "class": "gt-axe", "text-anchor": "end" });
      t.textContent = libelles[k];
      svg.appendChild(t);
    });
    // Toutes les années (annees_axe(), R/graphique_taux.R) : entières si la
    // place le permet, sinon abrégées (« ’25 »)
    var entieres = lg >= 32;
    var pasAnnees = entieres ? 1 : Math.max(1, Math.ceil(24 / lg));
    tab.forEach(function (x, i) {
      if ((n - 1 - i) % pasAnnees === 0) {
        var t = el("text", { x: cx(i).toFixed(1), y: H - 8, "class": "gt-axe", "text-anchor": "middle" });
        t.textContent = entieres ? x.a : "\u2019" + String(x.a).slice(2);
        svg.appendChild(t);
      }
      var base = 0;
      d.types.forEach(function (ty) {
        var v = x.s[ty.id];
        if (!(v > 0)) return;
        var lignes = x.detail[ty.id].slice().sort(function (a, b) { return b.m - a.m; });
        var info = [ty.libelle + " " + x.a + " : " + format(v, d.unite) + " (" + formatPct(100 * v / x.total) + ")"]
          .concat(lignes.slice(0, 4).map(function (l) { return "· " + l.l + " : " + format(l.m, d.unite); }))
          .concat(lignes.length > 4 ? ["· et " + (lignes.length - 4) + " autre(s)"] : []);
        var y1 = py(base + v), y2 = py(base);
        svg.appendChild(el("rect", {
          x: (cx(i) - lb / 2).toFixed(1), y: y1.toFixed(1), width: lb.toFixed(1), height: Math.max(y2 - y1, 0.5).toFixed(1),
          rx: 1, fill: ty.couleur, stroke: "#fff", "stroke-width": 0.8, "class": "gt-barre", "data-info": info.join("\n")
        }));
        base += v;
      });
    });
    zone.appendChild(svg);
    // Légende : types présents sur la période, montant de la dernière année
    var dernier = tab[tab.length - 1];
    d.types.forEach(function (ty) {
      if (!tab.some(function (x) { return x.s[ty.id] > 0; })) return;
      var item = document.createElement("div");
      item.className = "sf-legende-item";
      item.innerHTML = '<span class="sf-legende-barre"></span><span class="sf-legende-nom"></span>' +
        '<span class="sf-legende-valeur"></span>';
      item.firstChild.style.background = ty.couleur;
      item.querySelector(".sf-legende-nom").textContent = ty.libelle;
      item.querySelector(".sf-legende-valeur").textContent = format(dernier.s[ty.id] || 0, d.unite);
      item.title = ty.explication;
      legende.appendChild(item);
    });
  }

  // ---- Tuile « Comment se répartissent ses impôts ? » ---------------------
  function dessinerCategories(carte, animer) {
    var d = donneesDe(carte);
    if (!d) return;
    var annee = carte.querySelector(".il-palmares-annee").value;
    var t = d.annees[annee] || {};
    var choix = carte.dataset.choix || "";
    var total = 0;
    d.blocs.forEach(function (b) { if (t[b.id] > 0) total += t[b.id]; });

    var zone = carte.querySelector(".il-cat-donut");
    var legende = carte.querySelector(".il-cat-legende");
    var note = carte.querySelector(".il-contrib-note");
    zone.innerHTML = "";
    legende.innerHTML = "";
    var svg = document.createElementNS(NS_SVG, "svg");
    svg.setAttribute("viewBox", "0 0 42 42");
    svg.appendChild(cercle("#f1ebe2"));
    var cumul = 0, horsAnneau = [];
    d.blocs.forEach(function (b) {
      var m = t[b.id] || 0;
      var part = total > 0 && m > 0 ? 100 * m / total : null;
      var info = b.libelle + " : " + format(m, d.unite) + (part !== null ? " (" + formatPct(part) + ")" : "") +
        "\n" + b.vote + "\nCliquez pour voir ses impôts.";
      if (part !== null) {
        var longueur = Math.max(part - (part < 100 ? 0.6 : 0), 0.2);
        var arc = cercle(b.couleur, longueur, cumul, b.id === choix ? 8 : 6.5);
        arc.setAttribute("data-bloc", b.id);
        if (choix && b.id !== choix) arc.classList.add("il-estompe");
        var titre = document.createElementNS(NS_SVG, "title");
        titre.textContent = info;
        arc.appendChild(titre);
        svg.appendChild(arc);
        cumul += part;
      } else if (m < 0) {
        horsAnneau.push(b.libelle + " (solde de " + format(m, d.unite) + ")");
      }
      var li = document.createElement("li");
      li.dataset.bloc = b.id;
      li.title = info;
      li.tabIndex = 0;
      li.setAttribute("role", "button");
      li.style.setProperty("--k", b.couleur);
      li.innerHTML = '<span class="il-pastille-k"></span><span class="il-contrib-nom"></span>' +
        '<span class="il-contrib-part"></span><strong></strong>';
      li.querySelector(".il-contrib-nom").textContent = b.libelle;
      li.querySelector(".il-contrib-part").textContent = part !== null ? formatPct(part) : (m < 0 ? "hors anneau" : "");
      li.querySelector("strong").textContent = format(m, d.unite);
      legende.appendChild(li);
    });
    zone.appendChild(svg);
    if (animer) deroulerAnneau(svg);
    var centre = document.createElement("div");
    centre.className = "il-donut-centre";
    var b = d.blocs.filter(function (x) { return x.id === choix; })[0];
    if (b) {
      var m = t[b.id] || 0;
      centre.innerHTML = "<strong></strong><span></span>";
      centre.querySelector("strong").textContent = format(m, d.unite);
      centre.querySelector("span").textContent = m > 0 && total > 0 ? formatPct(100 * m / total) + " en " + annee :
        "solde en " + annee;
    } else if (total > 0) {
      centre.innerHTML = "<strong></strong><span>perçus en " + annee + "</span>";
      centre.querySelector("strong").textContent = format(total, d.unite);
    } else {
      centre.innerHTML = "<span>Aucun impôt perçu en " + annee + "</span>";
    }
    zone.appendChild(centre);

    legende.hidden = !!b;
    carte.querySelectorAll(".il-cat-detail").forEach(function (el) {
      el.hidden = el.dataset.bloc !== choix;
    });
    if (b) {
      var liste = carte.querySelector('.il-cat-detail[data-bloc="' + b.id + '"] .il-palmares-annee-bloc:not([hidden]) .il-palmares-liste');
      if (liste) {
        liste.scrollTop = 0;
        // Colonne étroite (libellés sur deux lignes) : trois impôts, pour que
        // la tuile garde la hauteur de sa voisine
        limiterLignes(liste, liste.querySelectorAll(".il-palmares-ligne"), 3);
      }
    }
    note.textContent = horsAnneau.length ? "Hors de l'anneau, " + horsAnneau.join(", ") +
      ", car elle reverse plus qu'elle ne reçoit." : "";
    note.hidden = !horsAnneau.length;
  }

  // Bascule entre l'anneau d'une année et les évolutions : la face visible
  // s'efface, la tuile ajuste sa hauteur, l'autre face apparaît ; les barres
  // poussent depuis l'axe, colonne après colonne, ou l'anneau se déroule
  var REDUIT = window.matchMedia && window.matchMedia("(prefers-reduced-motion: reduce)");
  function animerBarres(face) {
    var barres = face.querySelectorAll(".gt-barre");
    var xs = [];
    barres.forEach(function (r) { var x = +r.getAttribute("x"); if (xs.indexOf(x) < 0) xs.push(x); });
    xs.sort(function (a, b) { return a - b; });
    barres.forEach(function (r) {
      r.style.setProperty("--i", xs.indexOf(+r.getAttribute("x")));
    });
    // Origine de la croissance : la ligne du zéro (barres positives et négatives)
    var zero = face.querySelector("svg.gt .gt-zero");
    if (zero) face.style.setProperty("--zero", (zero.getAttribute("y1") || 0) + "px");
    face.classList.remove("il-pousse");
    face.getBoundingClientRect();
    face.classList.add("il-pousse");
    setTimeout(function () { face.classList.remove("il-pousse"); }, 600 + 45 * xs.length + 400);
  }
  function basculerFace(carte, vers) {
    var avant = carte.querySelector(".il-face:not([hidden])");
    var apres = carte.querySelector('.il-face[data-face="' + vers + '"]');
    if (!apres || avant === apres || carte.classList.contains("il-bascule")) return;
    var anime = !(REDUIT && REDUIT.matches);
    var contrib = carte.classList.contains("il-carte-contribuables");
    var montrer = function () {
      avant.hidden = true;
      apres.hidden = false;
      if (vers === "annee") {
        if (contrib) dessinerContribuables(carte, anime); else dessinerCategories(carte, anime);
      } else if (contrib) {
        dessinerBarresContribuables(carte);
      }
    };
    if (REDUIT && REDUIT.matches) { montrer(); return; }
    carte.classList.add("il-bascule");
    var h0 = carte.getBoundingClientRect().height;
    avant.classList.add("il-sortie");
    setTimeout(function () {
      avant.classList.remove("il-sortie");
      montrer();
      var h1 = carte.getBoundingClientRect().height;
      carte.style.height = h0 + "px";
      carte.getBoundingClientRect();
      carte.style.transition = "height 0.38s cubic-bezier(0.22, 0.8, 0.24, 1)";
      carte.style.height = h1 + "px";
      apres.classList.add("il-entree");
      if (vers === "evolution") animerBarres(apres);
      setTimeout(function () {
        carte.style.height = "";
        carte.style.transition = "";
        apres.classList.remove("il-entree");
        carte.classList.remove("il-bascule");
      }, 420);
    }, 200);
  }

  function choisirCategorie(carte, bloc) {
    carte.dataset.choix = carte.dataset.choix === bloc ? "" : bloc;
    dessinerCategories(carte);
  }

  document.addEventListener("keydown", function (e) {
    if (e.key !== "Enter" && e.key !== " ") return;
    var li = e.target.closest && e.target.closest(".il-cat-legende li[data-bloc]");
    if (!li) return;
    e.preventDefault();
    choisirCategorie(li.closest(".ve-carte"), li.dataset.bloc);
  });

  document.addEventListener("click", function (e) {
    var cat = e.target.closest(".il-cat-legende li[data-bloc], .il-cat-donut circle[data-bloc]");
    if (cat) {
      choisirCategorie(cat.closest(".ve-carte"), cat.dataset.bloc);
      return;
    }
    var face = e.target.closest(".il-bouton-face");
    if (face) {
      basculerFace(face.closest(".ve-carte"), face.dataset.vers);
      return;
    }
    var retour = e.target.closest(".il-cat-retour");
    if (retour) {
      choisirCategorie(retour.closest(".ve-carte"), "");
      return;
    }
    var filtre = e.target.closest(".il-contrib-filtres button");
    if (filtre) {
      // Le sélecteur figure sur les deux faces : on les garde synchronisés
      var carteF = filtre.closest(".ve-carte");
      var etat = filtre.getAttribute("aria-pressed") === "true" ? "false" : "true";
      carteF.querySelectorAll('.il-contrib-filtres button[data-bloc="' + filtre.dataset.bloc + '"]').forEach(function (b) {
        b.setAttribute("aria-pressed", etat);
      });
      dessinerContribuables(carteF);
      dessinerBarresContribuables(carteF);
      return;
    }
    var tri = e.target.closest(".il-palmares-tri button");
    if (tri) {
      trier(tri.closest(".il-carte-palmares"), tri.dataset.tri);
      return;
    }
    var suite = e.target.closest(".il-palmares-suite");
    if (suite) {
      var carte = suite.closest(".il-carte-palmares");
      var d = carte.querySelector(".il-palmares-defile");
      if (carte.querySelector(".il-palmares-cadre").classList.contains("il-au-bout")) {
        d.scrollTo({ top: 0 });
      } else {
        // On glisse d'un peu moins qu'une hauteur : la dernière ligne vue reste visible
        d.scrollBy({ top: Math.max(50, d.clientHeight - 55) });
      }
    }
  });

  document.addEventListener("scroll", function (e) {
    var d = e.target;
    if (d.classList && d.classList.contains("il-palmares-defile")) {
      majFleche(d.closest(".il-carte-palmares"));
    }
  }, true);

  // Survol de la légende : l'arc correspondant ressort
  document.addEventListener("pointerover", function (e) {
    var li = e.target.closest && e.target.closest(".il-contrib-legende li");
    var carte = e.target.closest && e.target.closest(".il-carte-contribuables");
    if (!carte) return;
    carte.querySelectorAll(".il-donut circle[data-type]").forEach(function (c) {
      c.classList.toggle("il-estompe", !!li && c.dataset.type !== li.dataset.type);
    });
  });

  // Après chaque rendu de la rubrique : état initial de la flèche, anneau
  function initialiser() {
    document.querySelectorAll(".il-carte-palmares").forEach(majFleche);
    document.querySelectorAll(".il-carte-contribuables").forEach(function (carte) {
      if (!carte.querySelector(".il-donut svg")) dessinerContribuables(carte);
    });
    document.querySelectorAll(".il-carte-categories").forEach(function (carte) {
      if (!carte.querySelector(".il-donut svg")) dessinerCategories(carte);
    });
  }
  // Les tuiles arrivent par renderUI : on les initialise dès leur insertion
  new MutationObserver(function (mutations) {
    for (var i = 0; i < mutations.length; i++) {
      var ajouts = mutations[i].addedNodes;
      for (var j = 0; j < ajouts.length; j++) {
        var n = ajouts[j];
        var tuiles = ".il-carte-palmares, .il-carte-contribuables, .il-carte-categories";
        if (n.nodeType === 1 && (n.matches(tuiles) || n.querySelector(tuiles))) {
          initialiser();
          return;
        }
      }
    }
  }).observe(document.documentElement, { childList: true, subtree: true });
  if (window.jQuery) {
    jQuery(document).on("shiny:value", function () { setTimeout(initialiser, 60); });
  }
  window.addEventListener("resize", initialiser);
  document.addEventListener("pointerover", function (e) {
    var carte = e.target.closest && e.target.closest(".il-carte-palmares");
    if (carte) majFleche(carte);
  });
})();

// Tuile « la base ou le taux ? » : impôts cochés → panneau calculé d'avance
document.addEventListener("change", function (e) {
  var c = e.target.closest && e.target.closest(".il-bt-impot input");
  if (!c) return;
  var carte = c.closest(".il-carte-base-taux");
  var cases = carte.querySelectorAll(".il-bt-impot input");
  var cle = [];
  cases.forEach(function (x) { if (x.checked) cle.push(x.value); });
  if (cle.length === 0) { c.checked = true; cle.push(c.value); }
  cle = cle.join("+");
  carte.querySelectorAll(".il-bt-panneau").forEach(function (p) {
    p.hidden = p.getAttribute("data-cle") !== cle;
  });
});
