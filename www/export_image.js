// Export d'une tuile en image (PNG ou JPEG) — voir R/export_image.R.
//
// Au clic sur le bouton « image » d'une tuile, une fenêtre s'ouvre :
// - à gauche, l'aperçu de l'image : une copie de la tuile, sans ses boutons
//   ni ses commandes, avec en surtête la collectivité et la période, et en
//   pied la source ; un clic sur une entrée de la légende masque ou affiche
//   la série, comme dans la tuile ;
// - à droite, trois menus au dessin du menu « Affichage » : la rubrique
//   (période ou exercice, unités, années électorales…), la tuile (ses
//   propres commandes : vue, valeurs, année, moyennes…) et l'image (taille,
//   format, textes gardés).
// Les menus « rubrique » et « tuile » sont des copies des vraies commandes :
// chaque action est rejouée sur la commande d'origine (la tuile de la page
// change donc aussi), puis l'aperçu et les menus sont recopiés, y compris
// quand le serveur recalcule la rubrique (unités, période…).
// L'image est dessinée par html-to-image (www/lib/), chargée à la première
// demande.
(function () {
  // html-to-image 1.11.11 (licence MIT), servie par l'application (www/lib/)
  var BIBLIOTHEQUE = "lib/html-to-image-1.11.11.js";
  var LARGEURS = { petit: 800, moyen: 1200, grand: 1800 };
  var LIBELLES_TAILLE = { petit: "Petit", moyen: "Moyen", grand: "Grand", perso: "Sur mesure" };
  var MISE_EN_PAGE_MAX = 720, MISE_EN_PAGE_MIN = 360;
  var SOURCE = "Source : Mon budget local, d'après les données de la DGFiP et de l'OFGL";
  var ICONE_X = '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="1.8" ' +
    'stroke-linecap="round" aria-hidden="true"><line x1="5" y1="5" x2="19" y2="19"/>' +
    '<line x1="19" y1="5" x2="5" y2="19"/></svg>';
  // Textes annexes de la tuile, gardés ou non selon la case « Notes »
  var NOTES = ".sf-explication, .sf-lecture, .il-contrib-note, .il-taux-autres, .ex-note";
  // Commandes de la tuile reprises dans le menu « Tuile »
  var COMMANDES_TUILE = [
    { sel: ".il-bouton-face", libelle: "Présentation" },
    { sel: ".sf-commandes-tuile" },
    { sel: ".il-palmares-commandes" },
    { sel: ".il-taux-entete" },
    { sel: ".il-bt-impots" },
    { sel: ".sf-comparer", libelle: "Comparer" },
    { sel: ".sf-lien-strate", libelle: "Comparer" }
  ];
  // Éléments cliquables de l'aperçu : la légende, comme dans la tuile
  var CLIQUABLES_APERCU = ".sf-legende-item--bascule, .il-cat-legende li[data-bloc]";
  var ATTRIBUTS_JS = ["onclick", "onchange", "oninput", "onkeydown", "onkeyup", "onfocus", "onblur"];

  var chargement = null;
  var etat = null;

  function chargerBibliotheque() {
    if (window.htmlToImage) return Promise.resolve(window.htmlToImage);
    if (!chargement) {
      chargement = new Promise(function (ok, echec) {
        var s = document.createElement("script");
        s.src = BIBLIOTHEQUE;
        s.onload = function () { ok(window.htmlToImage); };
        s.onerror = function () { chargement = null; echec(new Error("bibliothèque")); };
        document.head.appendChild(s);
      });
    }
    return chargement;
  }

  // -------------------------------------------------------------- outils
  function el(balise, classe, texte) {
    var e = document.createElement(balise);
    if (classe) e.className = classe;
    if (texte != null) e.textContent = texte;
    return e;
  }
  function texteNet(n) { return n ? n.textContent.replace(/\s+/g, " ").trim() : ""; }
  function selectionne(select) {
    var o = select && select.options[select.selectedIndex];
    return o ? texteNet(o) : "";
  }
  function ascii(s) {
    return (s || "").normalize("NFD").replace(/[̀-ͯ]/g, "").toLowerCase()
      .replace(/[^a-z0-9]+/g, "-").replace(/^-|-$/g, "").slice(0, 60);
  }
  function visible(n) { return !!n && n.offsetParent !== null; }
  function premierVisible(racine, sel) {
    if (!racine) return null;
    var l = racine.querySelectorAll(sel);
    for (var i = 0; i < l.length; i++) if (visible(l[i])) return l[i];
    return null;
  }

  // Chemin d'un élément dans sa copie (rangs parmi les enfants, sans les
  // éléments ajoutés par l'export), et élément d'origine au même chemin
  function chemin(racine, n) {
    var p = [];
    while (n && n !== racine) {
      var i = 0;
      for (var s = n.previousElementSibling; s; s = s.previousElementSibling) if (!s.hasAttribute("data-exi-ajout")) i++;
      p.unshift(i);
      n = n.parentElement;
    }
    return n === racine ? p : null;
  }
  function suivre(racine, p) {
    var n = racine;
    for (var k = 0; n && k < p.length; k++) n = n.children[p[k]];
    return n || null;
  }

  // Copie d'un élément : état des cases, listes et volets recopié (cloneNode
  // ne garde que les attributs) ; identifiants retirés hors des SVG ;
  // gestionnaires en ligne retirés (l'action est rejouée sur l'original)
  // Une copie n'est pas une sortie Shiny : gardées, ces classes faisaient
  // échouer Shiny à chaque changement de taille (onResize)
  function delierShiny(c) {
    [c].concat(Array.prototype.slice.call(c.querySelectorAll(".shiny-bound-output, .shiny-bound-input")))
      .forEach(function (n) { n.classList.remove("shiny-bound-output", "shiny-bound-input"); });
  }

  function copierElement(orig, sansJs) {
    var c = orig.cloneNode(true);
    var src = orig.querySelectorAll("input, select, details");
    var dst = c.querySelectorAll("input, select, details");
    for (var i = 0; i < src.length; i++) {
      if (src[i].tagName === "INPUT") { dst[i].checked = src[i].checked; dst[i].value = src[i].value; }
      else if (src[i].tagName === "SELECT") dst[i].value = src[i].value;
      else dst[i].open = src[i].open;
    }
    c.removeAttribute("id");
    c.querySelectorAll("[id]").forEach(function (n) { if (!n.closest("svg")) n.removeAttribute("id"); });
    delierShiny(c);
    if (sansJs) {
      [c].concat(Array.prototype.slice.call(c.querySelectorAll("*"))).forEach(function (n) {
        ATTRIBUTS_JS.forEach(function (a) { if (n.hasAttribute && n.hasAttribute(a)) n.removeAttribute(a); });
      });
    }
    return c;
  }

  // ------------------------------------------------------- tuile d'origine
  // La tuile est retrouvée par sa sortie Shiny et son rang : la rubrique peut
  // avoir été recalculée (unités, période…) depuis l'ouverture
  function trouverCarte(e) {
    var s = document.getElementById(e.sortie);
    var c = s ? s.querySelectorAll(e.selecteur || ".ve-carte")[e.rang] : e.carteInitiale;
    if (!c || !c.isConnected) return null;
    // Tuile à deux faces : la face affichée
    if (!visible(c) && c.parentElement) {
      var soeurs = c.parentElement.children;
      for (var i = 0; i < soeurs.length; i++) {
        if (soeurs[i].classList.contains("ve-carte") && visible(soeurs[i])) return soeurs[i];
      }
    }
    return c;
  }
  function trouverEntete(e, carte) {
    var s = document.getElementById(e.sortie);
    var h = premierVisible(s, ".mbl-contexte");
    if (h) return h;
    for (var n = carte && carte.parentElement; n; n = n.parentElement) {
      h = premierVisible(n, ".mbl-contexte");
      if (h) return h;
    }
    return null;
  }

  // Collectivité et période ; l'année propre à la tuile l'emporte
  function contexte(entete, carte) {
    var nom = "", periode = "", rubrique = "";
    if (entete) {
      var titre = entete.querySelector(".ve-nom");
      if (titre && titre.firstChild) nom = (titre.firstChild.nodeValue || texteNet(titre)).trim();
      rubrique = texteNet(entete.querySelector(".ve-rubrique"));
      var p = entete.querySelector(".mbl-periode-bouton");
      if (p) periode = texteNet(p);
      else {
        var s = entete.querySelector(".mbl-pastille-annee select");
        periode = s ? selectionne(s) : "";
      }
    }
    var annee = carte && carte.querySelector("select.mbl-annee-tuile-choix");
    if (annee && visible(annee)) periode = selectionne(annee);
    return { nom: nom, rubrique: rubrique, periode: periode.replace(/\s*[▾▼]\s*$/, "") };
  }

  // Ancêtres de la tuile reproduits (classes seulement) : les règles CSS qui
  // en dépendent (repères d'élections, couleurs du mode…) restent valables
  function envelopper(carte, copie) {
    var racine = copie;
    for (var n = carte.parentElement; n && n !== document.body; n = n.parentElement) {
      if (n.classList.contains("mbl-page")) break;
      if (!n.className || typeof n.className !== "string") continue;
      var w = el("div", n.className + " exi-ancetre");
      delierShiny(w);
      w.appendChild(racine);
      racine = w;
    }
    return racine;
  }

  // ------------------------------------------------------------- aperçu
  function construireApercu(e, carte) {
    var copie = copierElement(carte, true);
    copie.classList.add("exi-carte");
    copie.querySelectorAll("details.il-bilan-detail").forEach(function (d) { d.open = e.detailAnnuel; });
    // L'Explorateur n'a pas de titre de tuile : celui de son graphique
    if (!copie.querySelector(".ve-titre")) {
      var svg = copie.querySelector("svg[aria-label]");
      if (svg) {
        var h = el("h3", "ve-titre", svg.getAttribute("aria-label"));
        h.setAttribute("data-exi-ajout", "");
        copie.insertBefore(h, copie.firstChild);
      }
    }
    // Impôt affiché (tuile des taux) : dans le titre
    var sel = carte.querySelector("select.il-taux-impot");
    if (sel) {
      var pr = el("span", "exi-precision", " — " + selectionne(sel));
      pr.setAttribute("data-exi-ajout", "");
      copie.querySelector(".ve-titre").appendChild(pr);
    }
    // « Qui paie » : catégories écartées, dites sous le titre
    var filtres = premierVisible(carte, ".il-contrib-filtres");
    if (filtres) {
      var oui = [], tous = true;
      filtres.querySelectorAll("button[data-bloc]").forEach(function (b) {
        if (b.getAttribute("aria-pressed") === "true") oui.push(b.getAttribute("aria-label")); else tous = false;
      });
      if (!tous) {
        var r = el("p", "exi-retenues", "Catégories d'impôts retenues, " + oui.join(", ") + ".");
        r.setAttribute("data-exi-ajout", "");
        var q = copie.querySelector(":scope > .ve-question") || copie.querySelector(".ve-titre");
        q.parentNode.insertBefore(r, q.nextSibling);
      }
    }
    e.copie = copie;
    e.ancetres.innerHTML = "";
    e.ancetres.appendChild(envelopper(carte, copie));
  }

  // -------------------------------------------------------------- menus
  function menu(titre) {
    var m = el("div", "mbl-affichage-menu exi-menu");
    m.appendChild(el("p", "exi-menu-titre", titre));
    return m;
  }
  function ligne(libelle, commande, classe) {
    var l = el("div", "mbl-affichage-ligne" + (classe ? " " + classe : ""));
    if (libelle) l.appendChild(el("span", null, libelle));
    l.appendChild(commande);
    return l;
  }
  function caseMenu(coche, quandChange) {
    var i = el("input", "mbl-case");
    i.type = "checkbox";
    i.checked = !!coche;
    i.addEventListener("change", function () { quandChange(i.checked); });
    return i;
  }
  function segments(options, valeur, quandChange) {
    var g = el("div", "mbl-segments");
    g.setAttribute("role", "group");
    Object.keys(options).forEach(function (v) {
      var b = el("button", v === valeur ? "actif" : null, options[v]);
      b.type = "button";
      b.setAttribute("aria-pressed", v === valeur ? "true" : "false");
      b.addEventListener("click", function () {
        g.querySelectorAll("button").forEach(function (x) {
          x.classList.toggle("actif", x === b);
          x.setAttribute("aria-pressed", x === b ? "true" : "false");
        });
        quandChange(v);
      });
      g.appendChild(b);
    });
    return g;
  }

  // Copie d'une commande d'origine, rejouée sur l'original (voir agir())
  function miroir(e, source) {
    var orig = source();
    if (!orig) return null;
    var c = copierElement(orig, true);
    var boite = el("div", "exi-miroir");
    boite.dataset.exiMiroir = e.miroirs.length;
    boite.appendChild(c);
    e.miroirs.push({ source: source, copie: c });
    return boite;
  }

  function construireMenus(e, carte, entete) {
    var r = e.reglages;
    var defilement = r.scrollTop;
    // Volets ouverts dans les menus (menu « + comparer », réglages d'une
    // variable…) : rouverts après la recopie
    var ouverts = Object.assign(noterOuverts(e), e.ouverts || {});
    e.ouverts = null;
    r.innerHTML = "";
    e.miroirs = [];
    var s = document.getElementById(e.sortie);

    // Rubrique : période (ou exercice), réglages du menu « Affichage »,
    // groupe de comparaison
    var mR = menu("Rubrique" + (e.ctx.rubrique ? " · " + e.ctx.rubrique : ""));
    var n = 0;
    var periode = miroir(e, function () { var h = trouverEntete(e, trouverCarte(e)); return h && h.querySelector(".mbl-periode-panneau"); });
    if (periode) { mR.appendChild(ligne("Période", periode, "exi-ligne-bloc")); n++; }
    else {
      var exercice = miroir(e, function () {
        var h = trouverEntete(e, trouverCarte(e)); return h && h.querySelector(".mbl-pastille-annee:not(.mbl-periode)");
      });
      if (exercice) { mR.appendChild(ligne("Exercice", exercice)); n++; }
    }
    var affichage = miroir(e, function () { var h = trouverEntete(e, trouverCarte(e)); return h && h.querySelector(".mbl-affichage-menu"); });
    if (affichage) { mR.appendChild(affichage); n++; }
    var groupe = miroir(e, function () { return premierVisible(document.getElementById(e.sortie), ".cmp-segments"); });
    if (groupe) { mR.appendChild(ligne("Comparer avec", groupe, "exi-ligne-bloc")); n++; }
    if (n) r.appendChild(mR);

    // Tuile : ses commandes, la légende de l'aperçu
    var mT = menu("Tuile");
    var variables = carte.classList.contains("ex-graphique") &&
      miroir(e, function () { return premierVisible(document.getElementById(e.sortie), ".ex-variables"); });
    if (variables) mT.appendChild(ligne(null, variables, "exi-ligne-bloc"));
    var vus = {};
    COMMANDES_TUILE.forEach(function (cmd) {
      // Un seul « Comparer » : menu des moyennes, sinon lien de strate
      if (cmd.libelle && vus[cmd.libelle]) return;
      var m = miroir(e, function () { return premierVisible(trouverCarte(e), cmd.sel); });
      if (!m) return;
      if (cmd.libelle) vus[cmd.libelle] = true;
      mT.appendChild(ligne(cmd.libelle || null, m, cmd.libelle ? null : "exi-ligne-bloc"));
    });
    if (carte.querySelector(".il-bilan-detail")) {
      mT.appendChild(ligne("Graphique année par année", caseMenu(e.detailAnnuel, function (v) {
        e.detailAnnuel = v; rafraichir(e);
      })));
    }
    if (carte.querySelector(".sf-legende-item--bascule, .il-cat-legende li[data-bloc]")) {
      mT.appendChild(el("p", "exi-astuce", "Cliquez sur la légende de l'aperçu pour masquer ou afficher une série."));
    }
    if (mT.children.length > 1) r.appendChild(mT);

    // Image : taille, format, textes
    var mI = menu("Image");
    var curseur = el("input", "exi-curseur");
    curseur.type = "range"; curseur.min = 400; curseur.max = 3000; curseur.step = 50;
    curseur.value = e.largeurPerso;
    curseur.setAttribute("aria-label", "Largeur de l'image, en pixels");
    var ligneCurseur = ligne(null, curseur, "exi-ligne-bloc");
    ligneCurseur.hidden = e.taille !== "perso";
    mI.appendChild(ligne("Taille", segments(LIBELLES_TAILLE, e.taille, function (v) {
      e.taille = v; ligneCurseur.hidden = v !== "perso"; mettreAJour(e);
    })));
    curseur.addEventListener("input", function () { e.largeurPerso = +curseur.value; mettreAJour(e); });
    mI.appendChild(ligneCurseur);
    e.dimensions = el("p", "exi-dimensions");
    mI.appendChild(e.dimensions);
    mI.appendChild(ligne("Format", segments({ png: "PNG", jpeg: "JPEG" }, e.format, function (v) { e.format = v; })));
    var cadre = e.cadre;
    function texte(libelle, classe) {
      mI.appendChild(ligne(libelle, caseMenu(!cadre.classList.contains(classe), function (v) {
        cadre.classList.toggle(classe, !v); mettreAJour(e);
      })));
    }
    texte("Collectivité et période", "exi-sans-surtete");
    if (carte.querySelector(NOTES)) texte("Notes et précisions", "exi-sans-notes");
    r.appendChild(mI);

    // Données : tableau de la tuile (années × séries), en CSV ou en Excel
    var mD = menu("Données");
    var lignes = window.mblDonnees ? window.mblDonnees.lire(carte) : null;
    if (lignes) {
      mD.appendChild(ligne("Format", segments({ csv: "CSV", xlsx: "Excel" }, e.formatDonnees, function (v) { e.formatDonnees = v; })));
      mD.appendChild(el("p", "exi-astuce", (lignes.length - 1) + (lignes.length > 2 ? " lignes, " : " ligne, ") +
        (lignes[0].length - 1) + (lignes[0].length > 2 ? " colonnes." : " colonne.") +
        " Le fichier reprend toutes les vues de la tuile."));
      var bouton = el("button", "exi-annuler exi-donnees", "Télécharger les données");
      bouton.type = "button";
      mD.appendChild(bouton);
    } else {
      mD.appendChild(el("p", "exi-astuce", "Cette tuile n'a pas de tableau de données à exporter."));
    }
    r.appendChild(mD);

    e.miroirs.forEach(function (m, k) {
      m.copie.querySelectorAll("details").forEach(function (d) {
        if (ouverts[k + ":" + (chemin(m.copie, d) || []).join(".")]) d.open = true;
      });
    });
    r.scrollTop = defilement;
  }

  // Volets ouverts dans les menus, par copie et par chemin. Notés avant de
  // rejouer une action : le clic sur l'original referme les menus ouverts
  // ailleurs (www/mode.js), y compris ceux de la fenêtre
  function noterOuverts(e) {
    var ouverts = {};
    (e.miroirs || []).forEach(function (m, k) {
      m.copie.querySelectorAll("details[open]").forEach(function (d) {
        ouverts[k + ":" + (chemin(m.copie, d) || []).join(".")] = true;
      });
    });
    return ouverts;
  }

  // ---------------------------------------------- actions sur l'original
  function agir(e, ev) {
    var t = ev.target;
    var boite = t.closest("[data-exi-miroir]");
    if (!boite) return false;
    var m = e.miroirs[+boite.dataset.exiMiroir];
    var orig = m && m.source();
    if (!orig) return false;
    if (ev.type === "click") {
      // Volets : ouverts et fermés sur place ; cases : traitées au « change »
      if (t.closest("summary")) return true;
      if (t.closest("label, input, select, option")) return true;
      var cible = t.closest("button, [role=button], a, li[data-bloc]");
      if (!cible || !boite.contains(cible)) return true;
      ev.preventDefault();
      e.ouverts = noterOuverts(e);
      var o = suivre(orig, chemin(m.copie, cible));
      if (o && !o.disabled) o.click();
    } else {
      var champ = t.closest("input, select");
      if (!champ) return true;
      var oc = suivre(orig, chemin(m.copie, champ));
      if (!oc) return true;
      e.ouverts = noterOuverts(e);
      if (champ.type === "checkbox" || champ.type === "radio") {
        if (oc.checked !== champ.checked) oc.click();
      } else {
        oc.value = champ.value;
        oc.dispatchEvent(new Event(ev.type === "input" ? "input" : "change", { bubbles: true }));
      }
    }
    (e.planifier || planifier)(e);
    return true;
  }

  // Clic sur la légende de l'aperçu : rejoué sur la tuile
  function agirApercu(e, ev) {
    var cible = ev.target.closest(CLIQUABLES_APERCU);
    var carte = trouverCarte(e);
    if (!cible || !carte) return;
    var o = suivre(carte, chemin(e.copie, cible));
    if (o) { o.click(); planifier(e); }
  }

  // ---------------------------------------------------------- mise à jour
  function planifier(e) {
    window.clearTimeout(e.minuteur);
    e.minuteur = window.setTimeout(function () { if (etat === e) rafraichir(e); }, 90);
  }

  function rafraichir(e) {
    var carte = trouverCarte(e);
    if (!carte) return; // rubrique en cours de calcul : on attend
    var entete = trouverEntete(e, carte);
    e.ctx = contexte(entete, carte);
    e.surtete.textContent = [e.ctx.nom, e.ctx.periode].filter(Boolean).join(" · ");
    construireApercu(e, carte);
    construireMenus(e, carte, entete);
    mettreAJour(e);
  }

  function largeurCible(e) { return e.taille === "perso" ? e.largeurPerso : LARGEURS[e.taille]; }

  function mettreAJour(e) {
    var cible = largeurCible(e);
    var mise = Math.max(MISE_EN_PAGE_MIN, Math.min(MISE_EN_PAGE_MAX, cible));
    e.cadre.style.width = mise + "px";
    // Contenu plus large que prévu (tableau « face à face ») : le cadre s'élargit
    var large = Math.max(e.cadre.scrollWidth, e.copie.scrollWidth + 2 * 22);
    if (large > mise + 1) { mise = large; e.cadre.style.width = mise + "px"; }
    e.ratio = cible / mise;
    var st = window.getComputedStyle(e.apercu);
    var place = e.apercu.clientWidth - parseFloat(st.paddingLeft) - parseFloat(st.paddingRight) - 2;
    var echelle = Math.min(1, place / mise);
    e.echelle.style.transform = "scale(" + echelle + ")";
    e.echelle.style.width = mise + "px";
    e.echelle.style.height = e.cadre.offsetHeight + "px";
    e.boite.style.height = Math.ceil(e.cadre.offsetHeight * echelle) + "px";
    e.boite.style.width = Math.ceil(mise * echelle) + "px";
    if (e.dimensions) e.dimensions.textContent = Math.round(cible) + " × " + Math.round(e.cadre.offsetHeight * e.ratio) + " pixels";
  }

  // ------------------------------------------------------------ ouverture
  function ouvrir(bouton) {
    if (etat) fermer();
    var carte = bouton.closest(".ve-carte");
    if (!carte) return;
    var page = carte.closest(".mbl-page") || document.body;
    var sortie = carte.closest(".shiny-html-output[id]");

    var fond = el("div", "exi-fond");
    var fenetre = el("div", "exi-fenetre");
    fenetre.setAttribute("role", "dialog");
    fenetre.setAttribute("aria-modal", "true");
    fenetre.setAttribute("aria-label", "Exporter la tuile");
    var tete = el("div", "exi-tete");
    tete.appendChild(el("h2", null, "Exporter la tuile"));
    var fermerBtn = el("button", "exi-fermer");
    fermerBtn.type = "button";
    fermerBtn.setAttribute("aria-label", "Fermer");
    fermerBtn.title = "Fermer (Échap)";
    fermerBtn.innerHTML = ICONE_X;
    tete.appendChild(fermerBtn);

    var corps = el("div", "exi-corps");
    var apercu = el("div", "exi-apercu");
    var boite = el("div", "exi-boite");
    var echelle = el("div", "exi-echelle");
    // Texte gris sous le titre (question de la tuile) : jamais dans l'image
    var cadre = el("div", "exi-cadre ve exi-sans-question");
    var surtete = el("p", "exi-surtete");
    var ancetres = el("div", "exi-contenu");
    cadre.appendChild(surtete);
    cadre.appendChild(ancetres);
    cadre.appendChild(el("p", "exi-source", SOURCE));
    echelle.appendChild(cadre);
    boite.appendChild(echelle);
    apercu.appendChild(boite);
    var reglages = el("div", "exi-reglages");
    corps.appendChild(apercu);
    corps.appendChild(reglages);

    var pied = el("div", "exi-pied");
    var message = el("p", "exi-message");
    message.setAttribute("role", "status");
    var annuler = el("button", "exi-annuler", "Fermer");
    annuler.type = "button";
    var valider = el("button", "exi-valider", "Télécharger l'image");
    valider.type = "button";
    pied.appendChild(message);
    pied.appendChild(annuler);
    pied.appendChild(valider);

    fenetre.appendChild(tete);
    fenetre.appendChild(corps);
    fenetre.appendChild(pied);
    fond.appendChild(fenetre);
    page.appendChild(fond);
    document.body.classList.add("exi-actif");

    var tout = sortie ? Array.prototype.indexOf.call(sortie.querySelectorAll(".ve-carte"), carte) : -1;
    etat = {
      fond: fond, carteInitiale: carte, sortie: sortie ? sortie.id : null, rang: tout,
      cadre: cadre, surtete: surtete, ancetres: ancetres, apercu: apercu, boite: boite, echelle: echelle,
      reglages: reglages, message: message, valider: valider, miroirs: [],
      taille: "moyen", largeurPerso: 1200, format: "png", formatDonnees: "csv", ratio: 1, bouton: bouton,
      detailAnnuel: !!carte.querySelector("details.il-bilan-detail[open]")
    };
    var e = etat;
    rafraichir(e);
    e.nom = ascii(e.ctx.nom) + "_" + ascii(texteNet(e.copie.querySelector(".ve-titre")));
    window.requestAnimationFrame(function () { if (etat === e) mettreAJour(e); });

    // Menus : chaque action est rejouée sur la commande d'origine
    ["click", "change", "input"].forEach(function (type) {
      reglages.addEventListener(type, function (ev) {
        if (agir(e, ev)) ev.stopPropagation();
      });
    });
    // Rubrique recalculée par le serveur, ou tuile modifiée : recopie
    var s = document.getElementById(e.sortie);
    if (s && window.MutationObserver) {
      e.observateur = new MutationObserver(function () { planifier(e); });
      e.observateur.observe(s, { childList: true, subtree: true, attributes: true,
                                 attributeFilter: ["class", "aria-pressed", "hidden", "disabled"] });
    }
    chargerBibliotheque().catch(function () { /* signalé au téléchargement */ });
    fermerBtn.focus({ preventScroll: true });
  }

  function fermer() {
    if (!etat) return;
    var e = etat;
    if (e.observateur) e.observateur.disconnect();
    window.clearTimeout(e.minuteur);
    e.fond.remove();
    document.body.classList.remove("exi-actif");
    // Menus de la page ouverts par les actions rejouées : refermés
    var sortie = document.getElementById(e.sortie);
    if (sortie) sortie.querySelectorAll("details.mbl-affichage[open], details.mbl-periode[open], details.sf-comparer[open]")
      .forEach(function (d) { d.removeAttribute("open"); });
    etat = null;
    var b = e.bouton;
    if (b && b.isConnected) b.focus({ preventScroll: true });
  }

  // Données de la tuile : feuille « Informations » (collectivité, période…)
  function telechargerDonnees() {
    var e = etat;
    var carte = e && trouverCarte(e);
    var lignes = carte && window.mblDonnees && window.mblDonnees.lire(carte);
    if (!lignes) { e.message.textContent = "Aucune donnée à exporter pour cette tuile."; return; }
    var titre = texteNet(e.copie && e.copie.querySelector(".ve-titre"));
    var infos = [
      ["Collectivité", e.ctx.nom], ["Rubrique", e.ctx.rubrique], ["Tuile", titre], ["Période", e.ctx.periode],
      ["Source", "Mon budget local, d'après les données de la DGFiP et de l'OFGL"],
      ["Édité le", new Date().toLocaleDateString("fr-FR")],
      ["Unités", "Montants en euros, taux en %, durées en années, sauf mention contraire dans l'en-tête de colonne"]
    ].filter(function (l) { return l[1]; });
    window.mblDonnees.telecharger(lignes, e.formatDonnees, "mon-budget-local_" + e.nom, infos);
    e.message.textContent = e.formatDonnees === "xlsx" ? "Fichier Excel enregistré." : "Fichier CSV enregistré.";
  }

  function telecharger() {
    var e = etat;
    if (!e || e.encours) return;
    e.encours = true;
    e.valider.disabled = true;
    e.message.textContent = "Dessin de l'image…";
    mettreAJour(e);
    chargerBibliotheque().then(function (lib) {
      // Éléments masqués (autres années, autres faces) : laissés de côté. La
      // bibliothèque recopie le style de chaque élément, et Safari mettait plus
      // de 30 secondes à dessiner une tuile qui contient toutes les années.
      function affiche(n) { return !(n instanceof HTMLElement) || getComputedStyle(n).display !== "none"; }
      var options = { pixelRatio: e.ratio, backgroundColor: "#ffffff", cacheBust: false, filter: affiche };
      return e.format === "jpeg" ? lib.toJpeg(e.cadre, Object.assign({ quality: 0.92 }, options))
                                 : lib.toPng(e.cadre, options);
    }).then(function (url) {
      var a = document.createElement("a");
      a.href = url;
      a.download = "mon-budget-local_" + e.nom + (e.format === "jpeg" ? ".jpg" : ".png");
      document.body.appendChild(a);
      a.click();
      a.remove();
      e.message.textContent = "Image enregistrée.";
    }).catch(function () {
      e.message.textContent = "L'image n'a pas pu être dessinée. Réessayez, ou rechargez la page.";
    }).then(function () {
      e.encours = false;
      e.valider.disabled = false;
    });
  }

  // Outils partagés avec l'export PDF (www/export_pdf.js)
  window.mblExport = {
    el: el, texteNet: texteNet, selectionne: selectionne, ascii: ascii, visible: visible,
    premierVisible: premierVisible, chemin: chemin, suivre: suivre, copierElement: copierElement,
    trouverCarte: trouverCarte, trouverEntete: trouverEntete, contexte: contexte, envelopper: envelopper,
    menu: menu, ligne: ligne, caseMenu: caseMenu, segments: segments, miroir: miroir,
    noterOuverts: noterOuverts, agir: agir, COMMANDES_TUILE: COMMANDES_TUILE, NOTES: NOTES, ICONE_X: ICONE_X
  };

  document.addEventListener("click", function (ev) {
    var t = ev.target;
    if (!t.closest) return;
    var b = t.closest(".ve-image");
    if (b && !b.closest(".exi-fond")) {
      ev.preventDefault();
      ev.stopPropagation();
      ouvrir(b);
      return;
    }
    if (!etat) return;
    if (t.closest(".exi-fermer") || t.closest(".exi-annuler") || t === etat.fond) { fermer(); return; }
    if (t.closest(".exi-valider")) { telecharger(); return; }
    if (t.closest(".exi-donnees")) { telechargerDonnees(); return; }
    // Aperçu : seule la légende agit (sur la tuile d'origine)
    if (t.closest(".exi-apercu")) {
      ev.preventDefault();
      ev.stopPropagation();
      agirApercu(etat, ev);
    }
  }, true);
  document.addEventListener("keydown", function (ev) {
    if (etat && ev.key === "Escape") { ev.preventDefault(); fermer(); }
  });
  window.addEventListener("resize", function () { if (etat) mettreAJour(etat); });
})();
