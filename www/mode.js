// Modes (citoyen, exploration) — ouverture/fermeture du menu latéral.
// Générique : chaque mode a ses propres #mbl-sidebar-<mode>,
// #mbl-backdrop-<mode>, et un bouton [data-mode="<mode>"].
(function () {
  $(document).on("click", ".mbl-menu-toggle", function () {
    var mode = $(this).data("mode");
    $("#mbl-sidebar-" + mode).toggleClass("open");
    $("#mbl-backdrop-" + mode).toggleClass("open");
  });

  $(document).on("click", ".mbl-backdrop", function () {
    var mode = $(this).data("mode");
    $("#mbl-sidebar-" + mode).removeClass("open");
    $(this).removeClass("open");
  });

  $(document).on("click", ".mbl-sidebar .mbl-navlink", function () {
    var mode = $(this).closest(".mbl-sidebar").data("mode");
    $("#mbl-sidebar-" + mode).removeClass("open");
    $("#mbl-backdrop-" + mode).removeClass("open");
  });

  // Rubrique affichée en surbrillance dans le menu latéral de son mode :
  // le serveur envoie l'état « #mode/rubrique » à chaque changement de page.
  function marquerRubrique(etat) {
    var parties = String(etat || "").replace(/^#/, "").split("/");
    $(".mbl-sidebar .mbl-navlink--actif").removeClass("mbl-navlink--actif").removeAttr("aria-current");
    if (parties.length < 2 || !parties[1] || parties[1] === "accueil") return;
    $("#" + parties[0] + "-menu_" + parties[1]).addClass("mbl-navlink--actif").attr("aria-current", "page");
  }
  // Menu « Affichage » et panneaux mobiles d'exercice ou de période : se
  // referment au clic en dehors ou sur Échap ; un choix dans un panneau le
  // referme aussi
  $(document).on("click", function (e) {
    $("details.mbl-affichage[open], details.mbl-feuille[open], details.mbl-periode[open], details.sf-comparer[open]").each(function () {
      if (!this.contains(e.target)) this.removeAttribute("open");
    });
  });
  $(document).on("keydown", function (e) {
    if (e.key === "Escape") $("details.mbl-affichage[open], details.mbl-feuille[open], details.mbl-periode[open], details.sf-comparer[open]").removeAttr("open");
  });
  // Un choix dans le menu « Affichage » redessine la rubrique : le menu est
  // rouvert après le rendu, pour enchaîner plusieurs réglages
  var rouvrirMenu = null;
  $(document).on("click", ".mbl-affichage-menu button, .mbl-affichage-menu input", function () {
    rouvrirMenu = $(this).closest(".shiny-html-output").attr("id") || null;
  });
  $(document).on("shiny:value", function (e) {
    if (!rouvrirMenu || e.name !== rouvrirMenu) return;
    var id = rouvrirMenu;
    rouvrirMenu = null;
    setTimeout(function () {
      var menu = document.querySelector("#" + CSS.escape(id) + " details.mbl-affichage");
      if (menu) menu.setAttribute("open", "");
    }, 0);
  });
  $(document).on("click", ".mbl-feuille-annees button, .mbl-feuille-raccourcis button", function () {
    $(this).closest("details").removeAttr("open");
  });
  $(document).on("change", ".mbl-feuille-bornes select", function () {
    $(this).closest("details").removeAttr("open");
  });

  // Smartphone : au défilement, l'en-tête se réduit à une ligne (menu,
  // collectivité · rubrique · exercice). Le titre est repris de l'en-tête de
  // la rubrique visible.
  var mobile = window.matchMedia("(max-width: 640px)");
  function titreCompact() {
    var ctx = $(".mbl-body .mbl-contexte").filter(function () { return this.offsetParent !== null; }).first();
    if (!ctx.length) return "";
    var h2 = ctx.find("h2.ve-nom")[0];
    var nom = "";
    for (var n = h2 ? h2.firstChild : null; n; n = n.nextSibling) {
      if (n.nodeType === 3 && n.textContent.trim()) { nom = n.textContent.trim(); break; }
    }
    var rubrique = ctx.find(".ve-rubrique").first().text().trim();
    var periode = ctx.find(".mbl-flottant > span").first().text().trim();
    if (!nom && !rubrique) return null;
    return { titre: [nom, rubrique].filter(Boolean).join(" · "), periode: periode };
  }
  function majCompact() {
    var titre = mobile.matches ? titreCompact() : null;
    // Hystérésis : la réduction raccourcit la page d'environ 150 px ; sans
    // écart entre les deux seuils, l'en-tête clignoterait.
    var deja = $(".mbl-topbar-wrap").hasClass("mbl-compact");
    var compact = titre !== null && window.scrollY > (deja ? 10 : 160);
    $(".mbl-topbar-wrap").toggleClass("mbl-compact", compact);
    if (compact) {
      $(".mbl-topbar-compact").empty()
        .append($("<span class='mbl-compact-titre'>").text(titre.titre))
        .append(titre.periode ? $("<span class='mbl-compact-annee'>").text(titre.periode) : null)
        .attr("aria-label", titre.titre + (titre.periode ? " · " + titre.periode : ""));
    }
  }
  $(window).on("scroll resize", majCompact);
  $(document).on("shiny:value", function () { setTimeout(majCompact, 0); });

  // Largeur des tuiles : les graphiques sont dessinés à cette largeur
  // (R/graphique_taux.R, dimensions_dessin), pour un texte lisible partout.
  // Le critère est la largeur réelle d'une tuile ordinaire (deux tuiles par
  // ligne sur tablette ou petit portable), à défaut celle de l'écran.
  var largeurEnvoyee = null;
  function largeurTuile() {
    var l = document.querySelectorAll(".sf-carte:not(.sf-carte--large)");
    for (var i = 0; i < l.length; i++) {
      var w = l[i].getBoundingClientRect().width;
      if (w > 0) return w;
    }
    return null;
  }
  function signalerEtroit() {
    var w = largeurTuile();
    // Graphique d'une tuile : largeur du cadre moins ses marges, par paliers
    // de 40 px pour ne pas redessiner à chaque pixel
    var v = w ? Math.round((w - 40) / 40) * 40 : (window.innerWidth < 600 ? 320 : 760);
    if (v === largeurEnvoyee || !window.Shiny || !Shiny.setInputValue) return;
    largeurEnvoyee = v;
    Shiny.setInputValue("mbl_largeur_tuile", v);
  }
  var minuteurEtroit = null;
  function planifierEtroit() {
    window.clearTimeout(minuteurEtroit);
    minuteurEtroit = window.setTimeout(signalerEtroit, 250);
  }
  $(window).on("resize", planifierEtroit);
  $(document).on("shiny:value", planifierEtroit);

  // Source de données en panne : « Réessayer » relance les chargements
  // (R/sources_indisponibles.R)
  $(document).on("click", ".mbl-reessayer", function () {
    this.disabled = true;
    this.textContent = "Nouvelle tentative…";
    Shiny.setInputValue("mbl_reessayer", Date.now(), { priority: "event" });
  });

  $(document).on("shiny:connected", function () {
    signalerEtroit();
    Shiny.addCustomMessageHandler("mbl-rubrique-active", marquerRubrique);
    // Rubriques sans objet pour la collectivité choisie (R/mod_mode.R) :
    // lien du menu et tuile d'accueil désactivés
    Shiny.addCustomMessageHandler("mbl-rubriques-sans-objet", function (m) {
      (m.toutes || []).forEach(function (id) {
        var off = (m.ids || []).indexOf(id) >= 0;
        ["menu_", "tuile_"].forEach(function (p) {
          var n = document.getElementById(m.prefixe + p + id);
          if (!n) return;
          n.classList.toggle("mbl-sans-objet", off);
          if (off) { n.setAttribute("aria-disabled", "true"); n.setAttribute("title", "Sans objet pour cette collectivité"); }
          else { n.removeAttribute("aria-disabled"); n.removeAttribute("title"); }
        });
      });
    });
  });
})();

// ---- Chargement : un indicateur unique et discret ----------------------
// Shiny affiche par défaut, pour chaque withProgress, une notification en
// bas à droite (barre invisible sans Bootstrap, valeur figée) et estompe à
// 30 % toute sortie en cours de calcul, y compris la liste de suggestions,
// qui reste ouverte tant que le serveur est occupé. Ici :
//  - la liste de suggestions se ferme dès le clic ;
//  - une pastille unique, en haut au centre, reprend le message de la
//    notification Shiny (masquée) et le nom de la collectivité, avec une
//    barre animée sans valeur ; elle n'apparaît qu'après 400 ms (les calculs
//    brefs ne la font pas clignoter) ; au bout de 4 s, une ligne explique
//    que le premier chargement télécharge les comptes publics.
(function () {
  var pastille = null, texte = null, detail = null;
  var minuterieAffichage = null, minuterieLong = null, minuterieFin = null;

  function creer() {
    if (pastille) return;
    pastille = document.createElement("div");
    pastille.className = "mbl-chargement";
    pastille.setAttribute("role", "status");
    pastille.setAttribute("aria-live", "polite");
    pastille.innerHTML =
      '<span class="mbl-chargement-roue" aria-hidden="true"></span>' +
      '<span class="mbl-chargement-corps">' +
      '<span class="mbl-chargement-ligne"><span class="mbl-chargement-texte"></span>' +
      '<span class="mbl-chargement-detail"></span></span>' +
      '<span class="mbl-chargement-barre" aria-hidden="true"><span></span></span>' +
      '<span class="mbl-chargement-aide">Au premier affichage, les comptes sont téléchargés depuis les sites publics ' +
      "(DGFiP, OFGL). La suite est plus rapide.</span>" +
      "</span>";
    document.body.appendChild(pastille);
    texte = pastille.querySelector(".mbl-chargement-texte");
    detail = pastille.querySelector(".mbl-chargement-detail");
  }

  // Message de la dernière notification de progression Shiny
  function lireProgression() {
    var p = document.querySelectorAll("#shiny-notification-panel .shiny-progress-notification");
    if (!p.length) return null;
    var dernier = p[p.length - 1];
    var m = dernier.querySelector(".progress-message");
    var d = dernier.querySelector(".progress-detail");
    return { message: m ? m.textContent.trim() : "", detail: d ? d.textContent.trim() : "" };
  }

  function majTexte() {
    if (!pastille) return;
    var p = lireProgression();
    var t = (p && p.message) || "Préparation de l'affichage";
    var d = p && p.detail ? p.detail : "";
    // Réécrire seulement si le texte change (sinon l'observateur se relance)
    if (texte.textContent !== t) texte.textContent = t;
    if (detail.textContent !== d) detail.textContent = d;
  }

  // Juste sous la barre de recherche visible (ou en haut si elle est masquée
  // ou sortie de l'écran)
  function placer() {
    var bas = 0;
    document.querySelectorAll(".mbl-selecteur-bar").forEach(function (b) {
      if (b.offsetParent !== null) bas = Math.max(bas, b.getBoundingClientRect().bottom);
    });
    pastille.style.top = Math.max(12, bas + 10) + "px";
  }

  function montrer() {
    creer();
    placer();
    majTexte();
    pastille.classList.add("mbl-chargement--visible");
    clearTimeout(minuterieLong);
    minuterieLong = setTimeout(function () {
      if (pastille) pastille.classList.add("mbl-chargement--long");
    }, 4000);
  }

  function cacher() {
    clearTimeout(minuterieAffichage);
    clearTimeout(minuterieLong);
    minuterieAffichage = null;
    if (!pastille) return;
    pastille.classList.remove("mbl-chargement--visible", "mbl-chargement--long");
  }

  $(document).on("shiny:busy", function () {
    clearTimeout(minuterieFin);
    if (minuterieAffichage || (pastille && pastille.classList.contains("mbl-chargement--visible"))) return;
    minuterieAffichage = setTimeout(montrer, 400);
  });
  $(document).on("shiny:idle", function () {
    clearTimeout(minuterieFin);
    // Court délai : deux calculs qui s'enchaînent gardent la même pastille
    minuterieFin = setTimeout(cacher, 200);
  });

  // Notifications de progression : leur texte alimente la pastille
  new MutationObserver(function (mutations) {
    if (!pastille || !pastille.classList.contains("mbl-chargement--visible")) return;
    var ailleurs = mutations.some(function (m) { return !pastille.contains(m.target); });
    if (ailleurs) majTexte();
  }).observe(document.documentElement, { childList: true, subtree: true, characterData: true });

  // Suggestions : fermées dès le choix, sans attendre la réponse du serveur
  $(document).on("click", ".mbl-suggestion-item", function () {
    var liste = this.closest(".mbl-suggestions");
    if (liste) liste.classList.add("mbl-suggestions--fermee");
    var champ = this.closest(".mbl-selecteur-recherche");
    champ = champ && champ.querySelector("input[type=text]");
    if (champ) champ.blur();
  });
})();

// Accueil citoyen : « Les collectivités autour de moi ». La position est
// demandée au navigateur (avec son autorisation) et envoyée directement à
// geo.api.gouv.fr (API Découpage administratif de l'État), qui renvoie la
// commune ; seul son code INSEE est transmis au serveur Shiny.
(function () {
  var URL_GEO = "https://geo.api.gouv.fr/communes";
  function envoyer(prefixe, nom, valeur) {
    if (window.Shiny) Shiny.setInputValue(prefixe + nom, valeur, { priority: "event" });
  }
  $(document).on("click", "[data-autour]", function () {
    var bouton = this, prefixe = bouton.getAttribute("data-autour");
    var erreur = function (message) {
      bouton.classList.remove("en-cours");
      envoyer(prefixe, "autour_erreur", { message: message, n: Math.random() });
    };
    if (!navigator.geolocation) return erreur("Votre navigateur ne permet pas la localisation. Cherchez votre commune ci-dessus.");
    bouton.classList.add("en-cours");
    navigator.geolocation.getCurrentPosition(function (pos) {
      var url = URL_GEO + "?lat=" + pos.coords.latitude.toFixed(4) + "&lon=" + pos.coords.longitude.toFixed(4) +
                "&fields=code,nom&format=json";
      fetch(url).then(function (r) { return r.json(); }).then(function (communes) {
        bouton.classList.remove("en-cours");
        if (!communes || communes.length === 0) return erreur("Aucune commune française trouvée à votre position.");
        envoyer(prefixe, "autour_insee", { code: communes[0].code, n: Math.random() });
      }).catch(function () { erreur("Le service de localisation ne répond pas. Cherchez votre commune ci-dessus."); });
    }, function (e) {
      erreur(e && e.code === 1 ? "Localisation refusée. Cherchez votre commune ci-dessus."
                               : "Position introuvable. Cherchez votre commune ci-dessus.");
    }, { timeout: 10000, maximumAge: 600000 });
  });
})();
