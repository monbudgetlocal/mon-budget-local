// Bouton « Bêta test » (R/beta_test.R) : une remarque sur la page, sur un
// élément pointé ou sur l'ensemble du site, avec un message facultatif. Le
// serveur l'enregistre et répond par le message « beta-reponse ».
(function () {
  var C = window.MBL_BETA, R = window.MBLReperage;
  if (!C || !R) return;
  var ui = {}, cible = null, pointage = false, attente = null;

  function el(tag, cls, texte) {
    var n = document.createElement(tag);
    if (cls) n.className = cls;
    if (texte != null) n.textContent = texte;
    return n;
  }
  function bouton(cls, texte, f) {
    var b = el("button", cls, texte);
    b.type = "button";
    b.addEventListener("click", f);
    return b;
  }
  // Date de fin incluse, à l'heure de Paris
  function termine() {
    var jour = new Intl.DateTimeFormat("fr-CA", { timeZone: "Europe/Paris", year: "numeric", month: "2-digit", day: "2-digit" });
    var p = {};
    jour.formatToParts(new Date()).forEach(function (x) { p[x.type] = x.value; });
    return p.year + "-" + p.month + "-" + p.day > C.fin;
  }
  function dansBeta(n) { return n && n.closest && n.closest(".bt-ui"); }
  function valeur(nom) {
    var c = ui.panneau.querySelector("input[name='" + nom + "']:checked");
    return c ? c.value : "";
  }

  // ---- Panneau ----
  function choix(nom, legende, options) {
    var f = el("fieldset", "bt-choix");
    f.appendChild(el("legend", null, legende));
    var groupe = el("div", "bt-options");
    Object.keys(options).forEach(function (cle) {
      var l = el("label", "bt-option"), i = el("input");
      i.type = "radio"; i.name = nom; i.value = cle;
      l.appendChild(i);
      l.appendChild(el("span", null, options[cle]));
      groupe.appendChild(l);
    });
    f.appendChild(groupe);
    return f;
  }
  function construire() {
    ui.bouton = bouton("bt-ui bt-bouton", "Bêta test", function () { ui.panneau.hidden ? ouvrir() : fermer(); });
    ui.bouton.setAttribute("aria-expanded", "false");

    ui.panneau = el("form", "bt-ui bt-panneau");
    ui.panneau.hidden = true;
    ui.panneau.noValidate = true;
    ui.panneau.setAttribute("role", "dialog");
    ui.panneau.setAttribute("aria-label", "Laisser une remarque");
    var tete = el("div", "bt-tete");
    tete.appendChild(el("h2", null, "Votre remarque"));
    var x = bouton("bt-fermer", "×", fermer);
    x.setAttribute("aria-label", "Fermer");
    tete.appendChild(x);
    ui.panneau.appendChild(tete);

    ui.saisie = el("div", "bt-saisie");
    ui.saisie.appendChild(choix("bt-portee", "Sur quoi ?", C.portees));
    ui.cible = el("div", "bt-cible");
    ui.cible.hidden = true;
    ui.cible.appendChild(ui.cibleNom = el("span"));
    ui.cible.appendChild(bouton("bt-lien", "Changer", function () { pointer(true); }));
    ui.saisie.appendChild(ui.cible);
    ui.saisie.appendChild(choix("bt-genre", "Quel genre ?", C.genres));
    var l = el("label", "bt-message");
    l.appendChild(ui.legende = el("span"));
    ui.message = el("textarea");
    ui.message.rows = 4;
    ui.message.maxLength = C.max;
    l.appendChild(ui.message);
    ui.saisie.appendChild(l);
    ui.saisie.appendChild(el("p", "bt-aide", "N'indiquez pas de nom ni de coordonnées. La page et la collectivité affichées sont jointes."));
    ui.erreur = el("p", "bt-erreur");
    ui.erreur.setAttribute("role", "alert");
    ui.saisie.appendChild(ui.erreur);
    ui.envoyer = el("button", "bt-envoyer", "Envoyer");
    ui.envoyer.type = "submit";
    ui.saisie.appendChild(ui.envoyer);
    ui.saisie.appendChild(el("p", "bt-aide", "Vos remarques sont attendues jusqu'au " + C.fin_texte + "."));
    ui.panneau.appendChild(ui.saisie);

    ui.merci = el("div", "bt-merci");
    ui.merci.hidden = true;
    ui.merci.setAttribute("role", "status");
    ui.merci.appendChild(el("p", null, "Merci, votre remarque est enregistrée."));
    ui.merci.appendChild(bouton("bt-secondaire", "Laisser une autre remarque", function () { vider(); ouvrir(); }));
    ui.panneau.appendChild(ui.merci);

    ui.consigne = el("div", "bt-ui bt-consigne");
    ui.consigne.hidden = true;
    ui.consigne.appendChild(el("span", null, "Choisissez l'élément concerné sur la page."));
    ui.consigne.appendChild(bouton("bt-lien", "Annuler", function () { pointer(false); }));
    ui.cadre = el("div", "bt-ui bt-cadre");
    ui.cadre.hidden = true;

    [ui.cadre, ui.consigne, ui.panneau, ui.bouton].forEach(function (n) { document.body.appendChild(n); });
    ui.panneau.addEventListener("change", function (e) {
      if (e.target.name === "bt-portee") {
        if (e.target.value === "element") pointer(true); else cible = null;
      }
      actualiser();
    });
    ui.panneau.addEventListener("submit", function (e) { e.preventDefault(); envoyer(); });
    vider();
  }
  function cocher(nom, v) {
    ui.panneau.querySelectorAll("input[name='" + nom + "']").forEach(function (i) { i.checked = i.value === v; });
  }
  function vider() {
    cible = null;
    cocher("bt-portee", "page");
    cocher("bt-genre", "");
    ui.message.value = "";
    ui.merci.hidden = true;
    ui.saisie.hidden = false;
    actualiser();
  }
  function actualiser() {
    ui.erreur.textContent = "";
    ui.cible.hidden = !cible;
    if (cible) ui.cibleNom.textContent = cible.nom;
    ui.legende.textContent = valeur("bt-portee") === "site" ? "Votre message" : "Votre message (facultatif)";
  }
  function ouvrir() {
    if (termine()) { ui.bouton.hidden = true; return; }
    if (!ui.merci.hidden) vider();
    ui.panneau.hidden = false;
    ui.bouton.setAttribute("aria-expanded", "true");
    ui.panneau.querySelector("input:checked").focus();
  }
  function fermer() {
    ui.panneau.hidden = true;
    ui.bouton.setAttribute("aria-expanded", "false");
    ui.bouton.focus();
  }

  // ---- Choix d'un élément : le clic n'atteint pas la page ----
  function pointer(v) {
    pointage = v;
    document.body.classList.toggle("bt-pointage", v);
    ui.consigne.hidden = !v;
    ui.panneau.hidden = v;
    ui.bouton.hidden = v;
    if (!v) {
      ui.cadre.hidden = true;
      if (!cible) cocher("bt-portee", "page");
      actualiser();
      ui.message.focus();
    }
  }
  function encadrer(n) {
    var r = n.getBoundingClientRect();
    ui.cadre.style.top = r.top + "px";
    ui.cadre.style.left = r.left + "px";
    ui.cadre.style.width = r.width + "px";
    ui.cadre.style.height = r.height + "px";
    ui.cadre.hidden = false;
  }
  window.addEventListener("mousemove", function (e) {
    if (!pointage) return;
    if (dansBeta(e.target) || e.target === document.body || e.target === document.documentElement) ui.cadre.hidden = true;
    else encadrer(e.target);
  }, true);
  ["click", "mousedown", "mouseup", "pointerdown", "pointerup", "touchstart", "touchend"].forEach(function (type) {
    window.addEventListener(type, function (e) {
      if (!pointage || dansBeta(e.target)) return;
      // Le défilement au doigt et le clic qui suit un toucher sont conservés
      if (type.indexOf("touch") !== 0) e.preventDefault();
      e.stopPropagation();
      if (type !== "click" || e.target.nodeType !== 1) return;
      var n = e.target;
      cible = {
        nom: R.court(R.tuile(n) || n.textContent || n.getAttribute("aria-label") || "Élément de la page", 60),
        tuile: R.tuile(n), element: R.decrire(n), selecteur: R.selecteur(n), texte_element: R.court(n.textContent, 120)
      };
      pointer(false);
    }, { capture: true, passive: type.indexOf("touch") === 0 });
  });
  window.addEventListener("keydown", function (e) {
    if (e.key !== "Escape" || !ui.panneau) return;
    if (pointage) { e.stopPropagation(); pointer(false); }
    else if (!ui.panneau.hidden) { e.stopPropagation(); fermer(); }
  }, true);

  // ---- Envoi ----
  function refuser(texte, secours) {
    ui.erreur.textContent = texte;
    if (secours && C.contact) {
      var a = el("a", null, "Envoyez-la par courriel");
      a.href = /^https:/.test(C.contact) ? C.contact :
        "mailto:" + C.contact + "?subject=" + encodeURIComponent("Mon budget local, bêta test") +
        "&body=" + encodeURIComponent(ui.message.value + "\r\n\r\nPage : " + location.href +
          (R.collectivite() ? "\r\nCollectivité : " + R.collectivite() : ""));
      ui.erreur.appendChild(document.createTextNode(" "));
      ui.erreur.appendChild(a);
      ui.erreur.appendChild(document.createTextNode(" ou réessayez plus tard."));
    }
  }
  function finAttente() {
    window.clearTimeout(attente);
    attente = null;
    ui.envoyer.disabled = false;
    ui.envoyer.textContent = "Envoyer";
  }
  function envoyer() {
    if (attente) return;
    var portee = valeur("bt-portee"), genre = valeur("bt-genre"), message = ui.message.value.trim();
    if (!genre) return refuser("Indiquez le genre de votre remarque.");
    if (portee === "site" && !message) { refuser("Écrivez un message pour une remarque sur l'ensemble du site."); ui.message.focus(); return; }
    var r = { portee: portee, genre: genre, message: message, adresse: R.adresse(), rubrique: R.rubrique(),
              collectivite: R.collectivite(), largeur: window.innerWidth };
    if (portee === "element" && cible) {
      ["tuile", "element", "selecteur", "texte_element"].forEach(function (k) { r[k] = cible[k]; });
    }
    ui.erreur.textContent = "";
    ui.envoyer.disabled = true;
    ui.envoyer.textContent = "Envoi en cours";
    attente = window.setTimeout(function () { finAttente(); refuser("Votre remarque n'a pas pu être enregistrée.", true); }, 20000);
    Shiny.setInputValue("beta_remarque", r, { priority: "event" });
  }

  function demarrer() {
    if (termine()) return;
    construire();
    Shiny.addCustomMessageHandler("beta-reponse", function (m) {
      if (!attente) return;
      finAttente();
      if (!m.ok) return refuser(m.message, true);
      ui.saisie.hidden = true;
      ui.merci.hidden = false;
      ui.merci.querySelector("button").focus();
    });
    document.addEventListener("click", function (e) {
      if (e.target.closest && e.target.closest(".bt-ouvrir")) ouvrir();
    });
  }
  if (window.jQuery) jQuery(document).one("shiny:connected", demarrer);
})();
