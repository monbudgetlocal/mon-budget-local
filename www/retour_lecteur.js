// Retour des lecteurs : au clic, le message est préparé avec la page et la
// collectivité affichées. Rien ne part sans l'accord du lecteur, qui voit le
// texte dans sa messagerie et l'envoie lui-même.
(function () {
  function visible(n) { return n && n.getClientRects().length > 0; }
  function texte(selecteur) {
    var l = document.querySelectorAll(selecteur);
    for (var i = 0; i < l.length; i++) {
      if (visible(l[i])) return l[i].textContent.replace(/\s+/g, " ").trim();
    }
    return "";
  }
  document.addEventListener("click", function (e) {
    var lien = e.target.closest && e.target.closest("a.mbl-retour-lecteur");
    if (!lien) return;
    var titre = document.querySelectorAll(".mbl-contexte .ve-nom");
    var nom = "";
    for (var i = 0; i < titre.length; i++) {
      if (visible(titre[i])) { nom = ((titre[i].firstChild || {}).nodeValue || titre[i].textContent).trim(); break; }
    }
    var rubrique = texte(".mbl-contexte .ve-rubrique") || texte(".mbl-info h1") || "Accueil";
    var corps = "Ma remarque\r\n\r\n\r\n\r\n--\r\nPage : " + rubrique + (nom ? "\r\nCollectivité : " + nom : "") +
      "\r\nAdresse : " + location.href;
    lien.href = lien.href.split("?")[0] + "?subject=" + encodeURIComponent("Mon budget local, " + (nom ? nom + ", " : "") + rubrique) +
      "&body=" + encodeURIComponent(corps);
  }, true);

  // Page d'information ouverte ou quittée : retour en haut
  var pages = /^#(methode|mentions|accueil)$/;
  window.addEventListener("hashchange", function () {
    if (pages.test(location.hash)) window.scrollTo(0, 0);
  });
})();
