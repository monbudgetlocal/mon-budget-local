// Rubrique « Recettes & dépenses » : zoom animé et bulle d'information.
(function () {
  // Zoom : un calque reprend la couleur de la zone cliquée et s'agrandit
  // jusqu'à couvrir la scène, puis le serveur affiche le niveau suivant.
  window.rdZoom = function (el, champ, cible) {
    var scene = el.closest(".rd-scene");
    masquerBulle();
    if (!scene) {
      Shiny.setInputValue(champ, cible, { priority: "event" });
      return;
    }
    var r = el.getBoundingClientRect();
    var s = scene.getBoundingClientRect();
    var calque = document.createElement("div");
    calque.className = "rd-calque";
    var fond = getComputedStyle(el).backgroundColor;
    calque.style.background = fond === "rgba(0, 0, 0, 0)" ? "#ffffff" : fond;
    calque.style.left = r.left - s.left + "px";
    calque.style.top = r.top - s.top + "px";
    calque.style.width = r.width + "px";
    calque.style.height = r.height + "px";
    scene.appendChild(calque);
    calque.getBoundingClientRect(); // applique la position de départ
    calque.style.left = "0px";
    calque.style.top = "0px";
    calque.style.width = s.width + "px";
    calque.style.height = s.height + "px";
    setTimeout(function () {
      Shiny.setInputValue(champ, cible, { priority: "event" });
    }, 300);
  };

  // Bulle noire qui suit la souris, alimentée par l'attribut data-info de
  // la zone survolée la plus précise.
  var bulle = null;
  function obtenirBulle() {
    if (!bulle) {
      bulle = document.createElement("div");
      bulle.className = "rd-bulle";
      document.body.appendChild(bulle);
    }
    return bulle;
  }
  function masquerBulle() {
    if (bulle) bulle.style.display = "none";
  }
  // Nouvelle scène (zoom, changement d'axe) : la zone survolée a disparu
  if (window.jQuery) window.jQuery(document).on("shiny:value", masquerBulle);

  // Bulle commune, aussi utilisée au toucher (www/infobulles_tactiles.js)
  function remplirBulle(texte) {
    var b = obtenirBulle();
    b.innerHTML = "";
    texte.split("\n").forEach(function (t, i) {
      var p = document.createElement(i === 0 ? "strong" : "span");
      p.textContent = t;
      b.appendChild(p);
    });
    b.style.display = "block";
    return b;
  }
  window.mblBulle = { remplir: remplirBulle, masquer: masquerBulle };

  document.addEventListener("mousemove", function (ev) {
    // Après un toucher, le navigateur simule un mouvement de souris : la
    // bulle tactile est déjà placée
    if (window.mblToucherRecent && window.mblToucherRecent()) return;
    var cible = ev.target.closest &&
      ev.target.closest(".rd-scene [data-info], .rd-tableau [data-info], .sf [data-info]");
    if (!cible) {
      masquerBulle();
      return;
    }
    var b = remplirBulle(cible.getAttribute("data-info"));
    var x = ev.clientX + 14;
    var y = ev.clientY + 16;
    var largeur = b.offsetWidth;
    var hauteur = b.offsetHeight;
    if (x + largeur > window.innerWidth - 8) x = ev.clientX - largeur - 14;
    if (y + hauteur > window.innerHeight - 8) y = ev.clientY - hauteur - 12;
    // Jamais hors de l'écran (écran étroit : la bulle ne tient d'aucun côté)
    x = Math.max(8, Math.min(x, window.innerWidth - largeur - 8));
    y = Math.max(8, y);
    b.style.left = x + "px";
    b.style.top = y + "px";
  });

  document.addEventListener("keydown", function (ev) {
    if (ev.key !== "Enter") return;
    var el = document.activeElement;
    // Les boutons (renvois) réagissent déjà d'eux-mêmes à Entrée
    if (el && el.tagName !== "BUTTON" && el.closest && el.closest(".rd-scene") && el.onclick) el.click();
  });

  // Légende cliquable des tuiles à graphique (Dette, Santé financière,
  // Investissement) : un clic sur une entrée masque ou affiche sa famille de
  // séries (barres, courbes…), sans aller-retour avec le serveur. Une famille
  // au moins reste affichée.
  function basculerFamille(entree) {
    var carte = entree.closest(".sf-carte");
    if (!carte) return;
    var famille = entree.getAttribute("data-famille");
    var classe = "sf-masque-" + famille;
    var familles = [];
    carte.querySelectorAll(".sf-legende-item--bascule[data-famille]").forEach(function (e) {
      var f = e.getAttribute("data-famille");
      if (familles.indexOf(f) < 0) familles.push(f);
    });
    var masquer = !carte.classList.contains(classe);
    var visibles = familles.filter(function (f) { return !carte.classList.contains("sf-masque-" + f); });
    if (masquer && visibles.length <= 1) return;
    carte.classList.toggle(classe, masquer);
    carte.querySelectorAll('.sf-legende-item--bascule[data-famille="' + famille + '"]').forEach(function (e) {
      e.setAttribute("aria-pressed", masquer ? "false" : "true");
    });
  }

  // Menu « + Comparer » : une case par moyenne, état commun à la tuile
  document.addEventListener("change", function (ev) {
    var c = ev.target.closest && ev.target.closest(".sf-comparer input[data-masque]");
    if (!c) return;
    var carte = c.closest(".sf-carte");
    if (!carte) return;
    var m = c.getAttribute("data-masque");
    carte.classList.toggle("sf-masque-" + m, !c.checked);
    carte.querySelectorAll('.sf-comparer input[data-masque="' + m + '"]').forEach(function (autre) {
      autre.checked = c.checked;
    });
  });

  // Lien « + moyenne de la strate » en bout de légende
  function basculerStrate(lien) {
    var carte = lien.closest(".sf-carte");
    if (!carte) return;
    var afficher = carte.classList.contains("sf-masque-strate");
    carte.classList.toggle("sf-masque-strate", !afficher);
    lien.setAttribute("aria-pressed", afficher ? "true" : "false");
    lien.textContent = afficher ? "− masquer la moyenne" : "+ comparer à la moyenne";
  }

  document.addEventListener("click", function (ev) {
    if (!ev.target.closest) return;
    var lien = ev.target.closest(".sf-lien-strate");
    if (lien) return basculerStrate(lien);
    var entree = ev.target.closest(".sf-legende-item--bascule");
    if (entree) basculerFamille(entree);
  });
  document.addEventListener("keydown", function (ev) {
    if (ev.key !== "Enter" && ev.key !== " ") return;
    var entree = ev.target.closest && ev.target.closest(".sf-legende-item--bascule");
    if (!entree) return;
    ev.preventDefault();
    basculerFamille(entree);
  });

  // Interrupteur « En taux / En montant » d'une tuile : bascule entre deux
  // vues déjà calculées (classes sf-vue-taux / sf-vue-montant sur la tuile)
  document.addEventListener("click", function (ev) {
    var bouton = ev.target.closest && ev.target.closest(".sf-vue button[data-vue]");
    if (!bouton) return;
    var carte = bouton.closest(".sf-carte");
    var vue = bouton.getAttribute("data-vue");
    bouton.parentNode.querySelectorAll("button[data-vue]").forEach(function (b) {
      var actif = b === bouton;
      b.classList.toggle("actif", actif);
      b.setAttribute("aria-pressed", actif ? "true" : "false");
      carte.classList.toggle("sf-vue-" + b.getAttribute("data-vue"), actif);
    });
  });

  // Case « Valeurs » d'une tuile : valeurs écrites sur ses graphiques
  document.addEventListener("change", function (ev) {
    var caseValeurs = ev.target.closest && ev.target.closest(".sf-bascule-valeurs input");
    if (!caseValeurs) return;
    var carte = caseValeurs.closest(".sf-carte");
    if (carte) carte.classList.toggle("sf-sans-valeurs", !caseValeurs.checked);
  });
})();
