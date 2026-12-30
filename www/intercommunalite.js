// Rubrique Intercommunalité : infobulle au survol des carrés de compétence,
// détail épinglé sous la ligne au clic (ou au toucher, ou à la touche Entrée)
(function () {
  var bulle = null;

  function contenu(carre, el) {
    el.textContent = "";
    var t = document.createElement("strong");
    t.textContent = carre.dataset.titre;
    el.appendChild(t);
    el.appendChild(document.createTextNode(carre.dataset.qui));
    if (carre.dataset.officiel) {
      var o = document.createElement("small");
      o.textContent = "Libellé BANATIC : " + carre.dataset.officiel;
      el.appendChild(o);
    }
  }

  function montrer(carre) {
    if (!bulle) {
      bulle = document.createElement("div");
      bulle.className = "ic-bulle";
      document.body.appendChild(bulle);
    }
    contenu(carre, bulle);
    bulle.style.display = "block";
    var r = carre.getBoundingClientRect();
    var gauche = Math.min(r.left + window.scrollX, window.scrollX + document.documentElement.clientWidth - bulle.offsetWidth - 8);
    bulle.style.left = Math.max(8, gauche) + "px";
    bulle.style.top = (r.bottom + window.scrollY + 6) + "px";
  }

  function cacher() { if (bulle) bulle.style.display = "none"; }

  function epingler(carre) {
    var ligne = carre.closest(".ic-ligne");
    var zone = ligne && ligne.querySelector(".ic-epingle");
    if (!zone) return;
    var actif = carre.classList.contains("ic-actif");
    ligne.querySelectorAll(".ic-carre.ic-actif").forEach(function (c) { c.classList.remove("ic-actif"); });
    zone.textContent = "";
    if (actif) return;
    carre.classList.add("ic-actif");
    var t = document.createElement("strong");
    t.textContent = carre.dataset.titre + " · ";
    zone.appendChild(t);
    zone.appendChild(document.createTextNode(carre.dataset.qui));
  }

  document.addEventListener("mouseover", function (e) {
    var c = e.target.closest && e.target.closest(".ic-carres .ic-carre");
    if (c) montrer(c);
  });
  document.addEventListener("mouseout", function (e) {
    if (e.target.closest && e.target.closest(".ic-carres .ic-carre")) cacher();
  });
  document.addEventListener("click", function (e) {
    var c = e.target.closest && e.target.closest(".ic-carres .ic-carre");
    if (c) { cacher(); epingler(c); }
  });
  document.addEventListener("keydown", function (e) {
    if (e.key !== "Enter" && e.key !== " ") return;
    var c = e.target.closest && e.target.closest(".ic-carres .ic-carre");
    if (c) { e.preventDefault(); epingler(c); }
  });
  document.addEventListener("scroll", cacher, true);
})();
