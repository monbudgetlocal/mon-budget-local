// Rubrique « Comparer » (R/mod_comparer.R) : choix de l'indicateur dont le
// face-à-face affiche les courbes comparées.
function cmpChoisirIndicateur(ligne) {
  var carte = ligne.closest('.cmp-carte-face');
  if (!carte) return;
  var id = ligne.getAttribute('data-indicateur');
  carte.querySelectorAll('tr[data-indicateur]').forEach(function (tr) {
    tr.classList.toggle('actif', tr === ligne);
  });
  carte.querySelectorAll('.cmp-face-courbe').forEach(function (c) {
    var visible = c.getAttribute('data-indicateur') === id;
    c.hidden = !visible;
    c.classList.toggle('cmp-entree', visible);
  });
}
