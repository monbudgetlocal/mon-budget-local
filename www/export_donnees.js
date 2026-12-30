// Export des données d'une tuile, en CSV ou en Excel (.xlsx) — appelé par la
// fenêtre « Exporter » (www/export_image.js).
//
// Les graphiques portent leurs données dans l'attribut data-donnees (voir
// donnees_graphique(), R/graphique_taux.R) : années, séries, unités. Le
// tableau exporté a une ligne par année et une colonne par série. Sans
// graphique, le premier tableau visible de la tuile est repris tel quel.
// Le CSV suit l'usage français d'Excel (point-virgule, virgule décimale,
// UTF-8 avec BOM). Le fichier Excel est écrit ici, sans bibliothèque : une
// archive zip non compressée avec deux feuilles, « Données » et
// « Informations » (collectivité, tuile, période, source).
(function () {
  function visible(n) { return !!n && n.offsetParent !== null; }
  function net(s) { return (s || "").replace(/\s+/g, " ").trim(); }

  // ------------------------------------------------------------ lecture
  function depuisGraphiques(carte) {
    var svgs = Array.prototype.slice.call(carte.querySelectorAll("svg[data-donnees]"));
    var vus = svgs.filter(visible);
    if (!vus.length) vus = svgs.slice(0, 1);
    if (!vus.length) return null;
    var annees = {}, colonnes = [], signatures = {};
    // Plusieurs graphiques (montant et par habitant…) : colonnes précédées
    // du titre de leur graphique
    var titres = {};
    vus.forEach(function (svg) { titres[net(svg.getAttribute("aria-label"))] = true; });
    var prefixer = Object.keys(titres).length > 1;
    vus.forEach(function (svg) {
      var d;
      try { d = JSON.parse(svg.getAttribute("data-donnees")); } catch (err) { return; }
      var titre = net(svg.getAttribute("aria-label"));
      (d.series || []).forEach(function (s) {
        var entete = net(s.nom) || "Série";
        if (prefixer && titre) entete = titre + " · " + entete;
        if (s.unite) entete += " (" + s.unite + ")";
        var valeurs = {};
        (d.annees || []).forEach(function (a, i) {
          annees[a] = true;
          var v = s.valeurs && s.valeurs[i];
          valeurs[a] = v === null || v === undefined || !isFinite(v) ? null : v;
        });
        var sig = entete + "|" + JSON.stringify(valeurs);
        if (signatures[sig]) return; // même série dans deux dessins (écran large / étroit)
        signatures[sig] = true;
        colonnes.push({ entete: entete, valeurs: valeurs });
      });
    });
    if (!colonnes.length) return null;
    var liste = Object.keys(annees).map(Number).sort(function (a, b) { return a - b; });
    var lignes = [["Année"].concat(colonnes.map(function (c) { return c.entete; }))];
    liste.forEach(function (a) {
      lignes.push([a].concat(colonnes.map(function (c) { return c.valeurs[a]; })));
    });
    return lignes;
  }

  // Nombre écrit à la française (« 1 234,5 », « 15,9 % », « −0,9 M€ »)
  function nombreFr(t) {
    var s = net(t).replace(/[\u00a0\u202f ]/g, "").replace(/\u2212/g, "-");
    var m = s.match(/^([+-]?\d+(?:,\d+)?)(%|€|k€|M€|Md€|Mds€|€\/hab|ans?)?$/);
    if (!m) return null;
    var v = parseFloat(m[1].replace(",", "."));
    var mult = { "k€": 1e3, "M€": 1e6, "Md€": 1e9, "Mds€": 1e9 }[m[2]] || 1;
    return v * mult;
  }

  function depuisTableau(carte) {
    var tables = Array.prototype.slice.call(carte.querySelectorAll("table")).filter(visible);
    if (!tables.length) return null;
    var lignes = [];
    tables[0].querySelectorAll("tr").forEach(function (tr) {
      var l = [];
      tr.querySelectorAll("th, td").forEach(function (c) {
        var t = net(c.textContent);
        var v = lignes.length ? nombreFr(t) : null;
        l.push(v === null ? t : v);
      });
      if (l.length) lignes.push(l);
    });
    return lignes.length > 1 ? lignes : null;
  }

  // Tableau joint par le serveur (donnees_tableau(), R/graphique_taux.R)
  function depuisTableauJoint(carte) {
    var n = carte.querySelector(".ve-donnees[data-donnees]");
    if (!n) return null;
    try {
      var d = JSON.parse(n.getAttribute("data-donnees"));
      return [d.colonnes].concat(d.lignes || []);
    } catch (err) { return null; }
  }

  function lire(carte) {
    if (!carte) return null;
    return depuisTableauJoint(carte) || depuisGraphiques(carte) || depuisTableau(carte);
  }

  // ---------------------------------------------------------------- CSV
  function csv(lignes) {
    function cellule(v) {
      if (v === null || v === undefined) return "";
      if (typeof v === "number") return String(v).replace(".", ",");
      var s = String(v);
      return /[;"\n]/.test(s) ? '"' + s.replace(/"/g, '""') + '"' : s;
    }
    return "\ufeff" + lignes.map(function (l) { return l.map(cellule).join(";"); }).join("\r\n") + "\r\n";
  }

  // --------------------------------------------------------------- XLSX
  var TABLE_CRC = (function () {
    var t = [];
    for (var n = 0; n < 256; n++) {
      var c = n;
      for (var k = 0; k < 8; k++) c = c & 1 ? 0xedb88320 ^ (c >>> 1) : c >>> 1;
      t[n] = c >>> 0;
    }
    return t;
  })();
  function crc32(octets) {
    var c = 0xffffffff;
    for (var i = 0; i < octets.length; i++) c = TABLE_CRC[(c ^ octets[i]) & 0xff] ^ (c >>> 8);
    return (c ^ 0xffffffff) >>> 0;
  }
  function utf8(s) { return new TextEncoder().encode(s); }

  // Archive zip sans compression (méthode « stockée »)
  function zip(fichiers) {
    var morceaux = [], central = [], decalage = 0;
    function mot(v) { return [v & 0xff, (v >>> 8) & 0xff]; }
    function long(v) { return [v & 0xff, (v >>> 8) & 0xff, (v >>> 16) & 0xff, (v >>> 24) & 0xff]; }
    fichiers.forEach(function (f) {
      var nom = utf8(f.nom), donnees = utf8(f.contenu), crc = crc32(donnees);
      var entete = [].concat(long(0x04034b50), mot(20), mot(0x0800), mot(0), mot(0), mot(0x21),
        long(crc), long(donnees.length), long(donnees.length), mot(nom.length), mot(0));
      morceaux.push(new Uint8Array(entete), nom, donnees);
      central.push(new Uint8Array([].concat(long(0x02014b50), mot(20), mot(20), mot(0x0800), mot(0), mot(0), mot(0x21),
        long(crc), long(donnees.length), long(donnees.length), mot(nom.length), mot(0), mot(0), mot(0), mot(0),
        long(0), long(decalage))), nom);
      decalage += entete.length + nom.length + donnees.length;
    });
    var taille = central.reduce(function (s, m) { return s + m.length; }, 0);
    var fin = new Uint8Array([].concat(long(0x06054b50), mot(0), mot(0), mot(fichiers.length), mot(fichiers.length),
      long(taille), long(decalage), mot(0)));
    return new Blob(morceaux.concat(central, [fin]),
      { type: "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet" });
  }

  function echapper(s) {
    // Caractères de contrôle : interdits en XML, Excel refuserait le fichier
    return String(s).replace(/[\u0000-\u0008\u000b\u000c\u000e-\u001f\ufffe\uffff]/g, "").replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;").replace(/"/g, "&quot;");
  }
  function colonne(i) {
    var s = "";
    for (i++; i > 0; i = Math.floor((i - 1) / 26)) s = String.fromCharCode(65 + (i - 1) % 26) + s;
    return s;
  }
  function feuille(lignes, largeurs) {
    var cols = largeurs ? "<cols>" + largeurs.map(function (w, i) {
      return '<col min="' + (i + 1) + '" max="' + (i + 1) + '" width="' + w + '" customWidth="1"/>';
    }).join("") + "</cols>" : "";
    var corps = lignes.map(function (l, r) {
      return '<row r="' + (r + 1) + '">' + l.map(function (v, c) {
        var ref = colonne(c) + (r + 1);
        var style = r === 0 ? ' s="1"' : "";
        if (v === null || v === undefined || v === "") return "";
        if (typeof v === "number") return '<c r="' + ref + '"' + style + "><v>" + v + "</v></c>";
        return '<c r="' + ref + '" t="inlineStr"' + style + "><is><t>" + echapper(v) + "</t></is></c>";
      }).join("") + "</row>";
    }).join("");
    return '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' +
      '<worksheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">' +
      (lignes.length > 1 ? '<sheetViews><sheetView workbookViewId="0"><pane ySplit="1" topLeftCell="A2" state="frozen"/></sheetView></sheetViews>' : "") +
      cols + "<sheetData>" + corps + "</sheetData></worksheet>";
  }
  function xlsx(lignes, infos) {
    var largeurs = lignes[0].map(function (_, c) {
      var m = lignes.reduce(function (x, l) { return Math.max(x, String(l[c] === null ? "" : l[c]).length); }, 6);
      return Math.min(60, m + 2);
    });
    var fichiers = [
      { nom: "[Content_Types].xml", contenu: '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' +
        '<Types xmlns="http://schemas.openxmlformats.org/package/2006/content-types">' +
        '<Default Extension="rels" ContentType="application/vnd.openxmlformats-package.relationships+xml"/>' +
        '<Default Extension="xml" ContentType="application/xml"/>' +
        '<Override PartName="/xl/workbook.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml"/>' +
        '<Override PartName="/xl/worksheets/sheet1.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>' +
        '<Override PartName="/xl/worksheets/sheet2.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.worksheet+xml"/>' +
        '<Override PartName="/xl/styles.xml" ContentType="application/vnd.openxmlformats-officedocument.spreadsheetml.styles+xml"/>' +
        "</Types>" },
      { nom: "_rels/.rels", contenu: '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' +
        '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' +
        '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/officeDocument" Target="xl/workbook.xml"/>' +
        "</Relationships>" },
      { nom: "xl/workbook.xml", contenu: '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' +
        '<workbook xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main" ' +
        'xmlns:r="http://schemas.openxmlformats.org/officeDocument/2006/relationships"><sheets>' +
        '<sheet name="Données" sheetId="1" r:id="rId1"/><sheet name="Informations" sheetId="2" r:id="rId2"/>' +
        "</sheets></workbook>" },
      { nom: "xl/_rels/workbook.xml.rels", contenu: '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' +
        '<Relationships xmlns="http://schemas.openxmlformats.org/package/2006/relationships">' +
        '<Relationship Id="rId1" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet1.xml"/>' +
        '<Relationship Id="rId2" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/worksheet" Target="worksheets/sheet2.xml"/>' +
        '<Relationship Id="rId3" Type="http://schemas.openxmlformats.org/officeDocument/2006/relationships/styles" Target="styles.xml"/>' +
        "</Relationships>" },
      { nom: "xl/styles.xml", contenu: '<?xml version="1.0" encoding="UTF-8" standalone="yes"?>' +
        '<styleSheet xmlns="http://schemas.openxmlformats.org/spreadsheetml/2006/main">' +
        '<fonts count="2"><font><sz val="11"/><name val="Calibri"/></font><font><b/><sz val="11"/><name val="Calibri"/></font></fonts>' +
        '<fills count="2"><fill><patternFill patternType="none"/></fill><fill><patternFill patternType="gray125"/></fill></fills>' +
        '<borders count="1"><border><left/><right/><top/><bottom/><diagonal/></border></borders>' +
        '<cellStyleXfs count="1"><xf numFmtId="0" fontId="0" fillId="0" borderId="0"/></cellStyleXfs>' +
        '<cellXfs count="2"><xf numFmtId="0" fontId="0" fillId="0" borderId="0" xfId="0"/>' +
        '<xf numFmtId="0" fontId="1" fillId="0" borderId="0" xfId="0" applyFont="1"/></cellXfs>' +
        '<cellStyles count="1"><cellStyle name="Normal" xfId="0" builtinId="0"/></cellStyles>' +
        "</styleSheet>" },
      { nom: "xl/worksheets/sheet1.xml", contenu: feuille(lignes, largeurs) },
      { nom: "xl/worksheets/sheet2.xml", contenu: feuille([["Rubrique", "Valeur"]].concat(infos), [22, 80]) }
    ];
    return zip(fichiers);
  }

  // -------------------------------------------------------- téléchargement
  function telecharger(lignes, format, nom, infos) {
    var blob = format === "xlsx" ? xlsx(lignes, infos || [])
                                 : new Blob([csv(lignes)], { type: "text/csv;charset=utf-8" });
    var url = URL.createObjectURL(blob);
    var a = document.createElement("a");
    a.href = url;
    a.download = nom + (format === "xlsx" ? ".xlsx" : ".csv");
    document.body.appendChild(a);
    a.click();
    a.remove();
    // Safari sur iPhone demande d'abord une confirmation : le fichier doit
    // rester disponible le temps d'y répondre
    window.setTimeout(function () { URL.revokeObjectURL(url); }, 60000);
  }

  window.mblDonnees = { lire: lire, csv: csv, xlsx: xlsx, telecharger: telecharger };
})();
