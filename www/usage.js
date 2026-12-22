// Le journal d'usage, côté navigateur (cf. R/usage.R).
//
// Annonce à Shiny (input$usage) les gestes de la personne : onglet ouvert,
// filtre changé, bouton cliqué, section dépliée. Écouté sur tout le document,
// un nouvel onglet est donc suivi sans rien ajouter ici.
//
// Seul le NOM du réglage part, jamais sa valeur : ni date, ni texte saisi, ni
// mot de passe.
(function () {
  "use strict";

  var DELAI_GESTE = 3000; // ms entre un geste et le changement qu'il provoque
  var CHAMP = ".shiny-input-container, .action-button";
  // Calendriers et listes s'ouvrent parfois hors du champ, en fin de page.
  var FLOTTANT = ".datepicker, .air-datepicker, .selectize-dropdown, .dropdown-menu";

  function texte(el) {
    return el ? el.textContent.replace(/\s+/g, " ").trim() : "";
  }

  // L'onglet principal, et les sous-onglets ouverts dedans.
  function endroit() {
    var lien = document.querySelector("#nav .nav-link.active");
    if (!lien) return { onglet: "", sous_onglet: "" };
    var cible = lien.getAttribute("data-bs-target") || lien.getAttribute("href");
    var volet = cible && cible.charAt(0) === "#" ?
      document.getElementById(cible.slice(1)) : null;
    var sous = volet ? Array.from(volet.querySelectorAll(".nav-link.active")) : [];
    return {
      onglet: texte(lien),
      sous_onglet: sous.filter(function (l) { return l.offsetParent !== null; })
        .map(texte).join(" > ")
    };
  }

  function annonce(action, cible) {
    if (!window.Shiny || !Shiny.setInputValue) return;
    var geste = endroit();
    geste.action = action;
    geste.cible = cible || "";
    Shiny.setInputValue("usage", geste, { priority: "event" });
  }

  // Le dernier champ touché. Il distingue un filtre changé par la personne
  // d'un filtre que le serveur garnit tout seul.
  var champ = null, quand = 0;
  function touche(ev) {
    if (!ev.target.closest) return;
    var c = ev.target.closest(CHAMP);
    if (c) champ = c;
    else if (!ev.target.closest(FLOTTANT)) champ = null;
    quand = Date.now();
  }
  ["pointerdown", "pointerup", "keydown"].forEach(function (t) {
    document.addEventListener(t, touche, true);
  });

  // Un bouton est désigné par son identifiant : son libellé peut changer (la
  // pastille des données porte une date). Un filtre, par son titre.
  function nom(c, id) {
    if (c.matches(".action-button")) return id;
    var titre = c.querySelector(".control-label");
    return texte(titre || c.querySelector("label")) || id;
  }

  $(document).on("shiny:inputchanged", function (ev) {
    if (!ev.el || !champ || Date.now() - quand > DELAI_GESTE) return;
    var c = $(ev.el).closest(CHAMP)[0];
    if (!c || c !== champ || c.closest("#login_screen")) return;
    annonce(c.matches(".action-button") ? "bouton" : "filtre", nom(c, ev.name));
  });

  document.addEventListener("click", function (ev) {
    var lien = ev.target.closest && ev.target.closest(".shiny-download-link");
    if (lien) annonce("bouton", lien.id);
  }, true);

  document.addEventListener("shown.bs.tab", function () { annonce("onglet"); });

  document.addEventListener("shown.bs.collapse", function (ev) {
    var section = ev.target.closest(".accordion-item");
    if (section) annonce("section", texte(section.querySelector(".accordion-title")));
  });
})();
