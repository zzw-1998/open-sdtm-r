/* OpenSDTM-R Studio. Offline language switch. No remote catalogs. */
(function () {
  var NAV = {
    "Workbench Overview": "nav.overview",
    "Synthetic EDC Lab": "nav.edc",
    "Virtual Spec Explorer": "nav.spec",
    "SDTM 3.4 & XPT": "nav.xpt",
    "Automated QC": "nav.qc",
    "CLI & De-ID Audit": "nav.audit",
    "Master Spec": "tab.master",
    "Dataset Summary": "tab.datasets",
    "Project Codelist": "tab.codelist",
    "Finding Test Map": "tab.tests",
    "Visits, Rules and SUPP": "tab.visits",
    "Data Preview": "tab.data",
    "Variable Metadata": "tab.vars",
    "Double-Run Parity": "tab.parity"
  };

  function applyLang(payload) {
    if (!payload) {
      return;
    }
    var lang = payload.lang === "en" ? "en" : "zh";
    var dict = payload.dict || {};
    document.documentElement.lang = payload.html_lang || (lang === "zh" ? "zh-CN" : "en");
    if (payload.title) {
      document.title = payload.title;
    }
    var nodes = document.querySelectorAll("[data-i18n]");
    for (var i = 0; i < nodes.length; i++) {
      var el = nodes[i];
      var key = el.getAttribute("data-i18n");
      if (!key || !Object.prototype.hasOwnProperty.call(dict, key)) {
        continue;
      }
      var text = dict[key];
      if (text == null) {
        continue;
      }
      if (el.getAttribute("data-i18n-html") === "1") {
        el.innerHTML = String(text);
      } else {
        el.textContent = String(text);
      }
    }
    var links = document.querySelectorAll("a[data-value], button.nav-link[data-value]");
    for (var j = 0; j < links.length; j++) {
      var link = links[j];
      if (link.querySelector("[data-i18n]")) {
        continue;
      }
      var navKey = NAV[link.getAttribute("data-value")];
      if (navKey && Object.prototype.hasOwnProperty.call(dict, navKey)) {
        link.textContent = String(dict[navKey]);
      }
    }
    var buttons = document.querySelectorAll(".lang-switch [data-lang]");
    for (var k = 0; k < buttons.length; k++) {
      var btn = buttons[k];
      var on = btn.getAttribute("data-lang") === lang;
      if (on) {
        btn.classList.add("is-active");
      } else {
        btn.classList.remove("is-active");
      }
      btn.setAttribute("aria-pressed", on ? "true" : "false");
    }
  }

  function register() {
    if (!window.Shiny || !Shiny.addCustomMessageHandler) {
      window.setTimeout(register, 15);
      return;
    }
    if (window.__opensdtmI18n) {
      return;
    }
    window.__opensdtmI18n = true;
    Shiny.addCustomMessageHandler("opensdtm_set_lang", applyLang);
  }

  register();
})();
