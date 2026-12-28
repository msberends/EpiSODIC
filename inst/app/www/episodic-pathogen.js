/*
# ===================================================================== #
#  This open-source project is publicly available at:                   #
#  https://github.com/msberends/EpiSODIC                                #
#                                                                       #
#  Licensed as GPL-v2.0.                                                #
#                                                                       #
#  Developed at the University Medical Center Groningen, and non-profit #
#  organisation Certe Medical Diagnostics & Advice, in the Netherlands. #
#                                                                       #
#  This R package is free software; you can freely use and distribute   #
#  it for both personal and commercial purposes under the terms of the  #
#  GNU General Public License version 2.0 (GNU GPL-2), as published by  #
#  the Free Software Foundation.                                        #
#                                                                       #
#  We created this package for both routine data analysis and academic  #
#  research and it was publicly released in the hope that it will be    #

/* The Pathogens screen in the browser: the rail's order, filter and
   find box, the tabs and the period. Choosing a pathogen, changing the
   period and opening a tab drawn by the server (Rt, Map, Tests, Detection
   settings) go to the server; everything else is a different look at
   what the panes already hold. The weekly chart and the earlier seasons
   are drawn by episodic-epidemic.js's chart code, made for this screen. */
(function () {
  "use strict";

  var rail = { sort: "activity", filter: "all", find: "" };
  var tab = "overview";
  var selected = null;
  var shown = null;
  var serverTabs = { rt: 1, map: 1, tests: 1, settings: 1 };

  function root() { return document.querySelector('.episodic-screen[data-screen="pathogens"]'); }
  function $(sel, r) { var x = r || root(); return x ? x.querySelector(sel) : null; }
  function $$(sel, r) { var x = r || root(); return x ? Array.prototype.slice.call(x.querySelectorAll(sel)) : []; }

  function send(name, value) {
    if (window.Shiny && window.Shiny.setInputValue) {
      window.Shiny.setInputValue(name, value, { priority: "event" });
    }
  }

  function charts() {
    if (window.episodicPathogenCharts) { window.episodicPathogenCharts.draw(); }
  }

  function applyRail() {
    var rows = $$(".episodic-pv-row[data-pv-row]");
    rows.forEach(function (row) {
      var ok = rail.filter === "all" ||
        (rail.filter === "seasonal" && row.getAttribute("data-pv-seasonal") === "1") ||
        (rail.filter === "signals" && row.getAttribute("data-pv-signals") === "1");
      if (ok && rail.find) { ok = row.getAttribute("data-pv-find").indexOf(rail.find) >= 0; }
      row.hidden = !ok;
      if (selected !== null && row.getAttribute("data-pv-row") === String(selected)) {
        row.setAttribute("aria-current", "true");
      } else {
        row.removeAttribute("aria-current");
      }
    });
    var list = $(".episodic-pv-rows");
    if (list) {
      var byName = function (a, b) { return a.getAttribute("data-pv-name").localeCompare(b.getAttribute("data-pv-name")); };
      var byTop = function (a, b) { return (+b.getAttribute("data-pv-top") - +a.getAttribute("data-pv-top")) || byName(a, b); };
      rows.sort(rail.sort === "az" ? byName : byTop).forEach(function (r) { list.appendChild(r); });
    }
    $$('[data-pv-seg="sort"] button').forEach(function (b) { b.setAttribute("aria-pressed", b.getAttribute("data-value") === rail.sort ? "true" : "false"); });
    $$("[data-pv-filter]").forEach(function (b) { b.setAttribute("aria-pressed", b.getAttribute("data-pv-filter") === rail.filter ? "true" : "false"); });
  }

  function syncTabs() {
    $$("[data-pv-tab]").forEach(function (b) { b.setAttribute("aria-selected", b.getAttribute("data-pv-tab") === tab ? "true" : "false"); });
    $$("[data-pv-panel]").forEach(function (p) {
      var id = p.getAttribute("data-pv-panel");
      p.hidden = id === "other" ? !serverTabs[tab] : id !== tab;
    });
    if (tab === "overview" || tab === "seasons") { setTimeout(charts, 0); }
  }

  function openTab(id) {
    tab = id;
    if (serverTabs[id]) { send("pathogen_tab", id); }
    syncTabs();
  }

  /* A new pathogen opens on its Overview; the same one, redrawn for a
     new period, keeps the tab the reader was on. */
  function mainArrived() {
    var main = $(".episodic-pv-main");
    var id = main ? main.getAttribute("data-pv-pathogen") : null;
    if (id !== shown) { shown = id; tab = "overview"; }
    if (id !== null) { selected = id; }
    if (serverTabs[tab]) { send("pathogen_tab", tab); }
    syncTabs();
    applyRail();
    charts();
  }

  document.addEventListener("click", function (ev) {
    var t = ev.target;
    if (!t || !t.closest || !t.closest('.episodic-screen[data-screen="pathogens"]')) { return; }
    if (t.closest(".episodic-cluster-link, [data-episodic-outbreak], [data-episodic-epidemic]")) { return; }
    var b;
    if ((b = t.closest("[data-pv-row]"))) {
      selected = b.getAttribute("data-pv-row");
      applyRail();
      send("pathogen_view_select", parseInt(selected, 10));
      var shell = document.querySelector(".episodic-shell");
      if (shell) { shell.setAttribute("data-pane", "dossier"); }
      return;
    }
    if ((b = t.closest('[data-pv-seg="sort"] button'))) { rail.sort = b.getAttribute("data-value"); applyRail(); return; }
    if ((b = t.closest("[data-pv-filter]"))) { rail.filter = b.getAttribute("data-pv-filter"); applyRail(); return; }
    if ((b = t.closest('[data-pv-seg="period"] button'))) {
      var value = b.getAttribute("data-value");
      if (value === "custom") {
        var range = $(".episodic-pv-range");
        if (range) { range.hidden = false; $(".episodic-pv-range-from", range).focus(); }
        return;
      }
      send("pathogen_view_period", { kind: value });
      return;
    }
    if ((b = t.closest("[data-pv-apply]"))) {
      var from = $(".episodic-pv-range-from").value;
      var to = $(".episodic-pv-range-to").value;
      if (from && to && from <= to) { send("pathogen_view_period", { kind: "custom", from: from, to: to }); }
      return;
    }
    if ((b = t.closest("[data-pv-tab], [data-pv-tab-open]"))) {
      ev.preventDefault();
      openTab(b.getAttribute("data-pv-tab") || b.getAttribute("data-pv-tab-open"));
      if (b.hasAttribute("data-pv-tab-open")) {
        var shell2 = document.querySelector(".episodic-shell");
        if (shell2) { shell2.setAttribute("data-pane", "dossier"); }
        var bar = $(".episodic-pv-main .episodic-ov-tabs");
        if (bar) { bar.scrollIntoView({ block: "start", behavior: "smooth" }); }
      }
    }
  });

  /* Enter and Space on a rail row, as on any other rail. */
  document.addEventListener("keydown", function (ev) {
    if (ev.key !== "Enter" && ev.key !== " ") { return; }
    var row = ev.target && ev.target.closest && ev.target.closest("[data-pv-row]");
    if (row) { ev.preventDefault(); row.click(); }
  });

  document.addEventListener("input", function (ev) {
    if (ev.target && ev.target.id === "episodic-pv-find") {
      rail.find = ev.target.value.trim().toLowerCase();
      applyRail();
    }
  });

  function register() {
    if (window.Shiny && window.Shiny.addCustomMessageHandler) {
      window.Shiny.addCustomMessageHandler("episodic_pathogen_view", function (msg) {
        selected = msg && msg.pathogen !== null && msg.pathogen !== undefined ? String(msg.pathogen) : null;
        applyRail();
      });
    }
    if (window.jQuery) {
      window.jQuery(document).on("shiny:value", function (ev) {
        if (ev.name === "pathogen_rail_pane") { setTimeout(applyRail, 0); }
        if (ev.name === "pathogen_main_pane") { setTimeout(mainArrived, 0); }
      });
    }
    /* The screen is drawn while hidden when another screen is on top;
       its chart is measured again once it comes on top. */
    var shell = document.querySelector(".episodic-shell");
    if (shell && window.MutationObserver) {
      new MutationObserver(function () {
        if (shell.getAttribute("data-view") === "pathogens") { setTimeout(charts, 0); }
      }).observe(shell, { attributes: true, attributeFilter: ["data-view"] });
    }
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", register);
  } else {
    register();
  }
})();
