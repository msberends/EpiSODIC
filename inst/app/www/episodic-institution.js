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
#  useful, but it comes WITHOUT ANY WARRANTY OR LIABILITY.              #
# ===================================================================== #
*/

/* The Institutions screen in the browser: the rail's order, filter and
   find box, the tabs and the period. Only choosing an institution and
   changing the period go to the server; everything else is a different
   look at what the panes already hold. Its own `data-in-*` attributes,
   so that nothing here is picked up by episodic-outbreak.js, and the
   other way round. Opening an outbreak from a dot or a reference is
   episodic-nav.js's, as everywhere. */
(function () {
  "use strict";

  var rail = { sort: "open", filter: "all", find: "" };
  var tab = "overview";
  var selected = null;
  var shown = null;

  function root() { return document.querySelector('.episodic-screen[data-screen="institutions"]'); }
  function $(sel, r) { var x = r || root(); return x ? x.querySelector(sel) : null; }
  function $$(sel, r) { var x = r || root(); return x ? Array.prototype.slice.call(x.querySelectorAll(sel)) : []; }

  function send(name, value) {
    if (window.Shiny && window.Shiny.setInputValue) {
      window.Shiny.setInputValue(name, value, { priority: "event" });
    }
  }

  function applyRail() {
    $$(".episodic-ov-row[data-in-row]").forEach(function (row) {
      var ok = rail.filter === "all" || row.getAttribute("data-in-open") === "1";
      if (ok && rail.find) { ok = row.getAttribute("data-in-find").indexOf(rail.find) >= 0; }
      row.hidden = !ok;
      if (selected !== null && row.getAttribute("data-in-row") === String(selected)) {
        row.setAttribute("aria-current", "true");
      } else {
        row.removeAttribute("aria-current");
      }
    });
    var byName = function (a, b) { return a.getAttribute("data-in-name").localeCompare(b.getAttribute("data-in-name")); };
    var byTop = function (a, b) { return (+b.getAttribute("data-in-top") - +a.getAttribute("data-in-top")) || byName(a, b); };
    var order = rail.sort === "az" ? byName : byTop;
    $$(".episodic-ov-group").forEach(function (g) {
      var list = $(".episodic-ov-group-rows", g);
      var rows = $$(".episodic-ov-row", list);
      rows.sort(order).forEach(function (r) { list.appendChild(r); });
      g.hidden = rows.every(function (r) { return r.hidden; });
    });
    var groups = $(".episodic-in-rail-groups");
    if (groups) { $$(".episodic-ov-group", groups).sort(order).forEach(function (g) { groups.appendChild(g); }); }
    $$('[data-in-seg="sort"] button').forEach(function (b) { b.setAttribute("aria-pressed", b.getAttribute("data-value") === rail.sort ? "true" : "false"); });
    $$("[data-in-filter]").forEach(function (b) { b.setAttribute("aria-pressed", b.getAttribute("data-in-filter") === rail.filter ? "true" : "false"); });
  }

  function syncTabs() {
    $$("[data-in-tab]").forEach(function (b) { b.setAttribute("aria-selected", b.getAttribute("data-in-tab") === tab ? "true" : "false"); });
    $$("[data-in-panel]").forEach(function (p) { p.hidden = p.getAttribute("data-in-panel") !== tab; });
  }

  /* A new institution opens on its Overview; the same one, redrawn for
     a new period, keeps the tab the reader was on. */
  function mainArrived() {
    var main = $(".episodic-in-main");
    var id = main ? main.getAttribute("data-in-institution") : null;
    if (id !== shown) { shown = id; tab = "overview"; }
    if (id !== null) { selected = id; }
    syncTabs();
    applyRail();
  }

  document.addEventListener("click", function (ev) {
    var t = ev.target;
    if (!t || !t.closest || !t.closest('.episodic-screen[data-screen="institutions"]')) { return; }
    var b;
    if ((b = t.closest("[data-in-row]"))) {
      selected = b.getAttribute("data-in-row");
      applyRail();
      send("institution_select", parseInt(selected, 10));
      var shell = document.querySelector(".episodic-shell");
      if (shell) { shell.setAttribute("data-pane", "dossier"); }
      return;
    }
    if ((b = t.closest('[data-in-seg="sort"] button'))) { rail.sort = b.getAttribute("data-value"); applyRail(); return; }
    if ((b = t.closest("[data-in-filter]"))) { rail.filter = b.getAttribute("data-in-filter"); applyRail(); return; }
    if ((b = t.closest('[data-in-seg="period"] button'))) {
      var value = b.getAttribute("data-value");
      if (value === "custom") {
        var range = $(".episodic-in-range");
        if (range) { range.hidden = false; $(".episodic-in-range-from", range).focus(); }
        return;
      }
      send("institution_period", { kind: value });
      return;
    }
    if ((b = t.closest("[data-in-apply]"))) {
      var from = $(".episodic-in-range-from").value;
      var to = $(".episodic-in-range-to").value;
      if (from && to && from <= to) { send("institution_period", { kind: "custom", from: from, to: to }); }
      return;
    }
    if ((b = t.closest("[data-in-tab], [data-in-tab-open]"))) {
      ev.preventDefault();
      tab = b.getAttribute("data-in-tab") || b.getAttribute("data-in-tab-open");
      syncTabs();
      var shell2 = document.querySelector(".episodic-shell");
      if (b.hasAttribute("data-in-tab-open")) {
        if (shell2) { shell2.setAttribute("data-pane", "dossier"); }
        var bar = $(".episodic-in-main .episodic-ov-tabs");
        if (bar) { bar.scrollIntoView({ block: "start", behavior: "smooth" }); }
      }
    }
  });

  /* Enter and Space on a rail row, as on any other rail. */
  document.addEventListener("keydown", function (ev) {
    if (ev.key !== "Enter" && ev.key !== " ") { return; }
    var row = ev.target && ev.target.closest && ev.target.closest("[data-in-row]");
    if (row) { ev.preventDefault(); row.click(); }
  });

  document.addEventListener("input", function (ev) {
    if (ev.target && ev.target.id === "episodic-in-find") {
      rail.find = ev.target.value.trim().toLowerCase();
      applyRail();
    }
  });

  /* Each pane arrives on its own; the rail keeps the reader's order,
     filter and selection across a re-render. Through jQuery, as in
     episodic-nav.js: Shiny raises shiny:value with jQuery's trigger(). */
  function register() {
    if (window.Shiny && window.Shiny.addCustomMessageHandler) {
      window.Shiny.addCustomMessageHandler("episodic_institution", function (msg) {
        selected = msg && msg.institution !== null && msg.institution !== undefined ? String(msg.institution) : null;
        applyRail();
      });
    }
    if (window.jQuery) {
      window.jQuery(document).on("shiny:value", function (ev) {
        if (ev.name === "institution_rail_pane") { setTimeout(applyRail, 0); }
        if (ev.name === "institution_main_pane") { setTimeout(mainArrived, 0); }
      });
    }
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", register);
  } else {
    register();
  }
})();
