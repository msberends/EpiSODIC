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

/* The Outbreaks screen in the browser.
 *
 * The server sends each pane once per outbreak, with the values its
 * charts are drawn from in `.episodic-ov-data`. Everything a reader does
 * to look at those values differently (the scope, the weeks before the
 * first case, the colouring, the tab, the rail's order and filter) is
 * handled here and costs no round trip. What the reader records goes to
 * the server as the same events the earlier form sent. */

(function () {
  "use strict";

  var SVGNS = "http://www.w3.org/2000/svg";
  var DAY = 86400000;
  var state = { scope: null, weeks: 8, colour: "none", tab: "overview", cluster: null };
  var data = null;

  /* ------------------------------------------------------------ *
   * Small helpers                                                 *
   * ------------------------------------------------------------ */

  /* Both surveillance screens are in the page at once, each with its
     own rail, main pane and assessment pane; everything here acts on
     the screen in view, or on the one whose pane just arrived. */
  var forced = null;
  /* On a Mac the shortcut is spelled with the Command sign, as macOS
     itself spells it; Ctrl works there as well. */
  var MAC = /mac|iphone|ipad/i.test((navigator.userAgentData && navigator.userAgentData.platform) || navigator.platform || "");
  function macKeys(root) {
    if (!MAC) { return; }
    (root || document).querySelectorAll("[data-ov-mac]").forEach(function (k) { k.textContent = k.getAttribute("data-ov-mac"); });
  }
  function view() {
    if (forced) { return forced; }
    var shell = document.querySelector(".episodic-shell");
    return shell && shell.getAttribute("data-view") === "epidemics" ? "epidemics" : "outbreaks";
  }
  function screenRoot() {
    return document.querySelector('.episodic-screen[data-screen="' + view() + '"]') || document;
  }
  function $(sel, root) { return (root || screenRoot()).querySelector(sel); }
  function $$(sel, root) { return Array.prototype.slice.call((root || screenRoot()).querySelectorAll(sel)); }

  function fmt(template, values) {
    return String(template || "").replace(/\{(\w+)\}/g, function (m, k) {
      return values && values[k] !== undefined && values[k] !== null ? values[k] : m;
    });
  }

  /* A sentence as nodes: like fmt(), but {pathogen} goes in as the
     server's italicised markup (escaped there), so a taxon is never set
     upright. Every other value stays text. */
  function rich(template, values) {
    var out = [];
    var last = 0;
    var re = /\{(\w+)\}/g;
    var m;
    template = String(template || "");
    while ((m = re.exec(template)) !== null) {
      out.push(template.slice(last, m.index));
      if (m[1] === "pathogen" && data.pathogenHtml) {
        var span = document.createElement("span");
        span.innerHTML = data.pathogenHtml;
        out.push(span);
      } else {
        var v = values ? values[m[1]] : undefined;
        out.push(v !== undefined && v !== null ? String(v) : m[0]);
      }
      last = re.lastIndex;
    }
    out.push(template.slice(last));
    return out;
  }

  /* The pathogen in the bulk list: the row carries it as escaped markup
     with the taxon in italics. */
  function bulkName(row) {
    var span = el("span", { "class": "episodic-ov-bulk-name" });
    var html = row.getAttribute("data-ov-pathogen-html");
    if (html) { span.innerHTML = html; } else { span.textContent = row.getAttribute("data-ov-pathogen") || ""; }
    return span;
  }

  function setRich(host, parts) {
    host.textContent = "";
    append(host, parts);
  }

  function day(iso) {
    var p = String(iso).slice(0, 10).split("-");
    return Date.UTC(+p[0], +p[1] - 1, +p[2]);
  }

  function iso(ms) { return new Date(ms).toISOString().slice(0, 10); }

  function dayMonth(ms) {
    var d = new Date(ms);
    return fmt(data.dayMonth, { day: d.getUTCDate(), month: data.months[d.getUTCMonth()] });
  }

  function el(tag, attrs, children) {
    var node = document.createElement(tag);
    setAttrs(node, attrs);
    append(node, children);
    return node;
  }

  function svg(tag, attrs, children) {
    var node = document.createElementNS(SVGNS, tag);
    setAttrs(node, attrs);
    append(node, children);
    return node;
  }

  function setAttrs(node, attrs) {
    if (!attrs) { return; }
    Object.keys(attrs).forEach(function (k) {
      if (attrs[k] === null || attrs[k] === undefined || attrs[k] === false) { return; }
      if (k === "text") { node.textContent = attrs[k]; } else { node.setAttribute(k, attrs[k]); }
    });
  }

  function append(node, children) {
    if (children === undefined || children === null) { return; }
    if (!Array.isArray(children)) { children = [children]; }
    children.forEach(function (c) {
      if (c === null || c === undefined || c === false) { return; }
      node.appendChild(typeof c === "string" || typeof c === "number" ? document.createTextNode(String(c)) : c);
    });
  }

  function cssVar(name) {
    var v = getComputedStyle(document.documentElement).getPropertyValue("--episodic-" + name);
    return v.trim();
  }

  function send(name, value) {
    if (window.Shiny && window.Shiny.setInputValue) {
      window.Shiny.setInputValue(name, value, { priority: "event" });
    }
  }

  function typing(target) {
    if (!target) { return false; }
    var tag = target.tagName;
    return tag === "TEXTAREA" || tag === "SELECT" || (tag === "INPUT" && target.type !== "checkbox") || target.isContentEditable;
  }

  /* ------------------------------------------------------------ *
   * The cases in view                                             *
   * ------------------------------------------------------------ */

  function scopeFlag(c) {
    if (state.scope === "ward") { return c.w; }
    if (state.scope === "institution") { return c.i; }
    return c.r;
  }

  function windowStart() { return day(data.first) - state.weeks * 7 * DAY; }

  function casesInView() {
    var from = windowStart();
    return data.cases.filter(function (c) {
      return (c.self || scopeFlag(c)) && day(c.d) >= from;
    });
  }

  function clusterById(id) {
    var list = data.clusters || [];
    for (var i = 0; i < list.length; i++) { if (list[i].id === id) { return list[i]; } }
    return null;
  }

  var OTHER = ["chart-other-outbreak", "secondary", "quaternary", "quinary-soft", "tertiary-strong"];

  function otherColours(cases) {
    var ids = [];
    cases.forEach(function (c) { if (!c.self && c.o !== null && ids.indexOf(c.o) < 0) { ids.push(c.o); } });
    var map = {};
    ids.forEach(function (id, i) { map[id] = cssVar(OTHER[i % OTHER.length]); });
    return map;
  }

  function boxColour(c, others) {
    if (!c.self) {
      return c.o !== null ? others[c.o] : cssVar("chart-no-outbreak");
    }
    if (state.colour === "sex") {
      return c.s === "F" ? cssVar("chart-female") : c.s === "M" ? cssVar("chart-male") : cssVar("faint");
    }
    if (state.colour === "region") {
      return c.x ? cssVar("chart-wider-signal") : cssVar("chart-this-only");
    }
    return cssVar("chart-bars");
  }

  /* A case's tooltip (episodic-charts.js): its date, then the outbreak it
     is in, where it was, and who. */
  function caseTip(c) {
    var lines = [dayMonth(day(c.d))];
    if (c.self) {
      lines.push(fmt(data.t["curve.this"], { ref: data.ref }));
    } else if (c.o !== null) {
      var cl = clusterById(c.o);
      lines.push(fmt(data.t["curve.tip_other"], { ref: cl ? (cl.under || cl.ref) : "" }));
    } else {
      lines.push(data.t["curve.tip_none"]);
    }
    if (c.p) { lines.push(c.p); }
    var sex = c.s === "F" ? data.t["curve.female"] : c.s === "M" ? data.t["curve.male"] : "";
    var age = c.a === null || c.a === undefined ? "" : fmt(data.t["headline.aged_one"], { age: c.a });
    var who = [sex, age].filter(function (x) { return x; }).join(" \u00b7 ");
    if (who) { lines.push(who); }
    if (c.self && c.x) { lines.push(data.t["curve.tip_wider"]); }
    return lines.join("\n");
  }

  /* ------------------------------------------------------------ *
   * The epicurve                                                  *
   * ------------------------------------------------------------ */

  function drawCurve() {
    var host = $('[data-ov-chart="curve"]');
    if (!host) { return; }
    host.textContent = "";
    var start = windowStart();
    var end = day(data.asof);
    var nd = Math.round((end - start) / DAY) + 1;
    var cases = casesInView();
    var others = otherColours(cases);
    var byDay = {};
    cases.forEach(function (c) {
      var k = Math.round((day(c.d) - start) / DAY);
      (byDay[k] = byDay[k] || []).push(c);
    });
    var max = 0;
    Object.keys(byDay).forEach(function (k) { max = Math.max(max, byDay[k].length); });
    /* The estimate is of the stream's own days: drawn only while the
       chart shows exactly those. */
    var expected = {};
    if (state.scope === data.ownScope) {
      (data.nowcast || []).forEach(function (v) {
        var k = Math.round((day(v.d) - start) / DAY);
        if (k >= 0 && (byDay[k] || []).length === v.n) {
          expected[k] = v;
          max = Math.max(max, v.high);
        }
      });
    }
    var marks = {};
    (data.detections || []).forEach(function (d) {
      var k = Math.round((day(d.d) - start) / DAY);
      (marks[k] = marks[k] || []).push(data.detectorNames[d.k] || d.k);
    });
    var boxH = max <= 6 ? 12 : Math.max(3, Math.floor((96 - 14) / max) - 2);
    var withAxis = max > 10;

    var wrap = el("div", { "class": "episodic-ov-curve-wrap" });
    if (withAxis) {
      var axis = el("div", { "class": "episodic-ov-curve-axis" });
      [max, Math.round(max / 2), 0].forEach(function (v) { axis.appendChild(el("span", { text: v })); });
      wrap.appendChild(axis);
    }
    var plot = el("div", { "class": "episodic-ov-curve-plot" });
    var cols = el("div", { "class": "episodic-ov-curve-cols" });
    var ticks = el("div", { "class": "episodic-ov-curve-ticks" });
    /* At most ten dates, and no more than about 48 pixels each allow
       (a phone's width holds six), every one, two, four or more weeks.
       A pane drawn while hidden has no width of its own yet; the
       window's stands in for it. */
    var width = host.clientWidth || document.documentElement.clientWidth;
    var most = Math.max(2, Math.min(10, Math.floor(width / 48)));
    var tickEvery = [1, 2, 4, 8, 13, 26, 52].filter(function (k) { return nd / 7 / k <= most; })[0] || 52;
    for (var i = 0; i < nd; i++) {
      var ms = start + i * DAY;
      var col = el("div", { "class": "episodic-ov-col" + (i >= nd - data.incomplete ? " episodic-ov-col-delay" : "") });
      if (marks[i]) {
        col.appendChild(el("span", { "class": "episodic-ov-mark", "data-episodic-tip": dayMonth(ms) + "\n" + fmt(data.t["curve.fired"], { detectors: marks[i].join(", ") }) }));
      }
      if (expected[i]) {
        var v = expected[i];
        col.appendChild(el("div", { "class": "episodic-ov-expected-line", style: "block-size:" + (v.high - v.mid) * (boxH + 2) + "px" }));
        col.appendChild(el("div", {
          "class": "episodic-ov-expected",
          "data-episodic-tip": v.tip,
          style: "block-size:" + ((v.mid - v.n) * (boxH + 2) - 2) + "px"
        }));
      }
      var list = (byDay[i] || []).slice().sort(function (a, b) { return a.self - b.self; });
      list.forEach(function (c) {
        col.appendChild(el("div", {
          "class": "episodic-ov-box",
          "data-episodic-tip": caseTip(c),
          style: "block-size:" + boxH + "px;background:" + boxColour(c, others)
        }));
      });
      cols.appendChild(col);
      var d = new Date(ms);
      var wk = Math.round((ms - day(data.first)) / DAY / 7);
      var label = d.getUTCDay() === 1 && ((wk % tickEvery) + tickEvery) % tickEvery === 0 ? dayMonth(ms) : "";
      ticks.appendChild(el("div", { text: label }));
    }
    plot.appendChild(cols);
    plot.appendChild(ticks);

    var first = day(data.first);
    var last = day(data.last);
    var pre = Math.round((first - start) / DAY);
    var running = Math.round((last - first) / DAY) + 1;
    var free = Math.max(0, Math.round((end - last) / DAY));
    var runLabel = fmt(data.t[running === 1 ? "curve.day_with" : "curve.days_with"], { n: running });
    var freeLabel = free > 0 ? fmt(data.t[free === 1 ? "curve.day_free" : "curve.days_free"], { n: free }) : "";
    var spans = el("div", { "class": "episodic-ov-curve-spans" }, [
      el("div", { "class": "episodic-ov-span-lines" }, [
        el("div", { style: "flex:" + pre + " 1 0" }),
        el("div", { "class": "episodic-ov-span-running", style: "flex:" + running + " 1 0" }),
        free > 0 ? el("div", { "class": "episodic-ov-span-free", style: "flex:" + free + " 1 0" }) : null
      ]),
      el("div", { "class": "episodic-ov-span-labels" }, [
        el("div", { style: "flex:" + pre + " 1 0" }),
        el("div", { "class": "episodic-ov-span-label-pair", style: "flex:" + (running + free) + " 1 0" }, [
          el("span", { "class": "episodic-ov-span-running-label", text: runLabel }),
          freeLabel ? el("span", { "class": "episodic-ov-span-free-label", text: freeLabel }) : null
        ])
      ])
    ]);
    plot.appendChild(spans);
    wrap.appendChild(plot);
    host.appendChild(wrap);

    drawCurveLegend(cases, others, Object.keys(expected).length > 0);
    drawCurveNote(cases);
  }

  function legendItem(colour, text, cls) {
    return el("span", { "class": "episodic-ov-legend-item" }, [
      el("i", { "class": "episodic-ov-swatch" + (cls ? " " + cls : ""), style: colour ? "background:" + colour : null }),
      text
    ]);
  }

  function drawCurveLegend(cases, others, withExpected) {
    var host = $('[data-ov-legend="curve"]');
    if (!host) { return; }
    host.textContent = "";
    Object.keys(others).forEach(function (id) {
      var cl = clusterById(+id);
      host.appendChild(legendItem(others[id], cl ? (cl.under || cl.ref) + " " + cl.place : id));
    });
    if (cases.some(function (c) { return !c.self && c.o === null; })) {
      host.appendChild(legendItem(cssVar("chart-no-outbreak"), data.t["curve.no_outbreak"]));
    }
    if (state.colour === "sex") {
      host.appendChild(legendItem(cssVar("chart-male"), data.t["curve.male"]));
      host.appendChild(legendItem(cssVar("chart-female"), data.t["curve.female"]));
    } else if (state.colour === "region") {
      host.appendChild(legendItem(cssVar("chart-wider-signal"), data.t["curve.wider"]));
      host.appendChild(legendItem(cssVar("chart-this-only"), data.t["curve.only_this"]));
    } else {
      host.appendChild(legendItem(cssVar("chart-bars"), fmt(data.t["curve.this"], { ref: data.ref })));
    }
    host.appendChild(el("span", { "class": "episodic-ov-legend-item" }, [el("i", { "class": "episodic-ov-mark" }), data.t["curve.detection"]]));
    if (withExpected) {
      host.appendChild(legendItem(null, data.t["curve.nowcast"], "episodic-ov-swatch-nowcast"));
    }
    if (data.incomplete > 0) {
      host.appendChild(legendItem(null, data.t["curve.delay"], "episodic-ov-swatch-delay"));
    }
  }

  function scopeName() {
    return data.scopes[state.scope] || "";
  }

  function drawCurveNote(cases) {
    var host = $('[data-ov-note="curve"]');
    if (!host) { return; }
    var own = cases.filter(function (c) { return c.self; }).length;
    var inOther = cases.filter(function (c) { return !c.self && c.o !== null; }).length;
    var none = cases.filter(function (c) { return !c.self && c.o === null; }).length;
    var values = { place: scopeName(), date: dayMonth(windowStart()), pathogen: data.pathogen, n: own, ref: data.ref, total: cases.length, part: inOther, m: none };
    var parts = data.scoped ?
      rich(inOther + none === 0 ? data.t["curve.note_alone"] : data.t["curve.note_more"], values) : [data.t["curve.no_scope"]];
    if (data.expected !== null && data.expected !== undefined) {
      parts.push(" " + fmt(data.t["curve.expected"], { ref: data.ref, expected: data.expected }));
    }
    parts.push(" " + data.t["curve.hover"]);
    setRich(host, parts);
  }

  /* ------------------------------------------------------------ *
   * In context: the lanes                                         *
   * ------------------------------------------------------------ */

  function drawLanes() {
    var host = $('[data-ov-chart="lanes"]');
    if (!host) { return; }
    host.textContent = "";
    var start = windowStart();
    var end = day(data.asof);
    var span = (end - start) / DAY + 1;
    var pos = function (ms) { return Math.round(((ms - start) / DAY + 0.5) / span * 1000) / 10; };
    var cases = casesInView();

    var grid = el("div", { "class": "episodic-ov-lane-grid" });
    var axis = el("div", { "class": "episodic-ov-lane-axis" });
    /* At most seven dates, about what the track holds in the dossier's
       width, every one, two, four or more weeks; on a narrower track,
       fewer (below, once its width is known). */
    var every = [1, 2, 4, 8, 13, 26, 52].filter(function (k) { return span / 7 / k <= 7; })[0] || 52;
    for (var t = start; t <= end; t += DAY) {
      var d = new Date(t);
      var wk = Math.round((t - day(data.first)) / DAY / 7);
      if (d.getUTCDay() === 1 && ((wk % every) + every) % every === 0) {
        axis.appendChild(el("span", { style: "inset-inline-start:" + pos(t) + "%", text: dayMonth(t) }));
      }
    }
    grid.appendChild(el("span"));
    grid.appendChild(axis);
    grid.appendChild(el("span", { "class": "episodic-ov-cap episodic-ov-lane-cases", text: data.t["lanes.cases"] }));

    var winL = pos(day(data.first));
    var winW = Math.max(0.5, pos(day(data.last)) - winL);

    /* Another cluster's reference, as a link that opens it: the click is
       picked up by episodic-nav.js, which asks the server, and the server
       opens an epidemic on the Epidemics screen. */
    function refLink(id, text, epidemic) {
      var attrs = { "class": "episodic-cluster-link", role: "link", tabindex: "0", text: text };
      attrs[epidemic ? "data-episodic-epidemic" : "data-episodic-outbreak"] = id;
      return el("span", attrs);
    }

    function lane(name, chip, chipClass, sub, list, colour, self, of, chipLink, chipEpidemic) {
      /* A day's cases stack 8px apart, the track growing to hold them up
         to 120px; beyond that they move closer together. */
      var perDay = {};
      list.forEach(function (c) { perDay[c.d] = (perDay[c.d] || 0) + 1; });
      var most = Math.max.apply(null, [1].concat(Object.keys(perDay).map(function (k) { return perDay[k]; })));
      var trackH = Math.max(62, Math.min(120, 12 + most * 8 + 6));
      var step = most > 1 ? Math.min(8, (trackH - 12 - 8 - 4) / (most - 1)) : 8;
      var seen = {};
      var dots = list.map(function (c) {
        seen[c.d] = (seen[c.d] || 0) + 1;
        return el("span", {
          "class": "episodic-ov-lane-dot",
          "data-episodic-tip": caseTip(c),
          style: "inset-inline-start:" + pos(day(c.d)) + "%;inset-block-end:" + (12 + (seen[c.d] - 1) * step).toFixed(1) + "px;background:" + colour
        });
      });
      var cls = self ? " episodic-ov-lane-self" : "";
      grid.appendChild(el("div", { "class": "episodic-ov-lane-name" + cls }, [
        el("div", { "class": "episodic-ov-lane-title" }, [
          typeof name === "string" ? el("span", { text: name }) : el("span", {}, name),
          chipLink ? el("span", { "class": "episodic-ov-chip " + chipClass }, [refLink(chipLink, chip, chipEpidemic)])
            : el("span", { "class": "episodic-ov-chip " + chipClass, text: chip })
        ]),
        el("div", { "class": "episodic-ov-hint", text: sub })
      ]));
      grid.appendChild(el("div", { "class": "episodic-ov-lane-track" + cls, style: "min-block-size:" + trackH + "px" }, [
        el("div", { "class": "episodic-ov-lane-window", style: "inset-inline-start:" + winL + "%;inline-size:" + winW + "%" })
      ].concat(dots)));
      grid.appendChild(el("div", { "class": "episodic-ov-lane-n" + cls, text: of ? fmt(data.t["lanes.k_of_n"], { part: list.length, n: of }) : list.length }));
    }

    function heading(text) {
      grid.appendChild(el("div", { "class": "episodic-ov-cap episodic-ov-lane-heading", text: text }));
    }

    var clusters = (data.clusters || []).filter(function (cl) {
      return cases.some(function (c) { return c.m.indexOf(cl.id) >= 0; });
    });
    var above = clusters.filter(function (cl) { return cl.depth > data.depth; });
    var same = clusters.filter(function (cl) { return cl.depth === data.depth; });
    var finer = clusters.filter(function (cl) { return cl.depth < data.depth; });
    var ofCluster = function (cl) { return cases.filter(function (c) { return c.m.indexOf(cl.id) >= 0; }); };
    var others = otherColours(cases);
    var colourOf = function (cl) { return others[cl.id] || cssVar("chart-no-outbreak"); };
    var chipFor = function (cl) {
      return cl.under ? [fmt(data.t["lanes.under"], { ref: cl.under }), "episodic-ov-chip-detection", cl.underId, cl.underEpidemic === 1] : [data.t["lanes.open"], "episodic-ov-chip-level", null];
    };
    var nameOf = function (cl) { return [refLink(cl.id, cl.ref, cl.epidemic === 1), " " + cl.place]; };

    if (above.length) {
      heading(data.t["lanes.above"]);
      above.forEach(function (cl) {
        var c = chipFor(cl);
        lane(nameOf(cl), c[0], c[1], cl.level, ofCluster(cl), cssVar("chart-no-outbreak"), false, cl.n, c[2], c[3]);
      });
    }
    heading(data.levelLabel);
    lane(data.ref + " " + data.place, data.t["lanes.this"], "episodic-ov-chip-self", data.levelLabel,
      cases.filter(function (c) { return c.self; }), cssVar("chart-this-lane"), true, null);
    same.forEach(function (cl) {
      var c = chipFor(cl);
      lane(nameOf(cl), c[0], c[1], cl.level, ofCluster(cl), colourOf(cl), false, cl.n, c[2], c[3]);
    });
    var finerDepths = [];
    finer.forEach(function (cl) { if (finerDepths.indexOf(cl.level) < 0) { finerDepths.push(cl.level); } });
    finerDepths.forEach(function (lv) {
      heading(lv);
      finer.filter(function (cl) { return cl.level === lv; }).forEach(function (cl) {
        var c = chipFor(cl);
        lane(nameOf(cl), c[0], c[1], cl.level, ofCluster(cl), colourOf(cl), false, cl.n, c[2], c[3]);
      });
    });
    var none = cases.filter(function (c) { return !c.self && c.o === null && !c.m.some(function (id) { var cl = clusterById(id); return cl && !cl.epidemic; }); });
    if (none.length) {
      heading(data.t["lanes.none_group"]);
      var places = [];
      none.forEach(function (c) { if (c.p && places.indexOf(c.p) < 0) { places.push(c.p); } });
      lane(data.t["lanes.in_none"], data.t["lanes.no_dossier"], "episodic-ov-chip-grey", places.slice(0, 3).join(", "), none, cssVar("chart-no-outbreak"), false, null);
    }
    host.appendChild(grid);
    /* A date needs about 48 pixels: on a narrow track every other one
       is left out, then every other again, until they no longer touch. */
    var width = axis.clientWidth;
    var spans = Array.prototype.slice.call(axis.children);
    if (width > 0 && spans.length > 1) {
      var gap = (parseFloat(spans[1].style.insetInlineStart) - parseFloat(spans[0].style.insetInlineStart)) / 100 * width;
      var keep = 1;
      while (gap * keep < 48 && keep < spans.length) { keep *= 2; }
      spans.forEach(function (sp, k) { if (k % keep !== 0) { axis.removeChild(sp); } });
    }

    var note = $('[data-ov-note="lanes"]');
    if (note) {
      var parts = [fmt(data.t["lanes.window"], { ref: data.ref, from: dayMonth(day(data.first)), to: dayMonth(day(data.last)) })];
      if (clusters.length === 0) {
        parts.push(" ");
        parts = parts.concat(rich(data.t["lanes.alone"], { place: scopeName() }));
      }
      parts.push(" " + data.t["lanes.note"]);
      setRich(note, parts);
    }
  }

  /* ------------------------------------------------------------ *
   * In context: five years at this place                          *
   * ------------------------------------------------------------ */

  function drawHistory() {
    var host = $('[data-ov-chart="history"]');
    if (!host || !data.history) { return; }
    host.textContent = "";
    var h = data.history;
    var n = h.length;
    var x0 = 40;
    var x1 = 880;
    var bw = (x1 - x0) / n;
    var max = 1;
    h.forEach(function (r) { max = Math.max(max, r.n_pathogen + r.n_other); });
    /* The y axis breaks come from R (the scales package); the top is the
       last. */
    var breaks = data.historyAxis && data.historyAxis.length > 1 ? data.historyAxis : [0, Math.ceil(max / 2), Math.ceil(max / 2) * 2];
    var top = breaks[breaks.length - 1];
    var y = function (v) { return 160 - v / top * 140; };
    var firstMonth = data.first.slice(0, 7);
    var lastMonth = data.last.slice(0, 7);
    var root = svg("svg", { viewBox: "0 0 900 200", role: "img", "class": "episodic-ov-history-svg", "aria-label": fmt(data.t["hist.aria"], { place: data.historyPlace }) });
    var iFirst = -1;
    var iLast = -1;
    h.forEach(function (r, i) {
      var m = r.month_start.slice(0, 7);
      if (m === firstMonth) { iFirst = i; }
      if (m === lastMonth) { iLast = i; }
    });
    if (iFirst >= 0) {
      var wx = x0 + iFirst * bw;
      var ww = ((iLast >= 0 ? iLast : n - 1) - iFirst + 1) * bw;
      root.appendChild(svg("rect", { x: wx, y: 10, width: ww, height: 150, "class": "episodic-ov-hist-window" }));
      root.appendChild(svg("text", { x: wx - 4, y: 22, "font-size": 11, "text-anchor": "end", "class": "episodic-ov-hist-window-label", text: data.ref }));
    }
    breaks.forEach(function (v) {
      root.appendChild(svg("line", { x1: x0, x2: x1, y1: y(v), y2: y(v), "class": "episodic-ov-hist-grid" }));
      root.appendChild(svg("text", { x: 32, y: y(v), "font-size": 11, "text-anchor": "end", "dominant-baseline": "middle", "class": "episodic-ov-hist-label", text: v }));
    });
    h.forEach(function (r, i) {
      var x = x0 + i * bw + 1.5;
      var w = Math.max(1, bw - 3);
      /* The month still running is drawn faint: a few days of it are
         not a month with few cases. */
      var partial = r.partial ? " episodic-ov-hist-partial" : "";
      if (r.n_other > 0) {
        root.appendChild(svg("rect", { x: x, y: y(r.n_other), width: w, height: 160 - y(r.n_other), "class": "episodic-ov-hist-other" + partial }));
      }
      if (r.n_pathogen > 0) {
        root.appendChild(svg("rect", { x: x, y: y(r.n_other + r.n_pathogen), width: w, height: y(r.n_other) - y(r.n_other + r.n_pathogen), "class": "episodic-ov-hist-pathogen" + partial }));
      }
      if (r.month_start.slice(5, 7) === "01") {
        root.appendChild(svg("line", { x1: x0 + i * bw, x2: x0 + i * bw, y1: 160, y2: 166, "class": "episodic-ov-hist-axis" }));
        root.appendChild(svg("text", { x: x0 + i * bw, y: 180, "font-size": 11.5, "class": "episodic-ov-hist-year", text: r.month_start.slice(0, 4) }));
      } else if (i === 0 && 13 - +r.month_start.slice(5, 7) >= 4) {
        /* A first year that starts after January is named too, where
           there is room before the next. */
        root.appendChild(svg("text", { x: x0, y: 180, "font-size": 11.5, "class": "episodic-ov-hist-year", text: r.month_start.slice(0, 4) }));
      }
    });
    root.appendChild(svg("line", { x1: x0, x2: x1, y1: 160, y2: 160, "class": "episodic-ov-hist-axis" }));
    /* The whole month answers the pointer, with both its counts. */
    h.forEach(function (r, i) {
      root.appendChild(svg("rect", { x: x0 + i * bw, y: 10, width: bw, height: 150, "class": "episodic-chart-hit", "data-episodic-tip": r.tip }));
    });
    host.appendChild(root);
    drawFacts(iFirst);
  }

  function drawFacts(iFirst) {
    var host = $("[data-ov-facts]");
    if (!host) { return; }
    host.textContent = "";
    var h = data.history;
    var before = iFirst >= 0 ? h.slice(0, iFirst) : h;
    var sum = 0;
    var most = 0;
    var other = 0;
    before.forEach(function (r) { sum += r.n_pathogen; most = Math.max(most, r.n_pathogen); });
    h.forEach(function (r) { other += r.n_other; });
    var own = data.cases.filter(function (c) { return c.self; }).length;
    var days = Math.round((day(data.last) - day(data.first)) / DAY) + 1;
    var inScope = (data.clusters || []).filter(function (cl) {
      return !cl.epidemic && casesInView().some(function (c) { return c.m.indexOf(cl.id) >= 0; });
    }).length;
    var facts = [
      ["primary", rich(data.t["hist.fact_before"], { n: sum }), fmt(data.t["hist.fact_before_sub"], { months: before.length, most: most })],
      ["this", fmt(data.t["hist.fact_this"], { n: own, days: days }), fmt(data.t["hist.fact_this_sub"], { ref: data.ref, from: dayMonth(day(data.first)), to: dayMonth(day(data.last)) })],
      ["other", fmt(data.t["hist.fact_others"], { n: other }), fmt(data.t["hist.fact_others_sub"], { months: h.length })],
      ["detection", inScope === 0 ? data.t["hist.fact_alone"] : fmt(data.t["lanes.k_of_n"], { part: inScope, n: inScope }), fmt(data.t["hist.fact_alone_sub"], { place: scopeName(), n: inScope })]
    ];
    facts.forEach(function (f) {
      host.appendChild(el("div", { "class": "episodic-ov-fact episodic-ov-fact-" + f[0] }, [
        el("div", { "class": "episodic-ov-fact-big" }, f[1]),
        el("div", { "class": "episodic-ov-fact-small", text: f[2] })
      ]));
    });
  }

  /* ------------------------------------------------------------ *
   * The detections track in the assessment pane                   *
   * ------------------------------------------------------------ */

  function drawTrack() {
    var host = $('[data-ov-chart="track"]');
    if (!host || !data || String(host.closest("[data-ov-cluster]").getAttribute("data-ov-cluster")) !== String(data.id)) { return; }
    host.textContent = "";
    var keys = Object.keys(data.detectorNames);
    var first = day(data.first);
    var end = day(data.asof);
    var span = Math.max(14, (end - first) / DAY);
    var X = function (ms) { return Math.round((78 + (ms - first) / DAY / span * 262) * 10) / 10; };
    var rowY = function (i) { return 10 + i * 20; };
    var fired = {};
    (data.detections || []).forEach(function (d) { (fired[d.k] = fired[d.k] || []).push(d); });
    var root = svg("svg", { viewBox: "0 0 352 150", role: "group", "class": "episodic-ov-track-svg" });
    keys.forEach(function (k, i) {
      /* The same button as a detector's name in the text: it opens the
         detectors modal. */
      var name = svg("foreignObject", { x: 0, y: rowY(i) - 8, width: 76, height: 16 });
      name.appendChild(el("button", {
        type: "button",
        "class": "episodic-detector-link episodic-ov-track-name" + (fired[k] ? "" : " episodic-ov-track-off"),
        "data-episodic-detector": k,
        "aria-haspopup": "dialog",
        text: data.detectorNames[k]
      }));
      root.appendChild(name);
      root.appendChild(svg("line", { x1: 78, x2: 346, y1: rowY(i), y2: rowY(i), "class": "episodic-ov-track-lane" }));
    });
    /* The cases of a day stacked within the room under the last
       detector's lane: 22 units, so a busy day is a column of thin boxes
       rather than one that climbs into the detectors' rows. */
    var own = data.cases.filter(function (c) { return c.self; });
    var perDay = {};
    own.forEach(function (c) { perDay[c.d] = (perDay[c.d] || 0) + 1; });
    var most = Math.max.apply(null, [1].concat(Object.keys(perDay).map(function (k) { return perDay[k]; })));
    var caseStep = Math.min(8, 22 / most);
    var caseH = Math.max(1, caseStep - (caseStep >= 4 ? 1 : 0.4));
    var seen = {};
    own.forEach(function (c) {
      seen[c.d] = (seen[c.d] || 0) + 1;
      root.appendChild(svg("rect", { x: X(day(c.d)) - 2, y: 119 - seen[c.d] * caseStep, width: 4, height: caseH, rx: caseH >= 3 ? 1 : 0, "class": "episodic-ov-track-case", "data-episodic-tip": caseTip(c) }));
    });
    root.appendChild(svg("text", { x: 0, y: 112, "font-size": 10.5, "dominant-baseline": "middle", "class": "episodic-ov-track-label", text: data.t["lanes.cases"] }));
    root.appendChild(svg("line", { x1: X(end), x2: X(end), y1: 2, y2: 122, "class": "episodic-ov-track-now" }));
    root.appendChild(svg("text", { x: X(end), y: 146, "font-size": 10, "text-anchor": "end", "class": "episodic-ov-track-label", text: dayMonth(end) }));
    /* Runs in a row of one detector with the same number of cases are
       one bar from the first to the last, labelled once: a daily
       schedule re-detects an unchanged outbreak every day. */
    keys.forEach(function (k, i) {
      var groups = [];
      var seenDay = {};
      (fired[k] || []).slice().sort(function (a, b) { return day(a.d) - day(b.d); }).forEach(function (d) {
        if (seenDay[d.d]) { return; }
        seenDay[d.d] = true;
        var g = groups[groups.length - 1];
        if (g && g.n === d.n) { g.to = d.d; g.runs += 1; } else { groups.push({ from: d.d, to: d.d, n: d.n, runs: 1 }); }
      });
      groups.forEach(function (g) {
        var x0 = X(day(g.from));
        var x1 = X(day(g.to));
        var tip = [
          data.detectorNames[k],
          g.runs > 1 ? fmt(data.t["track.tip_span"], { from: dayMonth(day(g.from)), to: dayMonth(day(g.to)) }) : dayMonth(day(g.from)),
          g.runs > 1 ? fmt(data.t["track.tip_runs"], { n: g.runs }) : data.t["track.tip_run"],
          g.n === 1 ? data.t["track.tip_case"] : fmt(data.t["track.tip_cases"], { n: g.n })
        ].join("\n");
        var parts = [];
        if (x1 - x0 > 1) {
          parts.push(svg("rect", { x: x0 - 6.5, y: rowY(i) - 6.5, width: x1 - x0 + 13, height: 13, rx: 6.5, "class": "episodic-ov-track-dot" }));
        } else {
          parts.push(svg("circle", { cx: x0, cy: rowY(i), r: 6.5, "class": "episodic-ov-track-dot" }));
        }
        parts.push(svg("text", { x: x1, y: rowY(i), "font-size": 8.5, "font-weight": 700, "text-anchor": "middle", "dominant-baseline": "central", "class": "episodic-ov-track-dot-n", text: g.n }));
        root.appendChild(svg("g", { "data-episodic-tip": tip }, parts));
      });
    });
    var stepDays = Math.max(7, Math.ceil(span / 4 / 7) * 7);
    /* Clear of the date at the end, which is labelled on its own. */
    for (var t = first + DAY; t < end - Math.max(3, stepDays * 0.6) * DAY; t += stepDays * DAY) {
      root.appendChild(svg("text", { x: X(t), y: 134, "font-size": 10, "text-anchor": "middle", "class": "episodic-ov-track-tick", text: dayMonth(t) }));
    }
    host.appendChild(root);
  }

  /* ------------------------------------------------------------ *
   * Drawing everything after a pane arrives                       *
   * ------------------------------------------------------------ */

  function load() {
    var node = $(".episodic-ov-data");
    if (!node) { return false; }
    try { data = JSON.parse(node.textContent); } catch (e) { data = null; return false; }
    if (state.cluster !== data.id) {
      state.cluster = data.id;
      state.weeks = 8;
      state.colour = "none";
      tabs.outbreaks = "overview";
      var selected = $('[data-ov-seg="scope"] [aria-pressed="true"]');
      state.scope = selected ? selected.getAttribute("data-value") : "institution";
    }
    return true;
  }

  function syncControls() {
    $$('[data-ov-seg="scope"] button').forEach(function (b) { b.setAttribute("aria-pressed", b.getAttribute("data-value") === state.scope ? "true" : "false"); });
    $$('[data-ov-seg="colour"] button').forEach(function (b) { b.setAttribute("aria-pressed", b.getAttribute("data-value") === state.colour ? "true" : "false"); });
    $$("[data-ov-weeks-label]").forEach(function (s) { s.textContent = fmt(data.t["curve.weeks"], { n: state.weeks }); });
    syncTabs();
  }

  var tabs = { outbreaks: "overview", epidemics: "overview" };

  function localTabs() {
    var main = $(".episodic-ov-main");
    return ((main && main.getAttribute("data-ov-local")) || "overview context").split(" ");
  }

  function syncTabs() {
    var tab = tabs[view()];
    var local = localTabs();
    $$("[data-ov-tab]").forEach(function (b) { b.setAttribute("aria-selected", b.getAttribute("data-ov-tab") === tab ? "true" : "false"); });
    $$("[data-ov-panel]").forEach(function (p) {
      var id = p.getAttribute("data-ov-panel");
      p.hidden = !(id === tab || (id === "other" && local.indexOf(tab) < 0));
    });
  }

  var shownEpidemic = null;

  function drawAll() {
    if (view() === "epidemics") {
      var main = $(".episodic-ov-main");
      var id = main ? main.getAttribute("data-ov-cluster") : null;
      if (id !== shownEpidemic) { shownEpidemic = id; tabs.epidemics = "overview"; }
      syncTabs();
      if (window.episodicEpidemic) { window.episodicEpidemic.draw(); }
      return;
    }
    if (!load()) { return; }
    syncControls();
    drawCurve();
    drawLanes();
    drawHistory();
    drawTrack();
  }

  /* Drawn again at once, at the width the chart has now: asked for by
     episodic-share.js, as in episodic-charts.js. */
  document.addEventListener("episodic:redraw", function (ev) {
    var host = ev.target;
    var screen = host && host.closest && host.closest('.episodic-screen[data-screen="outbreaks"]');
    if (!screen || !host.matches("[data-ov-chart]")) { return; }
    var was = forced;
    forced = "outbreaks";
    try {
      if (!load()) { return; }
      var which = host.getAttribute("data-ov-chart");
      if (which === "curve") { drawCurve(); }
      if (which === "lanes") { drawLanes(); }
      if (which === "history") { drawHistory(); }
    } finally {
      forced = was;
    }
  });

  /* ------------------------------------------------------------ *
   * The rail                                                      *
   * ------------------------------------------------------------ */

  var rails = {
    outbreaks: { sort: "priority", filter: "all", find: "" },
    epidemics: { sort: "priority", filter: "all", find: "" }
  };
  function rs() { return rails[view()]; }

  function applyRail() {
    $$(".episodic-ov-row").forEach(function (row) {
      var ok = rs().filter === "all" || row.getAttribute("data-ov-" + rs().filter) === "1";
      if (ok && rs().find) { ok = row.getAttribute("data-ov-find").indexOf(rs().find) >= 0; }
      row.hidden = !ok;
    });
    $$(".episodic-ov-group").forEach(function (g) {
      g.hidden = $$(".episodic-ov-row", g).every(function (r) { return r.hidden; });
    });
    $$(".episodic-ov-rail-groups").forEach(function (list) {
      var groups = $$(".episodic-ov-group", list);
      groups.sort(function (a, b) {
        if (rs().sort === "az") { return a.getAttribute("data-ov-name").localeCompare(b.getAttribute("data-ov-name")); }
        return +b.getAttribute("data-ov-top") - +a.getAttribute("data-ov-top");
      });
      groups.forEach(function (g) { list.appendChild(g); });
    });
    $$('[data-ov-seg="rail-sort"] button').forEach(function (b) { b.setAttribute("aria-pressed", b.getAttribute("data-value") === rs().sort ? "true" : "false"); });
    $$("[data-ov-filter]").forEach(function (b) { b.setAttribute("aria-pressed", b.getAttribute("data-ov-filter") === rs().filter ? "true" : "false"); });
  }

  function visibleRows() {
    return $$(".episodic-ov-row").filter(function (r) { return !r.hidden && !r.closest("[hidden]"); });
  }

  function move(delta) {
    var rows = visibleRows();
    if (!rows.length) { return; }
    var assess = $(".episodic-ov-assess");
    var current = assess ? assess.getAttribute("data-ov-cluster") : String(state.cluster);
    var i = rows.findIndex(function (r) { return r.getAttribute("data-cluster-id") === current; });
    var next = rows[Math.min(rows.length - 1, Math.max(0, i + delta))];
    if (i < 0) { next = rows[0]; }
    if (next && next.getAttribute("data-cluster-id") !== current) {
      next.click();
      next.scrollIntoView({ block: "nearest" });
    }
  }

  /* ------------------------------------------------------------ *
   * Bulk assessment                                               *
   * ------------------------------------------------------------ */

  var bulkVerdict = "";

  /* The rail shows its checkboxes only while this is on. Kept here, since
     the server draws the rail again after every assessment. */
  var bulkMode = false;

  function syncBulkMode() {
    var b = $("[data-ov-bulk-switch]");
    if (!b) { bulkMode = false; }
    if (b) { b.setAttribute("aria-pressed", bulkMode ? "true" : "false"); }
    $$(".episodic-ov-rail-list").forEach(function (l) { l.classList.toggle("episodic-ov-bulk-on", bulkMode); });
    if (!bulkMode) { checked().forEach(function (x) { x.checked = false; }); }
    updateBulk();
  }

  function checked() { return $$(".episodic-ov-row .episodic-rail-select:checked"); }

  function updateBulk() {
    var bulk = $(".episodic-ov-bulk");
    var single = $(".episodic-ov-assess-single");
    if (!bulk) { return; }
    var boxes = checked();
    $$(".episodic-ov-group").forEach(function (g) {
      var all = $$(".episodic-rail-select", g);
      var box = $(".episodic-ov-group-select", g);
      if (box) {
        var n = all.filter(function (b) { return b.checked; }).length;
        box.checked = n > 0 && n === all.length;
        box.indeterminate = n > 0 && n < all.length;
      }
    });
    $$(".episodic-ov-row").forEach(function (r) {
      var b = $(".episodic-rail-select", r);
      r.classList.toggle("episodic-ov-row-picked", !!(b && b.checked));
    });
    bulk.hidden = boxes.length === 0;
    var said = function (what) {
      return fmt(bulk.getAttribute("data-ov-" + what + (boxes.length === 1 ? "-one" : "")), { n: boxes.length });
    };
    if (single) { single.hidden = boxes.length > 0; }
    if (!boxes.length) { return; }
    $(".episodic-ov-bulk-count", bulk).textContent = said("selected");
    var list = $(".episodic-ov-bulk-list", bulk);
    list.textContent = "";
    boxes.forEach(function (b) {
      var row = b.closest(".episodic-ov-row");
      list.appendChild(el("div", { "class": "episodic-ov-bulk-item" }, [
        bulkName(row),
        el("span", { "class": "episodic-ov-hint", text: row.getAttribute("data-ov-ref") }),
        el("span", { "class": "episodic-ov-bulk-place", text: row.getAttribute("data-ov-place") })
      ]));
    });
    $(".episodic-ov-bulk-close-label", bulk).textContent = said("close-all");
    var rec = $("[data-ov-bulk-record]", bulk);
    rec.textContent = said("record-for");
    rec.disabled = !bulkVerdict;
  }

  function chooseBulk(v) {
    bulkVerdict = v;
    var bulk = $(".episodic-ov-bulk");
    var hint = $(".episodic-ov-bulk-hint", bulk);
    $$("[data-ov-bulk-verdict]", bulk).forEach(function (b) {
      var on = b.getAttribute("data-ov-bulk-verdict") === v;
      b.setAttribute("aria-pressed", on ? "true" : "false");
      if (on) { hint.textContent = b.getAttribute("data-ov-hint"); }
    });
    var close = $(".episodic-ov-bulk-close", bulk);
    close.checked = closing().indexOf(v) >= 0;
    updateBulk();
  }

  function recordBulk() {
    var boxes = checked();
    if (!bulkVerdict || !boxes.length) { return; }
    send("bulk_assess_submit", {
      cluster_ids: boxes.map(function (b) { return parseInt(b.value, 10); }),
      verdict: bulkVerdict,
      rationale: $("#episodic-ov-bulk-rationale").value,
      close: $(".episodic-ov-bulk-close").checked
    });
    boxes.forEach(function (b) { b.checked = false; });
    bulkVerdict = "";
    updateBulk();
  }

  /* ------------------------------------------------------------ *
   * The single assessment                                         *
   * ------------------------------------------------------------ */

  var forms = {
    outbreaks: { verdict: "", snooze: "", declaration: "" },
    epidemics: { verdict: "", snooze: "", declaration: "" }
  };
  function fm() { return forms[view()]; }

  function footer() { return $(".episodic-ov-footer[data-ov-closing]"); }

  function closing() {
    var f = footer();
    return f ? f.getAttribute("data-ov-closing").split(" ") : ["artefact", "expected_variation"];
  }

  function choose(v) {
    fm().verdict = v;
    $$("[data-ov-verdict]").forEach(function (b) { b.setAttribute("aria-pressed", b.getAttribute("data-ov-verdict") === v ? "true" : "false"); });
    var box = $(".episodic-ov-close-box");
    var hint = $(".episodic-ov-close-hint");
    if (box) {
      box.checked = closing().indexOf(v) >= 0;
      if (hint) {
        if (!hint.hasAttribute("data-ov-auto")) { hint.setAttribute("data-ov-auto", hint.textContent); }
        hint.textContent = box.checked ? hint.getAttribute("data-ov-ticked") : hint.getAttribute("data-ov-auto");
      }
    }
    var rat = $("[data-ov-rationale]");
    if (rat) {
      rat.classList.add("episodic-ov-rationale-chosen");
      rat.placeholder = rat.getAttribute(MAC ? "data-ov-placeholder-chosen-mac" : "data-ov-placeholder-chosen");
      var sug = $(".episodic-ov-suggestions");
      if (sug) {
        sug.hidden = false;
        // A reason offered only for some verdicts shows for those alone.
        $$("[data-ov-suggest-for]").forEach(function (b) {
          b.hidden = b.getAttribute("data-ov-suggest-for").split(" ").indexOf(v) < 0;
        });
      }
      rat.focus();
    }
    summarise();
  }

  function summarise() {
    var f = footer();
    if (!f) { return; }
    var labels = JSON.parse(f.getAttribute("data-ov-verdict-labels"));
    var colours = JSON.parse(f.getAttribute("data-ov-verdict-colours"));
    var what = $(".episodic-ov-summary-what", f);
    var then = $(".episodic-ov-summary-then", f);
    if (!what.hasAttribute("data-ov-none")) {
      what.setAttribute("data-ov-none", what.textContent);
      then.setAttribute("data-ov-none", then.textContent);
    }
    var dot = $(".episodic-ov-summary-dot", f);
    var declared = fm().declaration;
    if (!fm().verdict && declared) {
      what.textContent = labels[declared];
      dot.style.background = colours[declared] || "";
      then.textContent = f.getAttribute("data-ov-declared-only") || "";
    } else if (!fm().verdict) {
      what.textContent = what.getAttribute("data-ov-none");
      then.textContent = then.getAttribute("data-ov-none");
      dot.style.background = "";
    } else {
      what.textContent = labels[fm().verdict];
      dot.style.background = colours[fm().verdict];
      var close = $(".episodic-ov-close-box");
      if (close && close.checked) {
        then.textContent = f.getAttribute("data-ov-then-close");
      } else if (fm().snooze) {
        then.textContent = fmt(f.getAttribute("data-ov-then-snooze"), { date: dayMonth(day(fm().snooze)) });
      } else {
        then.textContent = f.getAttribute("data-ov-then-open");
      }
      if (declared) {
        what.textContent = labels[fm().verdict] + " \u00b7 " + labels[declared];
        then.textContent = then.textContent + " " + (f.getAttribute("data-ov-declared-note") || "");
      }
    }
    $$("[data-ov-record]").forEach(function (b) { b.disabled = !(fm().verdict || fm().declaration); });
  }

  function declare(v) {
    fm().declaration = fm().declaration === v ? "" : v;
    var chosen = "";
    $$("[data-ov-declare]").forEach(function (b) {
      var on = b.getAttribute("data-ov-declare") === fm().declaration;
      b.setAttribute("aria-pressed", on ? "true" : "false");
      if (on) { chosen = b.getAttribute("data-ov-label"); }
    });
    var label = $(".episodic-ev-declare-chosen");
    if (label) { label.textContent = chosen ? fmt(label.getAttribute("data-ov-template"), { label: chosen }) : ""; }
    var box = $(".episodic-ov-close-box");
    if (box && !fm().verdict) { box.checked = fm().declaration === "season_ended"; }
    summarise();
  }

  function record(next) {
    var assess = $(".episodic-ov-assess");
    var f = footer();
    if (!(fm().verdict || fm().declaration) || !assess || !f) { return; }
    var id = parseInt(assess.getAttribute("data-ov-cluster"), 10);
    var close = $(".episodic-ov-close-box");
    send(f.getAttribute("data-ov-input") || "assess_submit", {
      cluster_id: id,
      verdict: fm().verdict,
      declaration: fm().declaration,
      rationale: ($("[data-ov-rationale]") || {}).value || "",
      snooze: fm().snooze,
      close: !!(close && close.checked)
    });
    if (next) {
      var rows = visibleRows();
      var i = rows.findIndex(function (r) { return r.getAttribute("data-cluster-id") === String(id); });
      var target = rows[i + 1] || rows[i - 1];
      if (target) { target.click(); }
    }
  }

  function resetForm() {
    forms[view()] = { verdict: "", snooze: "", declaration: "" };
    bulkVerdict = "";
  }

  /* ------------------------------------------------------------ *
   * One click handler                                             *
   * ------------------------------------------------------------ */

  document.addEventListener("click", function (ev) {
    var t = ev.target;
    if (!t || !t.closest) { return; }
    var b;
    if ((b = t.closest("[data-ov-seg] button"))) {
      var seg = b.parentNode.getAttribute("data-ov-seg");
      var v = b.getAttribute("data-value");
      if (seg === "rail-sort") { rs().sort = v; applyRail(); return; }
      if (!data || view() !== "outbreaks") { return; }
      if (seg === "scope") { state.scope = v; }
      if (seg === "colour") { state.colour = v; }
      syncControls(); drawCurve(); drawLanes(); drawHistory();
      return;
    }
    if ((b = t.closest("[data-ov-weeks]"))) {
      if (!data) { return; }
      state.weeks = Math.min(26, Math.max(0, state.weeks + parseInt(b.getAttribute("data-ov-weeks"), 10)));
      syncControls(); drawCurve(); drawLanes(); drawHistory();
      return;
    }
    if ((b = t.closest("[data-ov-tab], [data-ov-tab-open]"))) {
      ev.preventDefault();
      var tab = b.getAttribute("data-ov-tab") || b.getAttribute("data-ov-tab-open");
      tabs[view()] = tab;
      syncTabs();
      var main = $(".episodic-ov-main");
      if (main && localTabs().indexOf(tab) < 0) {
        send(main.getAttribute("data-ov-tab-input") || "ov_tab", { tab: tab, cluster: parseInt(main.getAttribute("data-ov-cluster"), 10) });
      } else if (view() === "epidemics" && window.episodicEpidemic) {
        window.episodicEpidemic.draw();
      }
      var tabBar = $(".episodic-ov-tabs");
      if (tabBar && b.hasAttribute("data-ov-tab-open")) { tabBar.scrollIntoView({ block: "start", behavior: "smooth" }); }
      return;
    }
    if ((b = t.closest("[data-ov-move]"))) { move(parseInt(b.getAttribute("data-ov-move"), 10)); return; }
    if ((b = t.closest("[data-ov-filter]"))) { rs().filter = b.getAttribute("data-ov-filter"); applyRail(); return; }
    if ((b = t.closest("[data-ov-verdict]"))) { choose(b.getAttribute("data-ov-verdict")); return; }
    if ((b = t.closest("[data-ov-declare]"))) { declare(b.getAttribute("data-ov-declare")); return; }
    if ((b = t.closest("[data-ov-suggest]"))) {
      var rat = $("[data-ov-rationale]");
      var add = b.getAttribute("data-ov-suggest");
      rat.value = rat.value ? rat.value.replace(/\s*$/, "") + "; " + add : add.charAt(0).toUpperCase() + add.slice(1);
      rat.focus();
      return;
    }
    if ((b = t.closest("[data-ov-snooze]"))) {
      var value = b.getAttribute("data-ov-snooze");
      fm().snooze = fm().snooze === value ? "" : value;
      $$("[data-ov-snooze]").forEach(function (s) { s.setAttribute("aria-pressed", s.getAttribute("data-ov-snooze") === fm().snooze ? "true" : "false"); });
      var input = $(".episodic-ov-snooze-input");
      if (input) { input.value = ""; }
      summarise();
      return;
    }
    if ((b = t.closest("[data-ov-record]"))) { record(b.getAttribute("data-ov-record") === "next"); return; }
    if ((b = t.closest("[data-ov-bulk-verdict]"))) { chooseBulk(b.getAttribute("data-ov-bulk-verdict")); return; }
    if ((b = t.closest("[data-ov-bulk-record]"))) { recordBulk(); return; }
    if ((b = t.closest("[data-ov-bulk-switch]"))) { bulkMode = !bulkMode; syncBulkMode(); return; }
    if ((b = t.closest("[data-ov-bulk-clear]"))) {
      checked().forEach(function (x) { x.checked = false; });
      updateBulk();
      return;
    }
    if ((b = t.closest("[data-ov-note-open]"))) {
      var f = $(".episodic-ov-note-form");
      f.hidden = false; b.hidden = true;
      $(".episodic-ov-note-text", f).focus();
      return;
    }
    if ((b = t.closest("[data-ov-note-cancel]"))) {
      $(".episodic-ov-note-form").hidden = true;
      $("[data-ov-note-open]").hidden = false;
      return;
    }
    if ((b = t.closest("[data-ov-note-save]"))) {
      send("note_save_submit", { cluster_id: parseInt(b.getAttribute("data-ov-note-save"), 10), note_text: $(".episodic-ov-note-text").value });
      return;
    }
    if ((b = t.closest("[data-ov-mute]"))) {
      var form2 = b.closest(".episodic-ov-mute-form");
      send("assess_mute_submit", {
        stream_id: parseInt(b.getAttribute("data-ov-mute"), 10),
        reason: $(".episodic-ov-mute-reason", form2).value,
        muted_from: $(".episodic-ov-mute-from", form2).value,
        muted_until: $(".episodic-ov-mute-until", form2).value
      });
      return;
    }
    if ((b = t.closest(".episodic-ov-assess .episodic-plugin-button"))) {
      send("plugin_button", { plugin: b.getAttribute("data-plugin"), cluster: Number(b.getAttribute("data-cluster")), nonce: Math.random() });
      return;
    }
  });

  document.addEventListener("change", function (ev) {
    var t = ev.target;
    if (!t || !t.classList) { return; }
    if (t.classList.contains("episodic-ov-group-select")) {
      $$(".episodic-rail-select", t.closest(".episodic-ov-group")).forEach(function (b) { b.checked = t.checked; });
      updateBulk();
    } else if (t.classList.contains("episodic-rail-select") && t.closest(".episodic-ov-row")) {
      updateBulk();
    } else if (t.classList.contains("episodic-ov-close-box")) {
      var hint = $(".episodic-ov-close-hint");
      if (hint && hint.hasAttribute("data-ov-auto") && !t.checked) { hint.textContent = hint.getAttribute("data-ov-auto"); }
      summarise();
    } else if (t.classList.contains("episodic-ov-snooze-input")) {
      fm().snooze = t.value;
      $$("[data-ov-snooze]").forEach(function (s) { s.setAttribute("aria-pressed", "false"); });
      summarise();
    } else if (t.closest && t.closest(".episodic-ov-mute-form")) {
      var f = t.closest(".episodic-ov-mute-form");
      $("[data-ov-mute]", f).disabled = !($(".episodic-ov-mute-reason", f).value && $(".episodic-ov-mute-from", f).value && $(".episodic-ov-mute-until", f).value);
    }
  });

  /* Enter in the find box opens the one outbreak left, or, when none
     is left and a number was typed, asks the server for that outbreak:
     a closed one is not in the rail but may still be opened. */
  document.addEventListener("keydown", function (ev) {
    if (ev.key !== "Enter" || !ev.target || ev.target.id !== "episodic-ov-find") { return; }
    ev.preventDefault();
    var rows = visibleRows();
    if (rows.length >= 1 && rs().find) { rows[0].click(); return; }
    var digits = ev.target.value.replace(/[^0-9]/g, "");
    if (digits) { send("rail_open_cluster", parseInt(digits, 10)); }
  });

  document.addEventListener("input", function (ev) {
    if (ev.target && ev.target.id === "episodic-ov-find") {
      rs().find = ev.target.value.trim().toLowerCase();
      applyRail();
    }
  });

  /* Keys 1 to 5 classify, J and K move through the rail, and Ctrl or
     Cmd with Enter records and opens the next outbreak. Enter on its
     own is a new line in the rationale, never a submission. */
  document.addEventListener("keydown", function (ev) {
    var shell = document.querySelector(".episodic-shell");
    if (!shell || ["outbreaks", "epidemics"].indexOf(shell.getAttribute("data-view")) < 0) { return; }
    if (ev.key === "Enter" && (ev.ctrlKey || ev.metaKey)) {
      if (!$(".episodic-ov-bulk") || $(".episodic-ov-bulk").hidden) { record(true); } else { recordBulk(); }
      ev.preventDefault();
      return;
    }
    if (typing(ev.target) || ev.ctrlKey || ev.metaKey || ev.altKey) { return; }
    var bulkOn = $(".episodic-ov-bulk") && !$(".episodic-ov-bulk").hidden;
    if (/^[1-5]$/.test(ev.key)) {
      var target = bulkOn ? $$("[data-ov-bulk-verdict]")[+ev.key - 1] : $('[data-ov-key="' + ev.key + '"]');
      if (target) {
        ev.preventDefault();
        if (bulkOn) { chooseBulk(target.getAttribute("data-ov-bulk-verdict")); } else { choose(target.getAttribute("data-ov-verdict")); }
      }
    } else if (ev.key === "j" || ev.key === "J") {
      ev.preventDefault(); move(1);
    } else if (ev.key === "k" || ev.key === "K") {
      ev.preventDefault(); move(-1);
    }
  });

  window.episodicOutbreak = { draw: drawAll, state: state, data: function () { return data; } };

  /* Each pane arrives on its own; whichever arrives last draws what it
     needs from the main pane's values. Shiny raises its events through
     jQuery, which a plain addEventListener() never hears. */
  var PANES = {
    rail_pane: "outbreaks", dossier_pane: "outbreaks", assessment_pane: "outbreaks",
    epidemic_rail_pane: "epidemics", epidemic_dossier_pane: "epidemics", epidemic_assessment_pane: "epidemics"
  };
  function onValue(ev) {
    var name = ev.name || (ev.target && ev.target.id);
    var screen = PANES[name];
    if (!screen) { return; }
    var pane = name.replace(/^epidemic_/, "");
    setTimeout(function () {
      forced = screen;
      try {
        if (pane === "rail_pane") { applyRail(); syncBulkMode(); return; }
        if (pane === "assessment_pane") { macKeys(); resetForm(); updateBulk(); }
        drawAll();
      } finally {
        forced = null;
      }
    }, 0);
  }
  if (window.jQuery) {
    window.jQuery(document).on("shiny:value", onValue);
  }
})();
