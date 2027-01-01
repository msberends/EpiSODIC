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

/* The Epidemics screen's charts: confirmed cases per week against the
   MEM intensity bands, and this season against the earlier ones. Drawn
   from the values the main pane carries (`.episodic-ev-data`), at the
   width the pane has, whenever the pane arrives or a tab is shown. The
   rail, the tabs and the assessment are episodic-outbreak.js's, shared
   with the Outbreaks screen. */
(function () {
  "use strict";

  var SVGNS = "http://www.w3.org/2000/svg";

  /* One set of charts per screen: the Epidemics screen's, and the
     Pathogens screen's, which draws the same weekly cases against the
     same MEM bands. Each reads only the data and the controls inside its
     own screen. */
  function make(screen) {
  var data = null;
  var state = { scale: "linear", highlight: null, id: null };

  function root() { return document.querySelector('.episodic-screen[data-screen="' + screen + '"]') || document; }
  function inside(node) { var r = root(); return r !== document && r.contains(node); }
  function $(sel, r) { return (r || root()).querySelector(sel); }
  function $$(sel, r) { return Array.prototype.slice.call((r || root()).querySelectorAll(sel)); }

  function fmt(template, values) {
    return String(template || "").replace(/\{(\w+)\}/g, function (m, k) {
      return values[k] === undefined || values[k] === null ? m : values[k];
    });
  }

  function svg(tag, attrs, text) {
    var node = document.createElementNS(SVGNS, tag);
    Object.keys(attrs || {}).forEach(function (k) {
      if (attrs[k] !== null && attrs[k] !== undefined) { node.setAttribute(k, attrs[k]); }
    });
    if (text !== undefined) { node.textContent = text; }
    return node;
  }

  function cssVar(name) {
    return getComputedStyle(document.documentElement).getPropertyValue("--episodic-" + name).trim();
  }

  /* The y axis breaks, computed in R with the scales package; the top
     is the last. Without them (an older page), five even breaks. */
  function axisBreaks(which, max) {
    var b = data.axis && data.axis[which];
    if (b && b.length > 1) { return b; }
    var top = Math.max(4, Math.ceil(max * 1.12));
    return [0, 1, 2, 3, 4].map(function (k) { return Math.round(top * k / 4); });
  }

  function day(iso) {
    var p = String(iso).split("-");
    return new Date(Date.UTC(+p[0], +p[1] - 1, +p[2]));
  }

  function load() {
    var node = $(".episodic-ev-data");
    if (!node) { data = null; return false; }
    try { data = JSON.parse(node.textContent); } catch (e) { data = null; return false; }
    if (state.id !== data.id) { state.id = data.id; state.highlight = null; }
    return true;
  }

  /* The bands MEM's thresholds make, lowest first. */
  function bands(th) {
    /* A season can have its start and end thresholds without intensity. */
    if (!th || typeof th.medium !== "number") { return []; }
    return [
      { level: "low", from: th.pre, to: th.medium },
      { level: "medium", from: th.medium, to: th.high },
      { level: "high", from: th.high, to: th.very_high },
      { level: "very_high", from: th.very_high, to: Infinity }
    ].filter(function (b) { return b.to > b.from; });
  }

  /* A number to one decimal, with the language's decimal mark. */
  function decimal(x) {
    return String(Math.round(x * 10) / 10).replace(".", data.t.decimal || ".");
  }

  /* The counts a season starts above and has ended at, as MEM set them
     from the seasons before it, highest first. */
  function limits(th, top) {
    if (!th) { return []; }
    return [
      { v: th.pre, text: data.t.start_threshold, kind: "start" },
      { v: th.post, text: data.t.end_threshold, kind: "end" }
    ].filter(function (l) { return typeof l.v === "number" && l.v <= top; }).map(function (l) {
      l.text = fmt(l.text, { x: decimal(l.v) });
      return l;
    }).sort(function (a, b) { return b.v - a.v; });
  }

  /* Room on the right for the names of the bands and thresholds: the
     longest of those drawn under the axis's top, at the axis text's
     size, or the given minimum. */
  function bandRoom(th, min, top) {
    var names = bands(th).filter(function (b) { return b.from < top; }).map(function (b) {
      return b.level === "very_high" ? fmt(data.t.very_high_from, { x: decimal(b.from) }) : data.levels[b.level];
    }).concat(limits(th, top).map(function (l) { return l.text; }));
    if (!names.length) { return min; }
    var longest = Math.max.apply(null, names.map(function (n) { return String(n).length; }));
    return Math.max(min, Math.ceil(longest * 6.2) + 10);
  }

  function drawBands(th, g, y, x0, x1, top, label) {
    /* The start and end thresholds are always named, moved apart where
       they nearly coincide. A band's name moves within its own band to
       stay clear of the others, and is left out where it cannot. */
    var gap = 12;
    var placed = [];
    var labels = [];
    bands(th).forEach(function (b) {
      if (b.from >= top) { return; }
      var hi = Math.min(b.to, top);
      g.appendChild(svg("rect", {
        x: x0, y: y(hi), width: x1 - x0, height: Math.max(0, y(b.from) - y(hi)),
        fill: data.colours[b.level],
        /* So dark a red reads as grey at the other bands' opacity. */
        "fill-opacity": b.level === "very_high" ? 0.3 : 0.16
      }));
      if (label) {
        var text = b.level === "very_high" ? fmt(data.t.very_high_from, { x: decimal(b.from) }) : data.levels[b.level];
        var ty = b.level === "very_high" ? y(b.from) - 3 : (y(b.from) + y(hi)) / 2 + 3;
        labels.push({ y: ty, text: text, min: y(hi) + 6, max: b.level === "very_high" ? ty : y(b.from) });
      }
    });
    var lines = limits(th, top);
    lines.forEach(function (l) {
      var line = { x1: x0, x2: x1, y1: y(l.v), y2: y(l.v), "class": "episodic-ev-limit episodic-ev-limit-" + l.kind };
      g.appendChild(svg("line", line));
    });
    if (!label) { return; }
    var ys = lines.map(function (l) { return y(l.v) + 4; });
    if (ys.length === 2 && ys[1] - ys[0] < gap) {
      var mid = (ys[0] + ys[1]) / 2;
      ys = [mid - gap / 2, mid + gap / 2];
    }
    lines.forEach(function (l, i) {
      placed.push(ys[i]);
      g.appendChild(svg("text", { x: x1 + 4, y: ys[i], "class": "episodic-ev-band-label episodic-ev-limit-label" }, l.text));
    });
    labels.reverse().forEach(function (l) {
      var free = function (v) {
        return v >= l.min && v <= l.max && placed.every(function (p) { return Math.abs(p - v) >= gap; });
      };
      var spot = [l.y].concat(placed.map(function (p) { return p - gap; }), placed.map(function (p) { return p + gap; }))
        .filter(free).sort(function (a, b) { return Math.abs(a - l.y) - Math.abs(b - l.y); })[0];
      if (spot === undefined) { return; }
      g.appendChild(svg("text", { x: x1 + 4, y: spot, "class": "episodic-ev-band-label" }, l.text));
      placed.push(spot);
    });
  }

  /* ------------------------------------------------------------ *
   * Confirmed cases per week                                      *
   * ------------------------------------------------------------ */

  function drawWeekly() {
    var host = $('[data-ev-chart="weekly"]');
    if (!host || !host.clientWidth) { return; }
    host.textContent = "";
    var weeks = data.weeks || [];
    if (!weeks.length) { return; }
    var W = host.clientWidth, H = 250;
    var max = 0;
    weeks.forEach(function (w) { max = Math.max(max, w.n, w.e ? w.e.high : 0); });
    var th = data.thresholds;
    var breaks = axisBreaks("weekly", max);
    var top = breaks[breaks.length - 1];
    /* Over more than half a year, the ISO year goes under the week
       numbers: week 5 alone does not say which year it is. */
    var years = weeks.length > 26;
    var Hc = years ? H + 14 : H;
    var L = 30, R = bandRoom(th, W < 500 ? 40 : 78, top), T = 16, B = years ? 54 : 40;
    var pw = W - L - R, ph = Hc - T - B;
    var y = function (v) { return T + ph - Math.min(v, top) / top * ph; };
    var s = svg("svg", { width: W, height: Hc, viewBox: "0 0 " + W + " " + Hc, role: "img", "class": "episodic-ev-svg" });
    s.appendChild(svg("rect", { x: L, y: T, width: pw, height: ph, fill: cssVar("bg-subtle"), "fill-opacity": 0.55 }));
    drawBands(th, s, y, L, L + pw, top, true);
    breaks.forEach(function (v) {
      s.appendChild(svg("text", { x: L - 6, y: y(v) + 4, "text-anchor": "end", "class": "episodic-ev-axis" }, Math.round(v * 10) / 10));
    });
    var band = pw / weeks.length;
    var bw = Math.max(4, Math.min(44, band * 0.72));
    /* A week label is about 34 pixels wide; a value on each bar needs
       a bar wide enough to hold it. */
    var every = [1, 2, 4, 8, 13, 26, 52].filter(function (k) { return band * k >= 34; })[0] || 52;
    var values = band >= 16;
    var isoYear = function (w) { return new Date(day(w.d).getTime() + 3 * 864e5).getUTCFullYear(); };
    var counted = cssVar("primary");
    var other = cssVar("primary-soft");
    var otherLine = cssVar("primary-soft-line");
    weeks.forEach(function (w, i) {
      var cx = L + band * (i + 0.5);
      var g = svg("g", { "class": "episodic-ev-bar" + (w.inc ? " episodic-ev-bar-incomplete" : "") });
      var other_n = Math.max(0, w.n - w.c);
      if (w.c > 0) { g.appendChild(svg("rect", { x: cx - bw / 2, y: y(w.c), width: bw, height: y(0) - y(w.c), fill: counted })); }
      if (other_n > 0) { g.appendChild(svg("rect", { x: cx - bw / 2 + 0.5, y: y(w.n) + 0.5, width: bw - 1, height: Math.max(0, y(w.c) - y(w.n) - 1), fill: other, stroke: otherLine, "stroke-width": 1 })); }
      if (w.n === 0) { g.appendChild(svg("rect", { x: cx - bw / 2, y: y(0) - 1.5, width: bw, height: 1.5, fill: cssVar("faint") })); }
      var reported = null;
      if (w.e) {
        s.appendChild(svg("rect", { x: cx - bw / 2 + 0.5, y: y(w.e.mid), width: bw - 1, height: Math.max(0, y(w.n) - y(w.e.mid)), "class": "episodic-ev-expected" }));
        s.appendChild(svg("line", { x1: cx, x2: cx, y1: y(w.e.low), y2: y(w.e.high), "class": "episodic-ev-expected-line" }));
      }
      if (w.e) {
        /* Two numbers: the estimate above its interval, and what was
           reported inside the bar, or left to the hover where it is too
           short to hold it. */
        if (values) {
          s.appendChild(svg("text", { x: cx, y: y(w.e.high) - 4, "text-anchor": "middle", "class": "episodic-ev-value" }, "~" + Math.round(w.e.mid)));
        }
        if (values && y(0) - y(w.n) >= 18) {
          reported = svg("text", { x: cx, y: y(w.n) + 13, "text-anchor": "middle", "class": "episodic-ev-value" }, w.n);
        }
      } else if (values) {
        reported = svg("text", { x: cx, y: y(w.n) - 4, "text-anchor": "middle", "class": "episodic-ev-value episodic-ev-value-clear" }, w.n);
      }
      if (reported) { g.appendChild(reported); }
      if (w.l) {
        g.appendChild(svg("rect", {
          x: cx - bw / 2, y: T + ph + 6, width: bw, height: 6, rx: 1,
          fill: w.l === "baseline" ? cssVar("border") : data.colours[w.l]
        }));
      }
      var last = i === weeks.length - 1 && (i % every) * band >= 34;
      if (i % every === 0 || last) {
        g.appendChild(svg("text", { x: cx, y: T + ph + 28, "text-anchor": "middle", "class": "episodic-ev-axis" }, fmt(data.t.week, { week: w.w })));
      }
      if (years && (i === 0 ? weeks.filter(function (v) { return isoYear(v) === isoYear(w); }).length * band >= 40 : isoYear(w) !== isoYear(weeks[i - 1]))) {
        g.appendChild(svg("text", { x: L + band * i, y: T + ph + 44, "text-anchor": "start", "class": "episodic-ev-axis" }, isoYear(w)));
      }
      s.appendChild(g);
    });
    s.appendChild(svg("line", { x1: L, x2: L + pw, y1: y(0), y2: y(0), stroke: cssVar("muted"), "stroke-width": 1 }));
    /* The whole week answers the pointer, not only its bar: a week of
       two cases is a bar too short to find. */
    weeks.forEach(function (w, i) {
      s.appendChild(svg("rect", { x: L + band * i, y: T, width: band, height: ph, "class": "episodic-chart-hit", "data-episodic-tip": w.tip }));
    });
    host.appendChild(s);
  }

  /* ------------------------------------------------------------ *
   * This season against the earlier ones                          *
   * ------------------------------------------------------------ */

  function drawOverlay() {
    var host = $('[data-ev-chart="overlay"]');
    var ov = data.overlay;
    if (!host || !ov || !host.clientWidth) { return; }
    host.textContent = "";
    var W = host.clientWidth, H = 270;
    var n = ov.labels.length;
    var max = 0;
    ov.seasons.forEach(function (se) {
      if (!se.used && !se.current) { return; }
      se.n.forEach(function (v) { if (v !== null) { max = Math.max(max, v); } });
    });
    if (ov.typical) { ov.typical.upper.forEach(function (v) { if (v !== null) { max = Math.max(max, v); } }); }
    /* This season is drawn against its own thresholds, which are not
       those of an earlier period the weekly chart may show. */
    var th = ov.thresholds || data.thresholds;
    var breaks = axisBreaks("overlay", max);
    var top = breaks[breaks.length - 1];
    var L = 34, R = bandRoom(th, W < 500 ? 40 : 70, top), T = 22, B = 40;
    var pw = W - L - R, ph = H - T - B;
    var x = function (i) { return L + (i / Math.max(1, n - 1)) * pw; };
    var f = state.scale === "sqrt" ? Math.sqrt : function (v) { return v; };
    var y = function (v) { return T + ph - f(Math.min(Math.max(v, 0), top)) / f(top) * ph; };
    var s = svg("svg", { width: W, height: H, viewBox: "0 0 " + W + " " + H, role: "img", "class": "episodic-ev-svg" });
    s.appendChild(svg("rect", { x: L, y: T, width: pw, height: ph, fill: cssVar("bg-subtle"), "fill-opacity": 0.55 }));
    drawBands(th, s, y, L, L + pw, top, true);
    /* On the square-root scale the low breaks crowd together: every
       other one is labelled, the top always. */
    var ticks = state.scale === "sqrt" && breaks.length > 4 ?
      breaks.filter(function (v, i) { return i % 2 === 0 || i === breaks.length - 1; }) : breaks;
    ticks.forEach(function (v) {
      s.appendChild(svg("text", { x: L - 6, y: y(v) + 4, "text-anchor": "end", "class": "episodic-ev-axis" }, Math.round(v * 10) / 10));
    });
    for (var i = 0; i < n; i += 4) {
      s.appendChild(svg("text", { x: x(i), y: T + ph + 16, "text-anchor": "middle", "class": "episodic-ev-axis" }, fmt(data.t.week, { week: ov.labels[i] })));
      if (ov.start) {
        /* The month of the week's Thursday, as ISO weeks are counted:
           week 1 can begin on a Monday in December. */
        var d = new Date(day(ov.start).getTime() + (i * 7 + 3) * 86400000);
        s.appendChild(svg("text", { x: x(i), y: T + ph + 30, "text-anchor": "middle", "class": "episodic-ev-axis episodic-ev-axis-sub" }, data.months[d.getUTCMonth()].slice(0, 3)));
      }
    }
    function path(values) {
      var d = "";
      var pen = false;
      values.forEach(function (v, i) {
        if (v === null || v === undefined) { pen = false; return; }
        d += (pen ? "L" : "M") + x(i).toFixed(1) + "," + y(v).toFixed(1);
        pen = true;
      });
      return d;
    }
    var hl = state.highlight;
    var accent = cssVar("chart-this-lane");
    if (ov.typical) {
      var t = ov.typical;
      var area = "";
      var lowerPts = [];
      t.upper.forEach(function (v, i) {
        if (v === null || t.lower[i] === null) { return; }
        area += (area ? "L" : "M") + x(i).toFixed(1) + "," + y(v).toFixed(1);
        lowerPts.unshift(x(i).toFixed(1) + "," + y(t.lower[i]).toFixed(1));
      });
      if (area) {
        s.appendChild(svg("path", { d: area + "L" + lowerPts.join("L") + "Z", fill: cssVar("primary-bright"), "fill-opacity": hl === "typical" ? 0.25 : 0.14 }));
      }
      s.appendChild(svg("path", { d: path(t.middle), fill: "none", stroke: hl === "typical" ? accent : cssVar("primary-bright"), "stroke-width": hl === "typical" ? 2.4 : 1.6, "stroke-dasharray": "5 3" }));
    }
    ov.seasons.forEach(function (se) {
      var on = hl === se.season;
      /* A season MEM did not use is drawn only while its row is chosen, dashed. */
      if (se.current || (!se.used && !on)) { return; }
      var line = { d: path(se.n), fill: "none", stroke: on ? accent : cssVar("faint"), "stroke-width": on ? 2.6 : 1.3, "class": "episodic-ev-season-line" };
      if (!se.used) { line["stroke-dasharray"] = "6 4"; }
      s.appendChild(svg("path", line));
    });
    var cur = ov.seasons.filter(function (se) { return se.current; })[0];
    if (ov.typical && ov.typical.onset) {
      var ox = x(ov.typical.onset - 1);
      s.appendChild(svg("line", { x1: ox, x2: ox, y1: T, y2: T + ph, stroke: cssVar("muted"), "stroke-dasharray": "2 3", "stroke-width": 1 }));
      s.appendChild(svg("text", { x: ox, y: T - 6, "text-anchor": "middle", "class": "episodic-ev-axis" }, fmt(data.t.typical_onset, { week: ov.labels[ov.typical.onset - 1] })));
    }
    if (cur) {
      var strong = cssVar("primary-line");
      s.appendChild(svg("path", { d: path(cur.n), fill: "none", stroke: hl === cur.season ? accent : strong, "stroke-width": 2.8 }));
      var last = -1;
      cur.n.forEach(function (v, i) {
        if (v === null) { return; }
        last = i;
        s.appendChild(svg("circle", { cx: x(i), cy: y(v), r: 2.4, fill: strong }));
      });
      if (last >= 0) {
        s.appendChild(svg("circle", { cx: x(last), cy: y(cur.n[last]), r: 5, fill: cssVar("surface"), stroke: strong, "stroke-width": 2 }));
        s.appendChild(svg("text", { x: x(last) + 8, y: y(cur.n[last]) + 4, "class": "episodic-ev-now" },
          fmt(data.t.now, { n: cur.n[last], week: ov.labels[last] })));
      }
    }
    s.appendChild(svg("line", { x1: L, x2: L + pw, y1: y(0), y2: y(0), stroke: cssVar("muted"), "stroke-width": 1 }));
    /* One column per week, centred on it: every season at that week. */
    var col = pw / Math.max(1, n - 1);
    (ov.tips || []).forEach(function (text, i) {
      var x0 = Math.max(L, x(i) - col / 2);
      var x1 = Math.min(L + pw, x(i) + col / 2);
      s.appendChild(svg("rect", { x: x0, y: T, width: Math.max(0, x1 - x0), height: ph, "class": "episodic-chart-hit", "data-episodic-tip": text }));
    });
    host.appendChild(s);
  }

  function syncSeasonControls() {
    $$('[data-ov-seg="ev-scale"] button').forEach(function (b) {
      b.setAttribute("aria-pressed", b.getAttribute("data-value") === state.scale ? "true" : "false");
    });
    $$("tr[data-ev-season]").forEach(function (tr) {
      tr.classList.toggle("episodic-ev-row-on", tr.getAttribute("data-ev-season") === state.highlight);
    });
  }

  function draw() {
    if (!load()) { return; }
    syncSeasonControls();
    drawWeekly();
    drawOverlay();
  }

  document.addEventListener("click", function (ev) {
    var t = ev.target;
    if (!t || !t.closest || !inside(t)) { return; }
    var b = t.closest('[data-ov-seg="ev-scale"] button');
    if (b) {
      state.scale = b.getAttribute("data-value");
      syncSeasonControls();
      drawOverlay();
      return;
    }
    var tr = t.closest("tr[data-ev-season]");
    if (tr && data) {
      var id = tr.getAttribute("data-ev-season");
      state.highlight = state.highlight === id ? null : id;
      syncSeasonControls();
      drawOverlay();
    }
  });

  document.addEventListener("keydown", function (ev) {
    if ((ev.key === "Enter" || ev.key === " ") && ev.target && ev.target.matches && ev.target.matches("tr[data-ev-season]") && inside(ev.target)) {
      ev.preventDefault();
      ev.target.click();
    }
  });

  var pending = null;
  window.addEventListener("resize", function () {
    clearTimeout(pending);
    pending = setTimeout(function () { if (data) { drawWeekly(); drawOverlay(); } }, 150);
  });

  return { draw: draw, state: state, data: function () { return data; } };
  }

  window.episodicEpidemic = make("epidemics");
  window.episodicPathogenCharts = make("pathogens");
})();
