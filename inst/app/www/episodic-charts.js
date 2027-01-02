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

/* The panel charts every screen shares: Rt, tests and positivity, and the
   multi-year trend; and the tooltip every chart on every screen shows. Each `[data-episodic-chart]` element carries its own
   values, axes and texts, formatted in R (R/app_browser_charts.R); it is
   drawn when it arrives and again whenever its width changes, which also
   covers a chart that arrives in a tab still hidden. */
(function () {
  "use strict";

  var SVGNS = "http://www.w3.org/2000/svg";

  function svg(tag, attrs, text) {
    var node = document.createElementNS(SVGNS, tag);
    Object.keys(attrs || {}).forEach(function (k) { node.setAttribute(k, attrs[k]); });
    if (text !== undefined) { node.textContent = text; }
    return node;
  }

  function has(v) { return v !== null && v !== undefined; }

  /* A line through the values, interrupted where one is missing. */
  function line(points, key, x, y) {
    var d = "";
    var pen = false;
    points.forEach(function (p) {
      if (!has(p[key])) { pen = false; return; }
      d += (pen ? "L" : "M") + x(p.x).toFixed(1) + "," + y(p[key]).toFixed(1);
      pen = true;
    });
    return d;
  }

  /* The area between two values, one shape per uninterrupted stretch. */
  function area(points, low, high, x, y) {
    var d = "";
    var run = [];
    function close() {
      if (run.length) {
        d += "M" + run.map(function (p) { return x(p.x).toFixed(1) + "," + y(high(p)).toFixed(1); }).join("L") +
          "L" + run.slice().reverse().map(function (p) { return x(p.x).toFixed(1) + "," + y(low(p)).toFixed(1); }).join("L") + "Z";
      }
      run = [];
    }
    points.forEach(function (p) {
      if (has(low(p)) && has(high(p))) { run.push(p); } else { close(); }
    });
    close();
    return d;
  }

  var MARKS = {
    rt: function (s, data, x, y) {
      s.appendChild(svg("path", { d: area(data.points, function (p) { return p.low; }, function (p) { return p.high; }, x, y), "class": "episodic-chart-band" }));
      s.appendChild(svg("path", { d: line(data.points, "mid", x, y), "class": "episodic-chart-line" }));
    },
    tests: function (s, data, x, y, right, step) {
      var w = Math.max(1, step * 0.7);
      data.points.forEach(function (p) {
        if (has(p.bar)) { s.appendChild(svg("rect", { x: x(p.x) - w / 2, y: y(p.bar), width: w, height: Math.max(0, y(0) - y(p.bar)), "class": "episodic-chart-bar" })); }
      });
      if (!right) { return; }
      s.appendChild(svg("path", { d: line(data.points, "line", x, right), "class": "episodic-chart-positivity" }));
      data.points.forEach(function (p) {
        if (has(p.line)) { s.appendChild(svg("circle", { cx: x(p.x), cy: right(p.line), r: Math.min(2.6, Math.max(1, step / 3)), "class": "episodic-chart-point" })); }
      });
    },
    trend: function (s, data, x, y) {
      s.appendChild(svg("path", { d: area(data.points, function () { return 0; }, function (p) { return p.upper; }, x, y), "class": "episodic-chart-band" }));
      s.appendChild(svg("path", { d: line(data.points, "expected", x, y), "class": "episodic-chart-dash" }));
      s.appendChild(svg("path", { d: line(data.points, "n", x, y), "class": "episodic-chart-line" }));
    }
  };

  function draw(host) {
    var W = host.clientWidth;
    var type = host.getAttribute("data-episodic-chart");
    if (!W || !MARKS[type]) { return; }
    if (!host.episodicData) {
      var node = host.querySelector("script");
      try { host.episodicData = JSON.parse(node.textContent); } catch (e) { return; }
    }
    var data = host.episodicData;
    var points = data.points;
    if (!points.length) { return; }
    var old = host.querySelector("svg");
    if (old) { host.removeChild(old); }

    var H = +host.getAttribute("data-height");
    var L = 34, R = data.right ? 34 : 12, T = 12, B = 40;
    var pw = W - L - R, ph = H - T - B;
    var last = points[points.length - 1].x;
    var gap = last;
    for (var i = 1; i < points.length; i += 1) { gap = Math.min(gap, points[i].x - points[i - 1].x || gap); }
    var span = last + (gap || 1);
    var step = pw * (gap || 1) / span;
    var x = function (v) { return L + step / 2 + v / span * pw; };
    function scale(axis) {
      var lo = axis.at[0], hi = axis.at[axis.at.length - 1];
      return function (v) { return T + ph - (Math.min(Math.max(v, lo), hi) - lo) / (hi - lo) * ph; };
    }
    var y = scale(data.y);
    var right = data.right ? scale(data.right) : null;

    var s = svg("svg", { width: W, height: H, viewBox: "0 0 " + W + " " + H, role: "img", "aria-label": host.getAttribute("data-label"), "class": "episodic-ev-svg" });
    s.appendChild(svg("rect", { x: L, y: T, width: pw, height: ph, "class": "episodic-chart-ground" }));
    function yLabels(axis, at, px, anchor, cls) {
      var prev = Infinity;
      axis.at.forEach(function (v, i) {
        if (prev - at(v) < 13) { return; }
        prev = at(v);
        s.appendChild(svg("text", { x: px, y: at(v) + 4, "text-anchor": anchor, "class": cls }, axis.label[i]));
      });
    }
    yLabels(data.y, y, L - 6, "end", "episodic-ev-axis");
    if (right) { yLabels(data.right, right, L + pw + 6, "start", "episodic-ev-axis episodic-chart-axis-positivity"); }

    /* As many dates as fit; two lines where the label has two. */
    var edge = -Infinity;
    data.ticks.forEach(function (t) {
      var parts = String(t.label).split("\n");
      var half = Math.max.apply(null, parts.map(function (p) { return p.length; })) * 3.1;
      var cx = Math.min(x(t.x), W - half);
      if (cx - half < edge + 6) { return; }
      edge = cx + half;
      parts.forEach(function (p, k) {
        s.appendChild(svg("text", { x: cx, y: T + ph + 16 + 14 * k, "text-anchor": "middle", "class": "episodic-ev-axis" + (k ? " episodic-ev-axis-sub" : "") }, p));
      });
    });

    MARKS[type](s, data, x, y, right, step);
    /* Rt = 1 divides growth from decline; the others stand on zero. */
    s.appendChild(svg("line", { x1: L, x2: L + pw, y1: y(0), y2: y(0), "class": type === "rt" ? "episodic-chart-one" : "episodic-chart-zero" }));
    points.forEach(function (p) {
      s.appendChild(svg("rect", { x: x(p.x) - step / 2, y: T, width: step, height: ph, "class": "episodic-chart-hit", "data-episodic-tip": p.tip }));
    });
    host.appendChild(s);
  }

  /* ------------------------------------------------------------ *
   * The tooltip of every chart                                    *
   * ------------------------------------------------------------ */

  /* Anything that carries `data-episodic-tip`, on any screen, shows it
     beside the pointer the moment it is pointed at, and beside itself
     when it has the keyboard focus. The text is lines separated by a
     newline, the first its heading. Kept apart from the browser's own
     `title`, which waits a second before it shows, cannot be styled and
     shows a heading no differently from the lines under it. */
  var tip = null;
  var tipFor = null;

  function tipNode() {
    if (!tip) {
      tip = document.createElement("div");
      tip.className = "episodic-tip";
      tip.setAttribute("role", "tooltip");
      tip.hidden = true;
      document.body.appendChild(tip);
    }
    return tip;
  }

  function tipShow(target) {
    var node = tipNode();
    if (tipFor !== target) {
      tipFor = target;
      node.textContent = "";
      String(target.getAttribute("data-episodic-tip")).split("\n").forEach(function (text, i) {
        if (!text) { return; }
        var line = document.createElement("div");
        line.className = i === 0 ? "episodic-tip-head" : "episodic-tip-line";
        line.textContent = text;
        node.appendChild(line);
      });
    }
    node.hidden = false;
  }

  /* Below and after the pointer, turned to the other side where the
     window ends. */
  function tipPlace(x, y) {
    var node = tipNode();
    var w = node.offsetWidth, h = node.offsetHeight;
    var gap = 14;
    var vw = document.documentElement.clientWidth, vh = document.documentElement.clientHeight;
    var rtl = document.documentElement.dir === "rtl";
    var px = rtl ? x - gap - w : x + gap;
    if (px + w > vw - 4) { px = x - gap - w; }
    if (px < 4) { px = Math.min(x + gap, vw - w - 4); }
    var py = y + gap;
    if (py + h > vh - 4) { py = y - gap - h; }
    node.style.left = Math.max(4, px) + "px";
    node.style.top = Math.max(4, py) + "px";
  }

  function tipHide() {
    tipFor = null;
    if (tip) { tip.hidden = true; }
  }

  function tipTarget(node) {
    return node && node.closest ? node.closest("[data-episodic-tip]") : null;
  }

  function registerTips() {
    document.addEventListener("pointerover", function (ev) {
      var t = tipTarget(ev.target);
      if (!t) { tipHide(); return; }
      tipShow(t);
      tipPlace(ev.clientX, ev.clientY);
    });
    document.addEventListener("pointermove", function (ev) {
      if (tipFor && tipTarget(ev.target) === tipFor) { tipPlace(ev.clientX, ev.clientY); }
    });
    document.addEventListener("pointerout", function (ev) {
      if (tipFor && tipTarget(ev.relatedTarget) !== tipFor) { tipHide(); }
    });
    document.addEventListener("focusin", function (ev) {
      var t = tipTarget(ev.target);
      if (!t) { return; }
      tipShow(t);
      var r = t.getBoundingClientRect();
      tipPlace(r.left + r.width / 2, r.bottom);
    });
    document.addEventListener("focusout", tipHide);
    document.addEventListener("keydown", function (ev) { if (ev.key === "Escape") { tipHide(); } });
    /* A redrawn chart takes away the element pointed at. */
    window.addEventListener("scroll", tipHide, true);
    if (window.jQuery) {
      window.jQuery(document).on("shiny:value", function () { if (tipFor && !tipFor.isConnected) { tipHide(); } });
    }
  }

  var watch = window.ResizeObserver ? new ResizeObserver(function (entries) {
    entries.forEach(function (e) {
      var host = e.target;
      if (!host.isConnected) { watch.unobserve(host); return; }
      if (host.episodicWidth !== host.clientWidth) {
        host.episodicWidth = host.clientWidth;
        draw(host);
      }
    });
  }) : null;

  /* Drawn again at once, at the width the host has now: asked for by
     episodic-share.js, which draws a chart at a desktop's width for its
     picture and then back. */
  document.addEventListener("episodic:redraw", function (ev) {
    var host = ev.target;
    if (host && host.matches && host.matches("[data-episodic-chart]")) { draw(host); }
  });

  function scan() {
    Array.prototype.forEach.call(document.querySelectorAll("[data-episodic-chart]"), function (host) {
      if (host.episodicSeen) { return; }
      host.episodicSeen = true;
      if (watch) { watch.observe(host); } else { draw(host); }
    });
  }

  function register() {
    registerTips();
    scan();
    /* Through jQuery, as in episodic-nav.js: Shiny raises shiny:value with
       jQuery's trigger(). */
    if (window.jQuery) {
      window.jQuery(document).on("shiny:value", function () { setTimeout(scan, 0); });
    }
  }

  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", register);
  } else {
    register();
  }
})();
