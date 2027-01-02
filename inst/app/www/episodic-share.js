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

/* Sharing a chart as a picture. While the pointer is over a chart the
   browser draws (or a finger has touched it), a button shows in its top
   corner; pressed, it makes a PNG of the chart alone, as the reader sees
   it, and hands it to the device's own share sheet. Where the browser
   has no share sheet for files (most desktop browsers other than Safari
   and Chrome on Windows and macOS), the PNG is downloaded instead.

   The button is not put inside the chart, which is redrawn by emptying
   it, and may be an <svg>: it sits in the card around the chart and is
   placed over the chart's corner.

   The picture is the chart's own DOM, copied with every computed style
   written onto the copy, placed in an SVG <foreignObject> and drawn onto
   a canvas. The fonts the chart uses are embedded in it, because an SVG
   drawn as an image cannot reach the page's fonts. The button itself,
   its text and its failure text come from the page's
   `#episodic-share-template` (R/app_ui.R), in the session language.

   A share sheet may only be opened shortly after the press (the
   browser's user activation). The picture is therefore started on
   pointerdown, so it is mostly ready by the click; should the browser
   still refuse, the finished picture is kept and the next press shares
   it at once. */
(function () {
  "use strict";

  var CHARTS = [
    '[data-ov-chart="curve"]',
    '[data-ov-chart="history"]',
    '[data-ov-chart="lanes"]',
    "[data-ev-chart]",
    "[data-episodic-chart]",
    "svg.episodic-in-timeline",
    "svg.episodic-in-peers"
  ].join(",");
  var CARD = ".episodic-ov-card, .episodic-panel";
  /* What a reader works with rather than reads: not in the picture. */
  var LEFT_OUT = ".episodic-share, .episodic-ov-seg, .episodic-ov-controls, .episodic-ov-stepper, input, select, textarea, script, template, noscript";
  var XHTML = "http://www.w3.org/1999/xhtml";
  var SVGNS = "http://www.w3.org/2000/svg";
  /* Around the chart, in the card's background. */
  var MARGIN = 12;
  /* iOS refuses a canvas above about 16.7 million pixels. */
  var MAX_PIXELS = 16000000;

  // -- The button -------------------------------------------------------------

  function template() {
    var t = document.getElementById("episodic-share-template");
    return t && t.content ? t.content.querySelector(".episodic-share") : null;
  }

  /* The chart a button belongs to, and the other way round. */
  function place(button) {
    var chart = button.episodicChart;
    var card = button.parentNode;
    if (!chart || !card) { return; }
    var c = card.getBoundingClientRect();
    var r = chart.getBoundingClientRect();
    var rtl = window.getComputedStyle(card).direction === "rtl";
    button.style.insetBlockStart = (r.top - c.top) + "px";
    button.style.insetInlineEnd = (rtl ? r.left - c.left : c.right - r.right) + "px";
  }

  var resized = window.ResizeObserver ? new ResizeObserver(function (entries) {
    entries.forEach(function (e) {
      var b = e.target.episodicShareButton;
      if (b) { place(b); }
    });
  }) : null;

  function scan() {
    var button = template();
    if (!button) { return; }
    Array.prototype.forEach.call(document.querySelectorAll(".episodic-share-host > .episodic-share"), function (b) {
      if (!b.episodicChart || !b.episodicChart.isConnected || b.episodicChart.closest(CARD) !== b.parentNode) {
        b.parentNode.removeChild(b);
      }
    });
    Array.prototype.forEach.call(document.querySelectorAll(CHARTS), function (chart) {
      var card = chart.closest(CARD);
      if (!card) { return; }
      var b = chart.episodicShareButton;
      if (!b || b.parentNode !== card) {
        b = button.cloneNode(true);
        b.episodicChart = chart;
        chart.episodicShareButton = b;
        card.classList.add("episodic-share-host");
        card.appendChild(b);
        if (resized) { resized.observe(chart); }
      }
      place(b);
    });
  }

  var queued = false;
  function queueScan() {
    if (queued) { return; }
    queued = true;
    window.requestAnimationFrame(function () { queued = false; scan(); });
  }

  /* Shown while the pointer is over its chart or over the button itself;
     a touch counts as the pointer arriving, and stays until the next
     touch elsewhere. */
  var shown = null;
  function show(button) {
    if (shown === button) { return; }
    if (shown) { shown.classList.remove("episodic-share-shown"); }
    shown = button;
    if (button) { place(button); button.classList.add("episodic-share-shown"); }
  }

  function buttonFor(target) {
    if (!target || !target.closest) { return null; }
    var b = target.closest(".episodic-share");
    if (b) { return b; }
    var chart = target.closest(CHARTS);
    return chart && chart.episodicShareButton ? chart.episodicShareButton : null;
  }

  document.addEventListener("pointerover", function (ev) { show(buttonFor(ev.target)); }, true);
  /* A touch does not always bring a pointerover with it. */
  document.addEventListener("pointerdown", function (ev) { show(buttonFor(ev.target)); }, true);
  document.addEventListener("pointerout", function (ev) {
    if (ev.pointerType !== "touch" && !buttonFor(ev.relatedTarget)) { show(null); }
  }, true);

  // -- Copying the chart with its styles --------------------------------------

  /* The computed style an element of this kind has with nothing applied,
     from an empty document: only what differs from it is written onto
     the copy, which keeps the picture small. */
  var sandbox = null;
  var defaults = {};
  function defaultStyle(node, pseudo) {
    var key = node.namespaceURI + " " + node.localName + (pseudo || "");
    if (defaults[key]) { return defaults[key]; }
    if (!sandbox) {
      sandbox = document.createElement("iframe");
      sandbox.setAttribute("aria-hidden", "true");
      sandbox.tabIndex = -1;
      sandbox.style.cssText = "position:fixed;inset-inline-start:-10000px;inset-block-start:0;inline-size:100px;block-size:100px;visibility:hidden;border:0;";
      document.body.appendChild(sandbox);
      sandbox.contentDocument.open();
      sandbox.contentDocument.write("<!DOCTYPE html><html><head></head><body></body></html>");
      sandbox.contentDocument.close();
    }
    var doc = sandbox.contentDocument;
    var probe;
    if (node.namespaceURI === SVGNS) {
      var root = doc.createElementNS(SVGNS, "svg");
      probe = node.localName === "svg" ? root : root.appendChild(doc.createElementNS(SVGNS, node.localName));
      doc.body.appendChild(root);
      probe = { el: probe, remove: root };
    } else {
      var el = doc.createElement(pseudo ? "span" : node.localName);
      doc.body.appendChild(el);
      probe = { el: el, remove: el };
    }
    var cs = sandbox.contentWindow.getComputedStyle(probe.el);
    var values = {};
    for (var i = 0; i < cs.length; i++) { values[cs[i]] = cs.getPropertyValue(cs[i]); }
    probe.remove.parentNode.removeChild(probe.remove);
    defaults[key] = values;
    return values;
  }

  function declarations(cs, base) {
    var out = [];
    for (var i = 0; i < cs.length; i++) {
      var name = cs[i];
      if (name.indexOf("--") === 0) { continue; }
      var value = cs.getPropertyValue(name);
      if (value !== base[name]) { out.push(name + ":" + value); }
    }
    return out;
  }

  function Copy() {
    this.rules = [];
    this.text = "";
    this.faces = {};
    this.images = [];
    this.n = 0;
  }

  /* A computed size is read rounded, so a row of items that just fits,
     or a text that just fits its box, would break onto a second line in
     the copy. The size the layout actually has is exact, and is written
     instead. A box that loses controls, or holds one that did, loses
     its fixed height with them. */
  function exactSize(node, cs) {
    if (/^(inline|contents)$/.test(cs.display) || cs.transform !== "none") { return null; }
    var r = node.getBoundingClientRect();
    var w = r.width;
    var h = r.height;
    if (cs.boxSizing !== "border-box") {
      var px = function (name) { return parseFloat(cs.getPropertyValue(name)) || 0; };
      w -= px("padding-left") + px("padding-right") + px("border-left-width") + px("border-right-width");
      h -= px("padding-top") + px("padding-bottom") + px("border-top-width") + px("border-bottom-width");
    }
    return { width: w, "inline-size": w, height: h, "block-size": h };
  }

  Copy.prototype.node = function (node, isRoot) {
    if (node.nodeType === 3) {
      this.text += node.nodeValue;
      return document.createTextNode(node.nodeValue);
    }
    if (node.nodeType !== 1) { return null; }
    if (!isRoot && node.matches(LEFT_OUT)) { return null; }
    var cs = window.getComputedStyle(node);
    if (cs.display === "none") { return null; }

    var svg = node.namespaceURI === SVGNS;
    var copy = svg ?
      document.createElementNS(SVGNS, node.localName) :
      document.createElementNS(XHTML, node.localName);
    Array.prototype.forEach.call(node.attributes, function (a) {
      if (a.name === "style" || a.name === "id" || a.name.indexOf("on") === 0) { return; }
      try { copy.setAttribute(a.name, a.value); } catch (e) { /* a name XML does not allow */ }
    });

    var self = this;
    var leftOut = false;
    Array.prototype.forEach.call(node.childNodes, function (child) {
      var c = self.node(child, false);
      if (c) {
        copy.appendChild(c);
        if (c.episodicLeftOut) { leftOut = true; }
      } else if (child.nodeType === 1 && child.matches(LEFT_OUT)) {
        leftOut = true;
      }
    });
    copy.episodicLeftOut = leftOut;

    var style = declarations(cs, defaultStyle(node));
    if (!svg) {
      var exact = exactSize(node, cs);
      style = style.filter(function (d) {
        var name = d.slice(0, d.indexOf(":"));
        return !(leftOut && (name === "height" || name === "block-size"));
      }).map(function (d) {
        var name = d.slice(0, d.indexOf(":"));
        return exact && exact[name] !== undefined && /px$/.test(d) ? name + ":" + exact[name] + "px" : d;
      });
    }
    copy.setAttribute("style", style.join(";"));
    this.font(cs);

    ["::before", "::after"].forEach(function (pseudo) {
      var ps = window.getComputedStyle(node, pseudo);
      var content = ps.getPropertyValue("content");
      if (!content || content === "none" || content === "normal") { return; }
      var cls = "episodic-share-p" + (self.n++);
      copy.setAttribute("class", ((copy.getAttribute("class") || "") + " " + cls).trim());
      self.rules.push("." + cls + pseudo + "{" + declarations(ps, defaultStyle(node, pseudo)).concat(["content:" + content]).join(";") + "}");
      self.font(ps);
      self.text += content;
    });

    if (node.localName === "img" && node.currentSrc && node.currentSrc.indexOf("data:") !== 0) {
      this.images.push({ el: copy, src: node.currentSrc });
    }
    return copy;
  };

  /* Which faces the card uses: family, weight and style. */
  Copy.prototype.font = function (cs) {
    var family = cs.getPropertyValue("font-family").split(",")[0].trim().replace(/^["']|["']$/g, "").toLowerCase();
    if (!family) { return; }
    var w = parseInt(cs.getPropertyValue("font-weight"), 10) || 400;
    var s = cs.getPropertyValue("font-style") === "normal" ? "normal" : "italic";
    (this.faces[family] = this.faces[family] || {})[w + " " + s] = true;
  };

  // -- Fonts ------------------------------------------------------------------

  function dataUrl(blob) {
    return new Promise(function (resolve, reject) {
      var r = new FileReader();
      r.onload = function () { resolve(r.result); };
      r.onerror = function () { reject(r.error); };
      r.readAsDataURL(blob);
    });
  }

  var fetched = {};
  function fetchData(url) {
    if (!fetched[url]) {
      fetched[url] = fetch(url).then(function (res) {
        if (!res.ok) { throw new Error(url + ": " + res.status); }
        return res.blob();
      }).then(dataUrl);
    }
    return fetched[url];
  }

  /* Every @font-face the page has, as text with the address its URLs are
     relative to. A stylesheet from another origin (a webfont's provider)
     cannot be read through cssRules, so it is fetched instead. */
  var fontFaces = null;
  function pageFontFaces() {
    if (fontFaces) { return fontFaces; }
    var jobs = Array.prototype.map.call(document.styleSheets, function (sheet) {
      var base = sheet.href || document.baseURI;
      var rules;
      try { rules = sheet.cssRules; } catch (e) { rules = null; }
      if (rules) {
        return Promise.resolve(Array.prototype.filter.call(rules, function (r) {
          return r.type === 5;
        }).map(function (r) { return { css: r.cssText, base: base }; }));
      }
      if (!sheet.href) { return Promise.resolve([]); }
      return fetch(sheet.href).then(function (res) { return res.ok ? res.text() : ""; }).then(function (text) {
        return (text.match(/@font-face\s*\{[^}]*\}/g) || []).map(function (css) { return { css: css, base: base }; });
      }, function () { return []; });
    });
    fontFaces = Promise.all(jobs).then(function (lists) { return [].concat.apply([], lists); });
    return fontFaces;
  }

  function descriptor(css, name) {
    var m = css.match(new RegExp(name + "\\s*:\\s*([^;}]+)", "i"));
    return m ? m[1].trim() : "";
  }

  function inRange(css, text) {
    var range = descriptor(css, "unicode-range");
    if (!range) { return true; }
    var spans = range.split(",").map(function (r) {
      var m = r.trim().replace(/^u\+/i, "").split("-");
      var lo = m[0].replace(/\?/g, "0");
      var hi = m.length > 1 ? m[1] : m[0].replace(/\?/g, "f");
      return [parseInt(lo, 16), parseInt(hi, 16)];
    });
    for (var i = 0; i < text.length; i++) {
      var c = text.codePointAt(i);
      if (c > 0xffff) { i++; }
      for (var j = 0; j < spans.length; j++) {
        if (c >= spans[j][0] && c <= spans[j][1]) { return true; }
      }
    }
    return false;
  }

  function faceUsed(css, copy) {
    var family = descriptor(css, "font-family").replace(/^["']|["']$/g, "").toLowerCase();
    var used = copy.faces[family];
    if (!used) { return false; }
    var weights = descriptor(css, "font-weight").split(/\s+/).map(function (w) {
      return w === "bold" ? 700 : w === "normal" || w === "" ? 400 : parseInt(w, 10);
    });
    var lo = weights[0];
    var hi = weights.length > 1 ? weights[1] : weights[0];
    var style = /italic|oblique/i.test(descriptor(css, "font-style")) ? "italic" : "normal";
    return Object.keys(used).some(function (k) {
      var p = k.split(" ");
      var w = parseInt(p[0], 10);
      return p[1] === style && w >= lo && w <= hi;
    }) && inRange(css, copy.text);
  }

  /* The faces the card uses, with their files written into them. A face
     that cannot be fetched is left out: the picture then shows the next
     font in the stack, as a browser without that font would. */
  function embeddedFonts(copy) {
    return pageFontFaces().then(function (faces) {
      return Promise.all(faces.filter(function (f) { return faceUsed(f.css, copy); }).map(function (f) {
        var urls = [];
        f.css.replace(/url\(\s*(["']?)([^"')]+)\1\s*\)/g, function (all, q, u) { urls.push(u); return all; });
        return Promise.all(urls.map(function (u) {
          if (u.indexOf("data:") === 0) { return Promise.resolve([u, u]); }
          return fetchData(new URL(u, f.base).href).then(function (d) { return [u, d]; });
        })).then(function (pairs) {
          var css = f.css;
          pairs.forEach(function (p) { css = css.split(p[0]).join(p[1]); });
          return css;
        }, function (e) {
          window.console.warn("EpiSODIC share: a font could not be embedded", e);
          return "";
        });
      }));
    }).then(function (list) { return list.join("\n"); });
  }

  // -- The picture ------------------------------------------------------------

  /* The card's own background, which the chart is drawn on. */
  function background(chart) {
    for (var el = chart; el && el.nodeType === 1; el = el.parentNode) {
      var bg = window.getComputedStyle(el).backgroundColor;
      if (bg && bg !== "transparent" && !/rgba\(.*,\s*0\)$/.test(bg)) { return bg; }
    }
    return window.getComputedStyle(document.documentElement).getPropertyValue("--episodic-surface").trim();
  }

  function loadImage(src) {
    return new Promise(function (resolve, reject) {
      var img = new Image();
      img.onload = function () { resolve(img); };
      img.onerror = function () { reject(new Error("the picture of the chart could not be drawn")); };
      img.src = src;
    });
  }

  /* The copy is shorter than the chart where controls were left out. Its
     height is measured in a shadow root, where the page's stylesheets
     do not reach, just as they do not reach the picture. */
  function measuredHeight(wrap) {
    var host = document.createElement("div");
    host.style.cssText = "all:initial;position:absolute;inset-block-start:0;inset-inline-start:-100000px;visibility:hidden;pointer-events:none;";
    document.body.appendChild(host);
    var h = null;
    if (host.attachShadow) {
      var shadow = host.attachShadow({ mode: "open" });
      shadow.appendChild(wrap);
      h = wrap.getBoundingClientRect().height;
      shadow.removeChild(wrap);
    }
    host.parentNode.removeChild(host);
    return h;
  }

  /* A chart narrower than this, on a phone, is drawn at this width for
     its picture, as a desktop shows it, and then back at its own. Both
     draws and the copy between them happen in one go, before the page
     is painted again, so the reader never sees the wide one. */
  var DESKTOP_WIDTH = 720;

  function redraw(chart) {
    chart.dispatchEvent(new CustomEvent("episodic:redraw", { bubbles: true }));
  }

  function copyAtDesktopWidth(chart) {
    var narrow = chart.getBoundingClientRect().width < DESKTOP_WIDTH;
    var saved = chart.getAttribute("style");
    if (narrow) {
      chart.style.setProperty("inline-size", DESKTOP_WIDTH + "px", "important");
      chart.style.setProperty("max-inline-size", "none", "important");
      chart.style.setProperty("min-inline-size", DESKTOP_WIDTH + "px", "important");
      chart.style.setProperty("flex", "none", "important");
      redraw(chart);
    }
    try {
      var rect = chart.getBoundingClientRect();
      if (rect.width === 0 || rect.height === 0) { throw new Error("the chart is not shown"); }
      var copy = new Copy();
      return { rect: rect, copy: copy, root: copy.node(chart, true) };
    } finally {
      if (narrow) {
        if (saved === null) { chart.removeAttribute("style"); } else { chart.setAttribute("style", saved); }
        redraw(chart);
      }
    }
  }

  function picture(chart) {
    var taken;
    try { taken = copyAtDesktopWidth(chart); } catch (e) { return Promise.reject(e); }
    var rect = taken.rect;
    var copy = taken.copy;
    var root = taken.root;
    root.style.margin = "0";

    return Promise.all([
      embeddedFonts(copy),
      Promise.all(copy.images.map(function (i) {
        return fetchData(i.src).then(function (d) { i.el.setAttribute("src", d); });
      }))
    ]).then(function (res) {
      var wrap = document.createElementNS(XHTML, "div");
      wrap.setAttribute("dir", document.documentElement.getAttribute("dir") || "ltr");
      wrap.setAttribute("lang", document.documentElement.getAttribute("lang") || "");
      wrap.setAttribute("style", "padding:" + MARGIN + "px;background:" + background(chart) + ";");
      var style = document.createElementNS(XHTML, "style");
      style.textContent = res[0] + "\n" + copy.rules.join("\n") +
        "\n*{animation:none!important;transition:none!important;caret-color:transparent!important;}";
      wrap.appendChild(style);
      wrap.appendChild(root);
      var w = Math.ceil(rect.width + 2 * MARGIN);
      var h = Math.ceil(measuredHeight(wrap) || rect.height + 2 * MARGIN);
      var svg = '<svg xmlns="' + SVGNS + '" width="' + w + '" height="' + h + '" viewBox="0 0 ' + w + " " + h + '">' +
        '<foreignObject x="0" y="0" width="100%" height="100%">' +
        new XMLSerializer().serializeToString(wrap) +
        "</foreignObject></svg>";
      return loadImage("data:image/svg+xml;charset=utf-8," + encodeURIComponent(svg)).then(function (img) {
        var scale = Math.max(2, Math.min(3, window.devicePixelRatio || 1));
        scale = Math.min(scale, Math.sqrt(MAX_PIXELS / (w * h)));
        var canvas = document.createElement("canvas");
        canvas.width = Math.round(w * scale);
        canvas.height = Math.round(h * scale);
        var ctx = canvas.getContext("2d");
        ctx.scale(scale, scale);
        ctx.drawImage(img, 0, 0, w, h);
        return new Promise(function (resolve, reject) {
          canvas.toBlob(function (blob) {
            if (blob) { resolve(blob); } else { reject(new Error("the canvas gave no PNG")); }
          }, "image/png");
        });
      });
    });
  }

  function cardTitle(card) {
    var t = card.querySelector(".episodic-ov-card-title, .episodic-panel-title");
    return t ? t.textContent.replace(/\s+/g, " ").trim() : "";
  }

  function fileName(card) {
    var d = new Date();
    var pad = function (n) { return (n < 10 ? "0" : "") + n; };
    var date = d.getFullYear() + "-" + pad(d.getMonth() + 1) + "-" + pad(d.getDate());
    var name = ("EpiSODIC " + cardTitle(card)).replace(/[\\/:*?"<>|\u0000-\u001f]+/g, " ").replace(/\s+/g, " ").trim();
    return name.slice(0, 120) + " " + date + ".png";
  }

  /* A picture started on a press that was not followed by a click, or
     kept after a refused share, is of the chart as it was then. */
  var FRESH_MS = { started: 2000, ready: 30000 };

  function prepare(button) {
    if (button._episodicShare && Date.now() - button._episodicAt > FRESH_MS.started) {
      button._episodicShare = null;
    }
    if (!button._episodicShare) {
      button._episodicAt = Date.now();
      var card = button.closest(CARD);
      button._episodicShare = picture(button.episodicChart).then(function (blob) {
        return { file: new File([blob], fileName(card), { type: "image/png" }), title: cardTitle(card) };
      });
    }
    return button._episodicShare;
  }

  // -- Sharing ----------------------------------------------------------------

  function download(file) {
    var url = URL.createObjectURL(file);
    var a = document.createElement("a");
    a.href = url;
    a.download = file.name;
    document.body.appendChild(a);
    a.click();
    a.parentNode.removeChild(a);
    window.setTimeout(function () { URL.revokeObjectURL(url); }, 30000);
  }

  function canShare(file) {
    try {
      return !!(navigator.share && navigator.canShare && navigator.canShare({ files: [file] }));
    } catch (e) {
      return false;
    }
  }

  function failed(button, error) {
    window.console.error("EpiSODIC share:", error);
    button._episodicShare = null;
    button.removeAttribute("aria-busy");
    button.classList.add("episodic-share-failed");
    var text = button.getAttribute("data-share-failed");
    if (!button.hasAttribute("data-share-label")) { button.setAttribute("data-share-label", button.getAttribute("title") || ""); }
    button.setAttribute("title", text);
    button.setAttribute("aria-label", text);
  }

  function reset(button) {
    button.removeAttribute("aria-busy");
    button.classList.remove("episodic-share-failed");
    if (button.hasAttribute("data-share-label")) {
      var label = button.getAttribute("data-share-label");
      button.setAttribute("title", label);
      button.setAttribute("aria-label", label);
    }
  }

  function share(button, made) {
    if (!canShare(made.file)) {
      download(made.file);
      button._episodicShare = null;
      reset(button);
      return;
    }
    navigator.share({ files: [made.file], title: made.title }).then(function () {
      button._episodicShare = null;
      reset(button);
    }, function (e) {
      if (e && e.name === "AbortError") {
        /* Closed by the reader: nothing went wrong. */
        button._episodicShare = null;
        reset(button);
      } else if (e && e.name === "NotAllowedError" && !button._episodicRetried) {
        /* The picture took longer than the browser allows after a press:
           it is ready now, and the next press shares it at once. */
        button._episodicRetried = true;
        button.removeAttribute("aria-busy");
        button._episodicReady = made;
        button._episodicReadyAt = Date.now();
      } else {
        failed(button, e);
      }
    });
  }

  document.addEventListener("pointerdown", function (ev) {
    var button = ev.target.closest && ev.target.closest(".episodic-share");
    if (button && !(button._episodicReady && Date.now() - button._episodicReadyAt <= FRESH_MS.ready)) {
      prepare(button).catch(function () { /* reported on click */ });
    }
  }, true);

  document.addEventListener("click", function (ev) {
    var button = ev.target.closest && ev.target.closest(".episodic-share");
    if (!button) { return; }
    ev.preventDefault();
    ev.stopPropagation();
    if (button._episodicReady && Date.now() - button._episodicReadyAt > FRESH_MS.ready) {
      button._episodicReady = null;
      button._episodicShare = null;
    }
    if (button._episodicReady) {
      var made = button._episodicReady;
      button._episodicReady = null;
      button._episodicRetried = false;
      share(button, made);
      return;
    }
    button._episodicRetried = false;
    reset(button);
    button.setAttribute("aria-busy", "true");
    prepare(button).then(function (m) { share(button, m); }, function (e) { failed(button, e); });
  }, true);

  // -- Sharing a file: a rendered report -------------------------------------

  /* A `.episodic-share-file` button (R/app_dossier.R) names the file's
     address in the session's own report route, which checks the sign-in
     again, and the name to give it. Pressed, the file is fetched and
     handed to the share sheet, so that it can be attached to an email or
     a chat message; where there is no share sheet for files, it is
     downloaded. As for a chart, the fetch starts on pointerdown, and a
     share the browser refuses for taking too long is ready on the next
     press. */
  var FILE = ".episodic-share-file";

  function fetchFile(button) {
    if (button._episodicFile && Date.now() - button._episodicAt > FRESH_MS.ready) {
      button._episodicFile = null;
    }
    if (!button._episodicFile) {
      button._episodicAt = Date.now();
      var name = button.getAttribute("data-share-name");
      button._episodicFile = fetch(button.getAttribute("data-share-url"), { credentials: "same-origin" }).then(function (res) {
        if (!res.ok) { throw new Error("the report could not be fetched: " + res.status); }
        return res.blob();
      }).then(function (blob) {
        return {
          file: new File([blob], name, { type: blob.type || "text/html" }),
          title: button.getAttribute("data-share-title") || name
        };
      });
    }
    return button._episodicFile;
  }

  function fileFailed(button, error) {
    window.console.error("EpiSODIC share:", error);
    button._episodicFile = null;
    button.removeAttribute("aria-busy");
    /* Said beside the button, not only in its title: a phone shows no
       title. */
    var note = button.nextElementSibling;
    if (!note || !note.classList.contains("episodic-share-file-error")) {
      note = document.createElement("p");
      note.className = "episodic-form-error episodic-share-file-error";
      note.setAttribute("role", "alert");
      button.parentNode.insertBefore(note, button.nextSibling);
    }
    note.textContent = button.getAttribute("data-share-failed") || "";
  }

  function fileReset(button) {
    var note = button.nextElementSibling;
    if (note && note.classList.contains("episodic-share-file-error")) { note.parentNode.removeChild(note); }
  }

  function shareFile(button, made) {
    button.removeAttribute("aria-busy");
    if (!canShare(made.file)) {
      download(made.file);
      return;
    }
    navigator.share({ files: [made.file], title: made.title }).then(function () {
      button._episodicRetried = false;
    }, function (e) {
      if (e && e.name === "AbortError") {
        /* Closed by the reader: nothing went wrong. */
        button._episodicRetried = false;
      } else if (e && e.name === "NotAllowedError" && !button._episodicRetried) {
        /* Fetched too late for this press; the next one shares at once. */
        button._episodicRetried = true;
      } else {
        button._episodicRetried = false;
        fileFailed(button, e);
      }
    });
  }

  document.addEventListener("pointerdown", function (ev) {
    var button = ev.target.closest && ev.target.closest(FILE);
    if (button) { fetchFile(button).catch(function () { /* reported on click */ }); }
  }, true);

  document.addEventListener("click", function (ev) {
    var button = ev.target.closest && ev.target.closest(FILE);
    if (!button) { return; }
    ev.preventDefault();
    fileReset(button);
    button.setAttribute("aria-busy", "true");
    fetchFile(button).then(function (m) { shareFile(button, m); }, function (e) { fileFailed(button, e); });
  }, true);

  // -- Start ------------------------------------------------------------------

  function start() {
    scan();
    if (window.MutationObserver) {
      new MutationObserver(queueScan).observe(document.body, { childList: true, subtree: true });
    }
  }
  if (document.readyState === "loading") {
    document.addEventListener("DOMContentLoaded", start);
  } else {
    start();
  }
})();
