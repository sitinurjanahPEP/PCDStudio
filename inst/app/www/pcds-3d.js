/* ==========================================================================
   PCDS 3D EXPERIENCE LAYER  ·  pcds-3d.js
   --------------------------------------------------------------------------
   Presentation-only. Does NOT touch Shiny inputs/outputs, CDM engines or data.
   Adds:
     1. Ambient 3D background (perspective grid + depth particles)
     2. A drag-to-rotate 3D scene inside every panel header (one per panel)
     3. Mouse-driven 3D tilt + light glare on cards, tiles and panels
     4. Staggered 3D entrance / tab-flip / page-transition animations
     5. Pressable 3D buttons with ripple, KPI count-up, nav parallax
     6. A "3D" switch in the top bar (persisted) + automatic low-FPS fallback
   ========================================================================== */
(function () {
  'use strict';
  if (window.__PCDS3D__) return;
  window.__PCDS3D__ = true;

  var doc = document;
  var root = doc.documentElement;
  var RM = window.matchMedia && window.matchMedia('(prefers-reduced-motion: reduce)').matches;
  var COARSE = window.matchMedia && window.matchMedia('(pointer: coarse)').matches;

  function safeGet(k) { try { return window.localStorage.getItem(k); } catch (e) { return null; } }
  function safeSet(k, v) { try { window.localStorage.setItem(k, v); } catch (e) { /* ignore */ } }
  function clamp(v, a, b) { return Math.max(a, Math.min(b, v)); }
  function lerp(a, b, t) { return a + (b - a) * t; }
  function ease(t) { return t * t * (3 - 2 * t); }
  function isOff() { return root.classList.contains('p3d-off'); }

  /* ------------------------------------------------------------------------
     Colour palette (matches the existing PCDS neon-glass theme)
     ------------------------------------------------------------------------ */
  var C = {
    violet: [150, 100, 255], blue: [76, 140, 255], cyan: [54, 221, 244],
    mint: [56, 224, 192], pink: [255, 111, 145], amber: [244, 184, 96],
    slate: [140, 158, 202], white: [236, 241, 255], magenta: [224, 68, 255]
  };
  function rgba(c, a) { return 'rgba(' + c[0] + ',' + c[1] + ',' + c[2] + ',' + a + ')'; }
  function mix(a, b, t) { return [Math.round(lerp(a[0], b[0], t)), Math.round(lerp(a[1], b[1], t)), Math.round(lerp(a[2], b[2], t))]; }

  function rng(seed) { // mulberry32 — deterministic so scenes are stable
    var a = seed >>> 0;
    return function () {
      a |= 0; a = (a + 0x6D2B79F5) | 0;
      var t = Math.imul(a ^ (a >>> 15), 1 | a);
      t = (t + Math.imul(t ^ (t >>> 7), 61 | t)) ^ t;
      return ((t ^ (t >>> 14)) >>> 0) / 4294967296;
    };
  }

  /* ------------------------------------------------------------------------
     Glow sprites (cached radial gradients — far cheaper than shadowBlur)
     ------------------------------------------------------------------------ */
  var spriteCache = {};
  function glowSprite(c) {
    var key = c.join(',');
    if (spriteCache[key]) return spriteCache[key];
    var s = doc.createElement('canvas'); s.width = s.height = 64;
    var g = s.getContext('2d');
    var gr = g.createRadialGradient(32, 32, 0, 32, 32, 32);
    gr.addColorStop(0, rgba(c, 0.95));
    gr.addColorStop(0.25, rgba(c, 0.45));
    gr.addColorStop(0.6, rgba(c, 0.12));
    gr.addColorStop(1, rgba(c, 0));
    g.fillStyle = gr; g.fillRect(0, 0, 64, 64);
    spriteCache[key] = s;
    return s;
  }

  /* ========================================================================
     1. 3D SCENE ENGINE  (tiny software renderer: rotate → perspective → paint)
     ======================================================================== */
  var CAM = 3.4;       // camera distance
  var LIGHT = (function () { var l = [-0.45, 0.8, -0.55], m = Math.hypot(l[0], l[1], l[2]); return [l[0] / m, l[1] / m, l[2] / m]; })();

  // ---- primitive builders -------------------------------------------------
  function box(cx, cy, cz, sx, sy, sz, col, a, glow) {
    var x0 = cx - sx / 2, x1 = cx + sx / 2, y0 = cy - sy / 2, y1 = cy + sy / 2, z0 = cz - sz / 2, z1 = cz + sz / 2;
    var F = [
      [[[x0, y1, z0], [x1, y1, z0], [x1, y1, z1], [x0, y1, z1]], [0, 1, 0]],
      [[[x0, y0, z0], [x1, y0, z0], [x1, y0, z1], [x0, y0, z1]], [0, -1, 0]],
      [[[x0, y0, z0], [x1, y0, z0], [x1, y1, z0], [x0, y1, z0]], [0, 0, -1]],
      [[[x0, y0, z1], [x1, y0, z1], [x1, y1, z1], [x0, y1, z1]], [0, 0, 1]],
      [[[x0, y0, z0], [x0, y0, z1], [x0, y1, z1], [x0, y1, z0]], [-1, 0, 0]],
      [[[x1, y0, z0], [x1, y0, z1], [x1, y1, z1], [x1, y1, z0]], [1, 0, 0]]
    ];
    var out = [];
    for (var i = 0; i < 6; i++) out.push({ k: 'poly', pts: F[i][0], n: F[i][1], col: col, a: a == null ? 0.85 : a, edge: glow ? rgba(col, 0.9) : rgba(C.white, 0.16) });
    return out;
  }
  function circle(cx, cy, cz, r, n, tiltX, tiltY) {
    var pts = [], i, th, p;
    for (i = 0; i <= n; i++) {
      th = (i / n) * Math.PI * 2;
      p = [r * Math.cos(th), 0, r * Math.sin(th)];
      p = rotXYZ(p, tiltX || 0, tiltY || 0);
      pts.push([p[0] + cx, p[1] + cy, p[2] + cz]);
    }
    return pts;
  }
  function rotXYZ(p, ax, ay) {
    var x = p[0], y = p[1], z = p[2], c, s, t;
    c = Math.cos(ax); s = Math.sin(ax); t = y * c - z * s; z = y * s + z * c; y = t;
    c = Math.cos(ay); s = Math.sin(ay); t = x * c + z * s; z = -x * s + z * c; x = t;
    return [x, y, z];
  }

  // ---- scene definitions ---------------------------------------------------
  // Each builder returns a function(t, S) -> array of primitives.
  // Primitive kinds: pt {p,r,col,glow,label,tip}  ln {a,b,col,w,al}  path {pts,col,w,al}
  //                  poly {pts,col,a,n,edge}      txt {p,s,col,size}   hud {x,y,s,col}
  var SCENES = {};

  // Overview — atom: items / attributes / models / evidence orbit one core
  SCENES.overview = function () {
    var orbs = [[0, 0, 0.92], [1.05, 0.6, 0.78], [-1.05, 0.6, 0.64]];
    var names = [['ITEMS', C.cyan, 0, 0.9], ['ATTRIBUTES', C.violet, 1, 0.7], ['MODELS', C.mint, 2, 0.8], ['EVIDENCE', C.amber, 1, -0.6]];
    var tips = { ITEMS: 'Observed responses', ATTRIBUTES: 'Latent cognitive skills', MODELS: 'DINA · G-DINA · LCDM…', EVIDENCE: 'Fit + diagnostic classes' };
    return function (t) {
      var it = [], i;
      it.push({ k: 'pt', p: [0, 0, 0], r: 20 + 3 * Math.sin(t * 2.2), col: C.violet, glow: 3.2 });
      it.push({ k: 'pt', p: [0, 0, 0], r: 7, col: C.white, glow: 1.4 });
      for (i = 0; i < 3; i++) {
        var o = orbs[i];
        it.push({ k: 'path', pts: circle(0, 0, 0, o[2], 72, o[0], o[1] + t * 0.1), col: i === 0 ? C.cyan : i === 1 ? C.violet : C.mint, w: 1.2, al: 0.5 });
      }
      for (i = 0; i < names.length; i++) {
        var n = names[i], o2 = orbs[n[2]], th = t * (0.8 + n[2] * 0.25) * (n[3] > 0 ? 1 : -1) + i * 1.7;
        var p = rotXYZ([o2[2] * Math.cos(th), 0, o2[2] * Math.sin(th)], o2[0], o2[1] + t * 0.1);
        it.push({ k: 'pt', p: p, r: 6.5, col: n[1], glow: 2.4, label: n[0], tip: tips[n[0]] });
      }
      return it;
    };
  };

  // Project workspace — stacked project snapshots/versions
  SCENES.project = function () {
    var cols = [C.cyan, C.blue, C.violet, C.magenta, C.pink];
    return function (t) {
      var it = [], i, y, bob, W = 0.85, D = 0.6;
      for (i = 0; i < 5; i++) {
        bob = Math.sin(t * 1.1 + i * 0.9) * 0.05;
        y = -0.72 + i * 0.36 + bob;
        it.push({ k: 'poly', pts: [[-W, y, -D], [W, y, -D], [W, y, D], [-W, y, D]], col: cols[i], a: 0.2, n: [0, 1, 0], edge: rgba(cols[i], 0.85) });
        for (var j = 0; j < 3; j++) it.push({ k: 'ln', a: [-W * 0.6, y + 0.004, -D * 0.4 + j * D * 0.4], b: [W * (0.3 + 0.2 * ((i + j) % 3)), y + 0.004, -D * 0.4 + j * D * 0.4], col: cols[i], w: 1.4, al: 0.7 });
        it.push({ k: 'pt', p: [W, y, D], r: 4.2, col: cols[i], glow: 1.6, label: 'v' + (i + 1), tip: 'Snapshot v' + (i + 1) + ' · versioned & hashed' });
      }
      var py = lerp(0.85, -0.85, (t * 0.35) % 1);
      it.push({ k: 'ln', a: [0, 0.95, 0], b: [0, -0.9, 0], col: C.white, w: 1, al: 0.22 });
      it.push({ k: 'pt', p: [0, py, 0], r: 6, col: C.white, glow: 2.4 });
      return it;
    };
  };

  // Data management — examinee × item response matrix as 3D bars
  SCENES.data = function () {
    var R = rng(11), M = [], r, c, rows = 6, cols = 8;
    for (r = 0; r < rows; r++) { M[r] = []; for (c = 0; c < cols; c++) M[r][c] = R() > 0.42 ? 1 : 0; }
    return function (t) {
      var it = [], sr = Math.floor(t * 1.1) % rows, sp = (t * 1.1) % 1;
      for (r = 0; r < rows; r++) {
        for (c = 0; c < cols; c++) {
          var v = M[r][c], hot = r === sr;
          var h = (v ? 0.34 : 0.1) * (1 + 0.28 * Math.sin(t * 1.6 + c * 0.55 + r * 0.4)) + (hot ? 0.12 * Math.sin(sp * Math.PI) : 0);
          var col = hot ? (v ? C.amber : mix(C.slate, C.amber, 0.5)) : (v ? C.mint : C.slate);
          var cx = (c - (cols - 1) / 2) * 0.22, cz = (r - (rows - 1) / 2) * 0.24;
          var bs = box(cx, -0.45 + h / 2, cz, 0.17, h, 0.17, col, v ? 0.92 : 0.7, hot);
          for (var k = 0; k < bs.length; k++) it.push(bs[k]);
          if (r === 0 && c === 0) it.push({ k: 'pt', p: [cx, -0.45 + h + 0.06, cz], r: 3, col: C.white, label: 'x₁₁', tip: 'Response of examinee 1 to item 1' });
        }
      }
      it.push({ k: 'txt', p: [0, -0.52, rows * 0.13 + 0.2], s: 'ITEMS  →', col: C.cyan, size: 10 });
      it.push({ k: 'txt', p: [-(cols / 2) * 0.22 - 0.22, -0.52, 0], s: 'EXAMINEES', col: C.violet, size: 10 });
      it.push({ k: 'hud', x: 10, y: 'b', s: '1 = correct  ·  0 = incorrect', col: C.slate });
      return it;
    };
  };

  // Attribute specification — prerequisite network of latent skills
  SCENES.attributes = function () {
    var N = [[-0.8, 0.2, 0.0, 'A1'], [-0.25, 0.65, -0.4, 'A2'], [-0.25, -0.35, 0.45, 'A3'], [0.35, 0.2, 0.0, 'A4'], [0.85, 0.7, 0.35, 'A5'], [0.85, -0.55, -0.3, 'A6']];
    var E = [[0, 1], [0, 2], [1, 3], [2, 3], [3, 4], [2, 5]];
    var cols = [C.cyan, C.violet, C.blue, C.mint, C.amber, C.pink];
    return function (t) {
      var it = [], i;
      for (i = 0; i < E.length; i++) {
        var a = N[E[i][0]], b = N[E[i][1]];
        it.push({ k: 'ln', a: a, b: b, col: C.white, w: 1.2, al: 0.28 });
        var u = (t * 0.45 + i * 0.17) % 1;
        it.push({ k: 'pt', p: [lerp(a[0], b[0], u), lerp(a[1], b[1], u), lerp(a[2], b[2], u)], r: 3.2, col: cols[E[i][0]], glow: 1.6 });
      }
      for (i = 0; i < N.length; i++) {
        it.push({ k: 'pt', p: N[i], r: 9 + 1.6 * Math.sin(t * 2 + i), col: cols[i], glow: 2.3, label: N[i][3], tip: N[i][3] + ' · latent attribute (prerequisite hierarchy)' });
      }
      it.push({ k: 'hud', x: 10, y: 'b', s: 'edges = prerequisite relations', col: C.slate });
      return it;
    };
  };

  // Q-matrix — items ↔ attributes incidence
  SCENES.qmatrix = function () {
    var Q = [[1, 0, 0], [0, 1, 0], [1, 1, 0], [0, 0, 1], [0, 1, 1], [1, 0, 1]];
    var ac = [C.cyan, C.violet, C.mint];
    var edges = [], i, j;
    for (i = 0; i < Q.length; i++) for (j = 0; j < 3; j++) if (Q[i][j]) edges.push([i, j]);
    return function (t) {
      var it = [], X = 0.95;
      it.push({ k: 'poly', pts: [[-X, -0.85, -0.1], [-X, 0.85, -0.1], [-X, 0.85, 0.1], [-X, -0.85, 0.1]], col: C.blue, a: 0.1, n: [1, 0, 0], edge: rgba(C.blue, 0.5), both: true });
      it.push({ k: 'poly', pts: [[X, -0.6, -0.1], [X, 0.6, -0.1], [X, 0.6, 0.1], [X, -0.6, 0.1]], col: C.violet, a: 0.1, n: [-1, 0, 0], edge: rgba(C.violet, 0.5), both: true });
      var act = Math.floor(t * 1.8) % edges.length;
      for (i = 0; i < edges.length; i++) {
        var e = edges[i], a = [-X, 0.72 - e[0] * 0.288, 0], b = [X, 0.4 - e[1] * 0.4, 0];
        var on = i === act;
        it.push({ k: 'ln', a: a, b: b, col: ac[e[1]], w: on ? 2.6 : 1.1, al: on ? 1 : 0.3 });
        if (on) { var u = (t * 1.8) % 1; it.push({ k: 'pt', p: [lerp(a[0], b[0], u), lerp(a[1], b[1], u), 0], r: 5, col: C.white, glow: 2.2 }); }
      }
      for (i = 0; i < Q.length; i++) it.push({ k: 'pt', p: [-X, 0.72 - i * 0.288, 0], r: 5.5, col: C.blue, glow: 1.8, label: 'I' + (i + 1), tip: 'Item ' + (i + 1) + ' → attributes ' + Q[i].map(function (v, k) { return v ? 'A' + (k + 1) : ''; }).filter(Boolean).join(' + ') });
      for (j = 0; j < 3; j++) it.push({ k: 'pt', p: [X, 0.4 - j * 0.4, 0], r: 8, col: ac[j], glow: 2.4, label: 'A' + (j + 1), tip: 'Attribute A' + (j + 1) });
      it.push({ k: 'hud', x: 10, y: 'b', s: 'q_ik = 1 → item i requires attribute k', col: C.slate });
      return it;
    };
  };

  // Q-matrix validation — scanning plane verifying a point cloud
  SCENES.validation = function () {
    var R = rng(5), P = [], i;
    for (i = 0; i < 110; i++) P.push([(R() - 0.5) * 1.7, (R() - 0.5) * 1.7, (R() - 0.5) * 1.7, i % 17 === 0]);
    var cube = [[-1, -1, -1], [1, -1, -1], [1, 1, -1], [-1, 1, -1], [-1, -1, 1], [1, -1, 1], [1, 1, 1], [-1, 1, 1]];
    var ed = [[0, 1], [1, 2], [2, 3], [3, 0], [4, 5], [5, 6], [6, 7], [7, 4], [0, 4], [1, 5], [2, 6], [3, 7]];
    var s = 0.9;
    return function (t) {
      var it = [], y = Math.sin(t * 0.8) * 0.85, k, p;
      for (k = 0; k < ed.length; k++) { var a = cube[ed[k][0]], b = cube[ed[k][1]]; it.push({ k: 'ln', a: [a[0] * s, a[1] * s, a[2] * s], b: [b[0] * s, b[1] * s, b[2] * s], col: C.blue, w: 1, al: 0.3 }); }
      var done = 0;
      for (k = 0; k < P.length; k++) {
        p = P[k];
        var seen = p[1] < y, bad = p[3];
        done += seen ? 1 : 0;
        var col = bad ? (seen ? C.pink : C.slate) : (seen ? C.mint : C.slate);
        it.push({ k: 'pt', p: p, r: bad && seen ? 5 + 1.5 * Math.sin(t * 6) : 3, col: col, glow: seen ? 1.5 : 0.4, label: bad && seen ? '!' : null, tip: bad && seen ? 'Flagged: possible misspecified q-entry' : null });
      }
      it.push({ k: 'poly', pts: [[-s, y, -s], [s, y, -s], [s, y, s], [-s, y, s]], col: C.cyan, a: 0.16, n: [0, 1, 0], edge: rgba(C.cyan, 0.9), both: true });
      it.push({ k: 'hud', x: 10, y: 'b', s: 'validated ' + Math.round(done / P.length * 100) + '%  ·  red = flagged', col: C.slate });
      return it;
    };
  };

  // Estimation — EM iterations spiralling into convergence
  SCENES.estimation = function () {
    var R = rng(23), P = [], i;
    for (i = 0; i < 120; i++) P.push({ a: R() * 6.283, r: 0.45 + R() * 0.55, y: (R() - 0.5) * 1.5, w: 0.7 + R() * 0.8, c: R() });
    return function (t) {
      var it = [], T = 7, u = (t % T) / T, e = ease(u), k, iter = Math.floor(u * 28) + 1;
      var estep = Math.floor(t * 2) % 2 === 0;
      it.push({ k: 'path', pts: circle(0, 0, 0, 0.98, 64, 0, 0), col: C.cyan, w: estep ? 2.4 : 1, al: estep ? 0.85 : 0.25 });
      it.push({ k: 'path', pts: circle(0, 0, 0, 0.62, 64, 0, 0), col: C.violet, w: estep ? 1 : 2.4, al: estep ? 0.25 : 0.85 });
      for (k = 0; k < P.length; k++) {
        var p = P[k], th = p.a + u * 18 * p.w, rr = lerp(p.r, 0.05, e), yy = p.y * (1 - e);
        it.push({ k: 'pt', p: [rr * Math.cos(th), yy, rr * Math.sin(th)], r: 2.6 + (1 - e) * 1.2, col: mix(C.cyan, C.violet, p.c), glow: 1.2 });
      }
      it.push({ k: 'pt', p: [0, 0, 0], r: 6 + e * 18, col: C.mint, glow: 2.6, label: 'θ̂', tip: 'Converged parameter estimate' });
      it.push({ k: 'txt', p: [0.98, 0.02, 0], s: 'E', col: C.cyan, size: 11 });
      it.push({ k: 'txt', p: [0.62, 0.02, 0], s: 'M', col: C.violet, size: 11 });
      it.push({ k: 'hud', x: 10, y: 'b', s: 'EM iter ' + iter + '  ·  Δlog L = ' + (Math.pow(10, -1 - e * 4.6)).toExponential(1), col: C.slate });
      return it;
    };
  };

  // Evaluation — 3D bar chart of competing models
  SCENES.evaluation = function () {
    var names = ['DINA', 'DINO', 'G-DINA', 'A-CDM', 'LLM', 'LCDM'], val = [0.55, 0.42, 0.88, 0.63, 0.6, 0.74];
    var cols = [C.cyan, C.blue, C.mint, C.violet, C.magenta, C.amber];
    return function (t) {
      var it = [], i, g;
      for (g = -3; g <= 3; g++) {
        it.push({ k: 'ln', a: [-1.05, -0.55, g * 0.15], b: [1.05, -0.55, g * 0.15], col: C.white, w: 1, al: 0.07 });
      }
      for (i = 0; i < 6; i++) {
        var grow = ease(clamp((t % 8) * 0.9 - i * 0.12, 0, 1)), h = val[i] * 1.25 * grow * (0.97 + 0.03 * Math.sin(t * 2 + i));
        var x = (i - 2.5) * 0.36, best = i === 2;
        var bs = box(x, -0.55 + h / 2, 0, 0.24, Math.max(h, 0.01), 0.3, cols[i], 0.9, best);
        for (var k = 0; k < bs.length; k++) it.push(bs[k]);
        it.push({ k: 'pt', p: [x, -0.55 + h + 0.07, 0], r: best ? 5 : 3, col: best ? C.white : cols[i], glow: best ? 2 : 0.5, label: names[i], tip: names[i] + ' · relative fit ' + Math.round(val[i] * 100) });
      }
      it.push({ k: 'hud', x: 10, y: 'b', s: 'AIC · BIC · SRMSR  →  best-fitting model rises', col: C.slate });
      return it;
    };
  };

  // Diagnostics — mastery profile as a radar prism (pre vs post)
  SCENES.diagnostics = function () {
    var K = 5, v1 = [0.45, 0.7, 0.35, 0.6, 0.5], v2 = [0.75, 0.85, 0.6, 0.8, 0.7];
    function ring(v, y, t, ph) {
      var pts = [], k;
      for (k = 0; k < K; k++) { var r = 0.95 * clamp(v[k] + 0.06 * Math.sin(t * 1.7 + k + ph), 0.05, 1), a = (k / K) * 6.283 - 1.5708; pts.push([r * Math.cos(a), y, r * Math.sin(a)]); }
      return pts;
    }
    return function (t) {
      var it = [], k, p1 = ring(v1, -0.28, t, 0), p2 = ring(v2, 0.28, t, 1.3), a;
      for (var lv = 1; lv <= 3; lv++) { var pts = [], r = 0.32 * lv; for (k = 0; k <= K; k++) { a = ((k % K) / K) * 6.283 - 1.5708; pts.push([r * Math.cos(a), 0, r * Math.sin(a)]); } it.push({ k: 'path', pts: pts, col: C.white, w: 1, al: 0.12 }); }
      for (k = 0; k < K; k++) {
        a = (k / K) * 6.283 - 1.5708;
        it.push({ k: 'ln', a: [0, 0, 0], b: [0.98 * Math.cos(a), 0, 0.98 * Math.sin(a)], col: C.white, w: 1, al: 0.16 });
        var q = (k + 1) % K;
        it.push({ k: 'poly', pts: [p1[k], p1[q], p2[q], p2[k]], col: C.blue, a: 0.2, edge: rgba(C.blue, 0.3), both: true });
        it.push({ k: 'ln', a: p1[k], b: p1[q], col: C.cyan, w: 2, al: 0.95 });
        it.push({ k: 'ln', a: p2[k], b: p2[q], col: C.violet, w: 2, al: 0.95 });
        it.push({ k: 'pt', p: p1[k], r: 4.6, col: C.cyan, glow: 1.6 });
        it.push({ k: 'pt', p: p2[k], r: 4.6, col: C.violet, glow: 1.6, label: 'A' + (k + 1), tip: 'A' + (k + 1) + ' mastery: ' + Math.round(v1[k] * 100) + '% → ' + Math.round(v2[k] * 100) + '%' });
      }
      it.push({ k: 'hud', x: 10, y: 'b', s: 'cyan = occasion 1  ·  violet = occasion 2', col: C.slate });
      return it;
    };
  };

  // Comparative cohorts — two moving mastery surfaces
  SCENES.comparative = function () {
    var N = 13;
    function surf(t, off, amp, ph) {
      var rows = [], i, j;
      for (i = 0; i < N; i++) { rows[i] = []; for (j = 0; j < N; j++) { var x = (i / (N - 1) - 0.5) * 2, z = (j / (N - 1) - 0.5) * 2; rows[i][j] = [x * 0.95, off + amp * Math.sin(x * 2.4 + t * 0.9 + ph) * Math.cos(z * 2.2 - t * 0.7 + ph), z * 0.95]; } }
      return rows;
    }
    return function (t) {
      var it = [], A = surf(t, -0.28, 0.2, 0), B = surf(t, 0.34, 0.26, 1.3), i, j;
      function paint(S, col, al) {
        for (i = 0; i < N; i++) { it.push({ k: 'path', pts: S[i], col: col, w: 1.2, al: al }); var c = []; for (j = 0; j < N; j++) c.push(S[j][i]); it.push({ k: 'path', pts: c, col: col, w: 1.2, al: al }); }
      }
      paint(A, C.cyan, 0.7); paint(B, C.violet, 0.7);
      it.push({ k: 'pt', p: A[6][6], r: 6, col: C.cyan, glow: 2, label: 'Pre', tip: 'Pre-test cohort mastery surface' });
      it.push({ k: 'pt', p: B[6][6], r: 6, col: C.violet, glow: 2, label: 'Post', tip: 'Post-test cohort mastery surface' });
      it.push({ k: 'ln', a: A[6][6], b: B[6][6], col: C.white, w: 1.2, al: 0.5 });
      it.push({ k: 'hud', x: 10, y: 'b', s: 'surface height = mastery prevalence', col: C.slate });
      return it;
    };
  };

  // Publication studio — fanned report pages with a chart
  SCENES.reports = function () {
    var cols = [C.cyan, C.blue, C.violet, C.magenta, C.pink];
    return function (t) {
      var it = [], fan = 0.28 + 0.2 * Math.sin(t * 0.8), i, n = 5, H = 0.62, Wd = 1.15;
      for (i = n - 1; i >= 0; i--) {
        var a = i * fan, ca = Math.cos(a), sa = Math.sin(a), x0 = -0.55;
        function P(u, v) { return [x0 + u * Wd * ca, v, u * Wd * sa]; }
        it.push({ k: 'poly', pts: [P(0, -H), P(1, -H), P(1, H), P(0, H)], col: cols[i], a: i === 0 ? 0.3 : 0.17, n: [-sa, 0, ca], edge: rgba(cols[i], 0.8), both: true });
        if (i === 0) {
          for (var l = 0; l < 5; l++) it.push({ k: 'ln', a: P(0.1, 0.46 - l * 0.1), b: P(l % 2 ? 0.62 : 0.88, 0.46 - l * 0.1), col: C.white, w: 1.3, al: 0.55 });
          var hs = [0.25, 0.42, 0.33, 0.55];
          for (var b = 0; b < 4; b++) { var bu = 0.14 + b * 0.2, hh = hs[b] * (0.8 + 0.2 * Math.sin(t * 2 + b)); it.push({ k: 'poly', pts: [P(bu, -0.5), P(bu + 0.12, -0.5), P(bu + 0.12, -0.5 + hh), P(bu, -0.5 + hh)], col: C.mint, a: 0.75, edge: rgba(C.mint, 0.9), both: true }); }
          it.push({ k: 'pt', p: P(0.5, 0.5), r: 4, col: C.white, glow: 1.2, label: 'APA 7', tip: 'APA 7th · vector figures · replication bundle' });
        }
      }
      it.push({ k: 'hud', x: 10, y: 'b', s: 'report · figures · replication bundle', col: C.slate });
      return it;
    };
  };

  var SCENE_FOR_PAGE = {
    overview: 'overview', project: 'project', data: 'data', attributes: 'attributes',
    qmatrix: 'qmatrix', validation: 'validation', estimation: 'estimation',
    evaluation: 'evaluation', comparative: 'comparative', diagnostics: 'diagnostics',
    reports: 'reports'
  };

  // ---- Scene runtime --------------------------------------------------------
  function Scene(canvas, name, host) {
    this.cv = canvas; this.ctx = canvas.getContext('2d'); this.host = host;
    this.build = SCENES[name](); this.name = name;
    this.yaw = 0.6; this.pitch = 0.32; this.vy = 0; this.vp = 0;
    this.paused = false; this.drag = null; this.moved = 0; this.visible = true;
    this.hover = null; this.mx = -999; this.my = -999; this.t0 = performance.now(); this.lastT = this.t0; this.tt = 0;
    this.dead = false; this.w = 0; this.h = 0; this.dpr = 1;
    this._bind(); this.resize();
    var self = this;
    if ('IntersectionObserver' in window) {
      this.io = new IntersectionObserver(function (en) { self.visible = en[0].isIntersecting; }, { threshold: 0.01 });
      this.io.observe(canvas);
    }
    if ('ResizeObserver' in window) { this.ro = new ResizeObserver(function () { self.resize(); }); this.ro.observe(canvas); }
    this._tick = function (now) { self.frame(now); };
    requestAnimationFrame(this._tick);
  }
  Scene.prototype._bind = function () {
    var s = this, cv = this.cv;
    function pos(e) { var r = cv.getBoundingClientRect(); return [e.clientX - r.left, e.clientY - r.top]; }
    cv.addEventListener('pointerdown', function (e) {
      var p = pos(e); s.drag = { x: p[0], y: p[1] }; s.moved = 0; s.vy = s.vp = 0;
      try { cv.setPointerCapture(e.pointerId); } catch (x) { /* ignore */ }
      s.host.classList.add('is-dragging');
    });
    cv.addEventListener('pointermove', function (e) {
      var p = pos(e); s.mx = p[0]; s.my = p[1];
      if (s.drag) {
        var dx = p[0] - s.drag.x, dy = p[1] - s.drag.y; s.drag.x = p[0]; s.drag.y = p[1];
        s.moved += Math.abs(dx) + Math.abs(dy);
        s.yaw += dx * 0.011; s.pitch = clamp(s.pitch + dy * 0.008, -1.25, 1.25);
        s.vy = dx * 0.011; s.vp = dy * 0.008;
        if (isOff() || RM) s.draw(s.tt);
      }
    });
    function up() {
      if (!s.drag) return;
      if (s.moved < 4) s.setPaused(!s.paused);
      s.drag = null; s.host.classList.remove('is-dragging');
    }
    cv.addEventListener('pointerup', up);
    cv.addEventListener('pointercancel', up);
    cv.addEventListener('pointerleave', function () { s.mx = s.my = -999; });
    cv.addEventListener('wheel', function (e) { /* keep page scrolling; no zoom hijack */ }, { passive: true });
  };
  Scene.prototype.setPaused = function (p) {
    this.paused = p; this.host.classList.toggle('is-paused', p);
    var b = this.host.querySelector('[data-act="pause"]');
    if (b) { b.setAttribute('aria-pressed', p ? 'true' : 'false'); b.title = p ? 'Resume animation' : 'Pause animation'; var i = b.querySelector('i'); if (i) i.className = p ? 'fa fa-play' : 'fa fa-pause'; }
  };
  Scene.prototype.reset = function () { this.yaw = 0.6; this.pitch = 0.32; this.vy = this.vp = 0; if (isOff() || RM) this.draw(this.tt); };
  Scene.prototype.resize = function () {
    var r = this.cv.getBoundingClientRect();
    if (!r.width || !r.height) return;
    this.dpr = Math.min(window.devicePixelRatio || 1, 2);
    this.w = r.width; this.h = r.height;
    this.cv.width = Math.round(r.width * this.dpr); this.cv.height = Math.round(r.height * this.dpr);
    this.draw(this.tt);
  };
  Scene.prototype.frame = function (now) {
    if (this.dead) return;
    if (!this.cv.isConnected) { this.destroy(); return; }
    requestAnimationFrame(this._tick);
    if (document.hidden || !this.visible) { this.lastT = now; return; }
    var dt = Math.min(0.05, (now - this.lastT) / 1000); this.lastT = now;
    var animate = !(RM || isOff());
    if (animate && !this.paused) this.tt += dt;
    if (!this.drag && animate) {
      if (!this.paused) this.yaw += dt * 0.22;
      this.yaw += this.vy; this.pitch = clamp(this.pitch + this.vp, -1.25, 1.25);
      this.vy *= 0.94; this.vp *= 0.94;
      // ease pitch back toward a pleasant default when idle
      if (Math.abs(this.vp) < 0.0005) this.pitch += (0.32 - this.pitch) * 0.004;
    }
    this.draw(this.tt);
  };
  Scene.prototype.destroy = function () { this.dead = true; if (this.io) this.io.disconnect(); if (this.ro) this.ro.disconnect(); };

  Scene.prototype.xf = function (p) { // rotate + perspective → screen
    var x = p[0], y = p[1], z = p[2];
    var cy = Math.cos(this.yaw), sy = Math.sin(this.yaw), cp = Math.cos(this.pitch), sp = Math.sin(this.pitch);
    var x1 = x * cy + z * sy, z1 = -x * sy + z * cy;
    var y1 = y * cp + z1 * sp, z2 = -y * sp + z1 * cp;
    var f = CAM / (CAM + z2);
    return { x: this.w / 2 + x1 * this.k * f, y: this.h / 2 - y1 * this.k * f, z: z2, f: f };
  };
  Scene.prototype.nrm = function (n) {
    var cy = Math.cos(this.yaw), sy = Math.sin(this.yaw), cp = Math.cos(this.pitch), sp = Math.sin(this.pitch);
    var x1 = n[0] * cy + n[2] * sy, z1 = -n[0] * sy + n[2] * cy;
    return [x1, n[1] * cp + z1 * sp, -n[1] * sp + z1 * cp];
  };

  Scene.prototype.draw = function (t) {
    var ctx = this.ctx, w = this.w, h = this.h, i;
    if (!w || !h) return;
    this.k = Math.min(w * 0.36, h * 0.4);
    ctx.setTransform(this.dpr, 0, 0, this.dpr, 0, 0);
    ctx.clearRect(0, 0, w, h);
    // soft floor glow
    var fg = ctx.createRadialGradient(w / 2, h * 0.86, 4, w / 2, h * 0.86, w * 0.5);
    fg.addColorStop(0, 'rgba(120,90,255,.16)'); fg.addColorStop(1, 'rgba(120,90,255,0)');
    ctx.fillStyle = fg; ctx.fillRect(0, 0, w, h);

    var prims = this.build(t, this), list = [], hud = [], txts = [];
    for (i = 0; i < prims.length; i++) {
      var p = prims[i], d;
      if (p.k === 'pt') { var q = this.xf(p.p); list.push({ d: q.z, p: p, q: q }); }
      else if (p.k === 'ln') { var a = this.xf(p.a), b = this.xf(p.b); list.push({ d: (a.z + b.z) / 2, p: p, a: a, b: b }); }
      else if (p.k === 'path' || p.k === 'poly') {
        var s = [], zz = 0; for (var j = 0; j < p.pts.length; j++) { var v = this.xf(p.pts[j]); s.push(v); zz += v.z; }
        var item = { d: zz / s.length, p: p, s: s };
        if (p.k === 'poly') {
          if (p.n) { var nr = this.nrm(p.n); item.nr = nr; if (!p.both && nr[2] > 0.02) continue; }
        }
        list.push(item);
      } else if (p.k === 'txt') { var tq = this.xf(p.p); list.push({ d: tq.z - 0.01, p: p, q: tq }); }
      else if (p.k === 'hud') hud.push(p);
    }
    list.sort(function (A, B) { return B.d - A.d; });

    var hover = null, hoverD = 22;
    for (i = 0; i < list.length; i++) {
      var o = list[i], pr = o.p;
      if (pr.k === 'poly') {
        var br = 0.62;
        if (o.nr) { var dl = o.nr[0] * LIGHT[0] + o.nr[1] * LIGHT[1] + o.nr[2] * LIGHT[2]; br = 0.5 + 0.5 * clamp(dl, -0.4, 1); if (o.nr[2] > 0) br *= 0.8; }
        var fc = [Math.min(255, pr.col[0] * br + 22 * br), Math.min(255, pr.col[1] * br + 22 * br), Math.min(255, pr.col[2] * br + 22 * br)];
        ctx.beginPath(); ctx.moveTo(o.s[0].x, o.s[0].y);
        for (var m = 1; m < o.s.length; m++) ctx.lineTo(o.s[m].x, o.s[m].y);
        ctx.closePath();
        ctx.fillStyle = 'rgba(' + (fc[0] | 0) + ',' + (fc[1] | 0) + ',' + (fc[2] | 0) + ',' + pr.a + ')'; ctx.fill();
        ctx.lineWidth = 1; ctx.strokeStyle = pr.edge || 'rgba(255,255,255,.14)'; ctx.stroke();
      } else if (pr.k === 'path') {
        var al0 = pr.al == null ? 1 : pr.al; ctx.beginPath(); ctx.moveTo(o.s[0].x, o.s[0].y);
        for (var m2 = 1; m2 < o.s.length; m2++) ctx.lineTo(o.s[m2].x, o.s[m2].y);
        ctx.lineWidth = (pr.w || 1.2) * clamp(o.s[0].f, 0.7, 1.3); ctx.strokeStyle = rgba(pr.col, clamp(al0 * (0.55 + 0.45 * o.s[0].f), 0, 1)); ctx.lineJoin = 'round'; ctx.stroke();
      } else if (pr.k === 'ln') {
        var al = (pr.al == null ? 1 : pr.al) * (0.55 + 0.45 * ((o.a.f + o.b.f) / 2));
        ctx.beginPath(); ctx.moveTo(o.a.x, o.a.y); ctx.lineTo(o.b.x, o.b.y);
        ctx.lineWidth = (pr.w || 1.2) * clamp((o.a.f + o.b.f) / 2, 0.7, 1.3); ctx.strokeStyle = rgba(pr.col, clamp(al, 0, 1)); ctx.stroke();
      } else if (pr.k === 'pt') {
        var q2 = o.q, rr = pr.r * q2.f * (this.k / 150) * 0.9 + 0.8, isH = false;
        if (pr.label || pr.tip) { var dd = Math.hypot(q2.x - this.mx, q2.y - this.my); if (dd < hoverD && dd < rr + 14) { hoverD = dd; hover = o; } }
        if (pr.glow) { var gs = rr * 2 * pr.glow + 6; ctx.globalAlpha = clamp(0.5 + 0.5 * q2.f, 0, 1); ctx.drawImage(glowSprite(pr.col), q2.x - gs / 2, q2.y - gs / 2, gs, gs); ctx.globalAlpha = 1; }
        ctx.beginPath(); ctx.arc(q2.x, q2.y, rr, 0, 6.2832);
        ctx.fillStyle = rgba(pr.col, 0.98); ctx.fill();
        ctx.lineWidth = 1; ctx.strokeStyle = 'rgba(255,255,255,.55)'; ctx.stroke();
      } else if (pr.k === 'txt') {
        ctx.font = '700 ' + (pr.size || 10) + 'px Inter, system-ui, sans-serif'; ctx.fillStyle = rgba(pr.col, 0.9); ctx.textAlign = 'center'; ctx.textBaseline = 'middle';
        ctx.fillText(pr.s, o.q.x, o.q.y);
      }
    }
    // labels for points (drawn on top so they stay legible)
    ctx.font = '800 9.5px Inter, system-ui, sans-serif'; ctx.textBaseline = 'middle'; ctx.textAlign = 'left';
    for (i = 0; i < list.length; i++) {
      var lo = list[i]; if (lo.p.k !== 'pt' || !lo.p.label) continue;
      var lq = lo.q, lr = lo.p.r * lq.f * (this.k / 150) * 0.9 + 0.8, active = hover === lo;
      ctx.fillStyle = active ? '#FFFFFF' : 'rgba(225,232,255,.86)';
      ctx.fillText(lo.p.label, lq.x + lr + 5, lq.y - lr * 0.4);
    }
    // HUD
    ctx.font = '600 9.5px "JetBrains Mono", ui-monospace, monospace'; ctx.textAlign = 'left'; ctx.textBaseline = 'alphabetic';
    for (i = 0; i < hud.length; i++) { var hh = hud[i]; ctx.fillStyle = rgba(hh.col, 0.9); ctx.fillText(hh.s, hh.x, hh.y === 'b' ? h - 10 : hh.y); }
    // tooltip
    if (hover && hover.p.tip) {
      var tx = hover.q.x + 12, ty = hover.q.y - 16, tw;
      ctx.font = '600 10.5px Inter, system-ui, sans-serif'; tw = ctx.measureText(hover.p.tip).width + 16;
      if (tx + tw > w - 6) tx = w - tw - 6; if (tx < 6) tx = 6; if (ty < 8) ty = hover.q.y + 14;
      ctx.fillStyle = 'rgba(8,12,34,.92)'; ctx.strokeStyle = rgba(hover.p.col, 0.7); ctx.lineWidth = 1;
      ctx.beginPath(); roundRect(ctx, tx, ty - 11, tw, 22, 7); ctx.fill(); ctx.stroke();
      ctx.fillStyle = '#F3F5FF'; ctx.textAlign = 'left'; ctx.textBaseline = 'middle'; ctx.fillText(hover.p.tip, tx + 8, ty);
      this.host.classList.add('is-hovering');
    } else this.host.classList.remove('is-hovering');
  };
  function roundRect(c, x, y, w, h, r) {
    c.moveTo(x + r, y); c.lineTo(x + w - r, y); c.quadraticCurveTo(x + w, y, x + w, y + r); c.lineTo(x + w, y + h - r);
    c.quadraticCurveTo(x + w, y + h, x + w - r, y + h); c.lineTo(x + r, y + h); c.quadraticCurveTo(x, y + h, x, y + h - r);
    c.lineTo(x, y + r); c.quadraticCurveTo(x, y, x + r, y); c.closePath();
  }

  /* ========================================================================
     2. HERO MOUNTING — turn each panel's intro header into a 3D scene header
     ======================================================================== */
  var CAPTIONS = {
    overview: ['3D CONCEPT VIEW', 'Items, attributes, models and evidence orbit one diagnostic core.'],
    project: ['3D CONCEPT VIEW', 'Versioned project snapshots stacked and tracked over time.'],
    data: ['3D CONCEPT VIEW', 'Each bar is one examinee × item response (tall = correct).'],
    attributes: ['3D CONCEPT VIEW', 'Latent attributes linked by prerequisite relations.'],
    qmatrix: ['3D CONCEPT VIEW', 'Items map to the attributes they require.'],
    validation: ['3D CONCEPT VIEW', 'A scan plane audits the specification; flagged points glow red.'],
    estimation: ['3D CONCEPT VIEW', 'EM iterations spiral into a converged estimate.'],
    evaluation: ['3D CONCEPT VIEW', 'Competing CDMs compared by relative fit.'],
    diagnostics: ['3D CONCEPT VIEW', 'Mastery profile across attributes on two occasions.'],
    comparative: ['3D CONCEPT VIEW', 'Cohort mastery surfaces before and after instruction.'],
    reports: ['3D CONCEPT VIEW', 'Report pages, figures and replication bundle.']
  };

  function activePage() {
    try { var v = window.Shiny.shinyapp.$inputValues['main_nav']; if (v) return v; } catch (e) { /* fall through */ }
    var a = doc.querySelector('#main_nav .dropdown-item.active[data-value]') || doc.querySelector('#main_nav a.nav-link.active[data-value]:not(.dropdown-toggle)');
    return a ? a.getAttribute('data-value') : null;
  }

  function buildStage(page) {
    var stage = doc.createElement('div');
    stage.className = 'p3d-stage';
    stage.setAttribute('data-scene', page);
    stage.innerHTML =
      '<canvas class="p3d-canvas" role="img" aria-label="Interactive 3D illustration: ' + (CAPTIONS[page] ? CAPTIONS[page][1] : page) + '"></canvas>' +
      '<div class="p3d-stage-tag"><span class="p3d-live"></span>' + (CAPTIONS[page] ? CAPTIONS[page][0] : '3D VIEW') + '</div>' +
      '<div class="p3d-stage-cap">' + (CAPTIONS[page] ? CAPTIONS[page][1] : '') + '</div>' +
      '<div class="p3d-stage-tools">' +
      '<button type="button" class="p3d-tool" data-act="pause" title="Pause animation" aria-pressed="false"><i class="fa fa-pause"></i></button>' +
      '<button type="button" class="p3d-tool" data-act="reset" title="Reset view"><i class="fa fa-rotate-left"></i></button>' +
      '</div>' +
      '<div class="p3d-stage-hint"><i class="fa fa-hand-pointer"></i> Drag to rotate · hover points · click to pause</div>' +
      '<i class="p3d-corner tl"></i><i class="p3d-corner tr"></i><i class="p3d-corner bl"></i><i class="p3d-corner br"></i>';
    return stage;
  }

  function mountHero() {
    var page = activePage();
    if (!page || !SCENE_FOR_PAGE[page]) return;
    var host = doc.querySelector('#active_page .page-intro') || doc.querySelector('#active_page .pcds-dashboard-heading');
    if (!host || host.getAttribute('data-p3d-hero')) return;
    host.setAttribute('data-p3d-hero', page);
    host.classList.add('p3d-hero-host');
    var stage = buildStage(page);
    host.appendChild(stage);
    var cv = stage.querySelector('canvas');
    var sc = new Scene(cv, SCENE_FOR_PAGE[page], stage);
    stage.__scene = sc;
    stage.addEventListener('click', function (e) {
      var b = e.target.closest && e.target.closest('.p3d-tool'); if (!b) return;
      if (b.getAttribute('data-act') === 'pause') sc.setPaused(!sc.paused); else sc.reset();
    });
    stage.addEventListener('pointerdown', function (e) { if (e.target.closest && e.target.closest('.p3d-tool')) e.stopPropagation(); }, true);
  }

  /* ========================================================================
     3. AMBIENT BACKGROUND  (perspective grid floor + depth particles)
     ======================================================================== */
  var bg = { cv: null, ctx: null, w: 0, h: 0, dpr: 1, px: 0, py: 0, tx: 0, ty: 0, parts: [], last: 0, slow: 0, n: 0, running: false };
  function initBackground() {
    var host = doc.querySelector('.pcds-app') || doc.body;
    if (!host || doc.getElementById('p3d-bg')) return;
    var cv = doc.createElement('canvas'); cv.id = 'p3d-bg'; cv.setAttribute('aria-hidden', 'true');
    host.insertBefore(cv, host.firstChild);
    bg.cv = cv; bg.ctx = cv.getContext('2d');
    var R = rng(77); bg.parts = [];
    for (var i = 0; i < (COARSE ? 28 : 60); i++) bg.parts.push({ x: R() * 2 - 1, y: R() * 2 - 1, z: R(), s: 0.4 + R() * 1.4, c: R() < 0.5 ? C.violet : (R() < 0.5 ? C.cyan : C.blue), ph: R() * 6.28 });
    function rs() {
      bg.dpr = Math.min(window.devicePixelRatio || 1, 1.5);
      bg.w = window.innerWidth; bg.h = window.innerHeight;
      cv.width = Math.round(bg.w * bg.dpr); cv.height = Math.round(bg.h * bg.dpr);
    }
    rs(); window.addEventListener('resize', rs);
    window.addEventListener('pointermove', function (e) { bg.tx = e.clientX / window.innerWidth - 0.5; bg.ty = e.clientY / window.innerHeight - 0.5; }, { passive: true });
    bg.running = true; requestAnimationFrame(bgFrame);
  }
  function bgFrame(now) {
    if (!bg.running) return;
    requestAnimationFrame(bgFrame);
    if (document.hidden || isOff()) return;
    var dt = now - bg.last; if (dt < 30) return; // ~30fps cap is plenty for ambience
    bg.last = now;
    // auto fallback: if the page is struggling, drop the ambience (keeps panels responsive)
    if (dt > 90) { bg.slow++; } else if (bg.slow > 0) { bg.slow -= 0.25; }
    if (bg.slow > 30) { root.classList.add('p3d-lite'); bg.running = false; if (bg.cv) bg.cv.style.display = 'none'; return; }
    var ctx = bg.ctx, w = bg.w, h = bg.h, t = now / 1000, i;
    bg.px += (bg.tx - bg.px) * 0.06; bg.py += (bg.ty - bg.py) * 0.06;
    ctx.setTransform(bg.dpr, 0, 0, bg.dpr, 0, 0); ctx.clearRect(0, 0, w, h);
    // grid floor in perspective
    var hy = h * 0.62 + bg.py * 18, vx = w * 0.5 + bg.px * 80, rows = 14, cols = 22;
    ctx.lineWidth = 1;
    for (i = 0; i < rows; i++) {
      var f = ((i + (RM ? 0 : (t * 0.35) % 1)) / rows), yy = hy + (h - hy) * f * f * 1.15;
      ctx.strokeStyle = 'rgba(120,130,255,' + (0.03 + 0.12 * f) + ')'; ctx.beginPath(); ctx.moveTo(0, yy); ctx.lineTo(w, yy); ctx.stroke();
    }
    for (i = -cols; i <= cols; i++) {
      var xb = vx + i * (w / cols) * 1.5 * 1.0;
      ctx.strokeStyle = 'rgba(120,130,255,' + (0.05 + 0.07 * (1 - Math.abs(i) / cols)) + ')'; ctx.beginPath(); ctx.moveTo(vx + i * 12, hy); ctx.lineTo(xb, h); ctx.stroke();
    }
    var hg = ctx.createLinearGradient(0, hy - 120, 0, hy + 30); hg.addColorStop(0, 'rgba(120,80,255,0)'); hg.addColorStop(1, 'rgba(120,80,255,.07)');
    ctx.fillStyle = hg; ctx.fillRect(0, hy - 120, w, 150);
    // particles
    for (i = 0; i < bg.parts.length; i++) {
      var p = bg.parts[i], z = (p.z + (RM ? 0 : t * 0.018 * p.s)) % 1, sc = 1 / (0.25 + z * 1.6);
      var x = w / 2 + (p.x + bg.px * 0.4 * (1 - z)) * w * 0.55 * sc * 0.7, y = h / 2 + (p.y * 0.8 + bg.py * 0.3 * (1 - z) + 0.04 * Math.sin(t * 0.6 + p.ph)) * h * 0.55 * sc * 0.7;
      if (x < -20 || x > w + 20 || y < -20 || y > h + 20) continue;
      var a = (1 - z) * 0.55 + 0.1, r = (0.6 + (1 - z) * 2.4) * p.s, g = r * 6;
      ctx.globalAlpha = a * 0.55; ctx.drawImage(glowSprite(p.c), x - g / 2, y - g / 2, g, g);
      ctx.globalAlpha = a; ctx.fillStyle = rgba(p.c, 1); ctx.beginPath(); ctx.arc(x, y, r * 0.55, 0, 6.2832); ctx.fill();
    }
    ctx.globalAlpha = 1;
  }

  /* ========================================================================
     4. TILT + GLARE  (delegated; only the hovered leaf card is touched)
     ======================================================================== */
  var TILT_SEL = [
    '.pcds-card', '.metric-card', '.pcds-kpi-card', '.pcds-panel', '.pcds-evidence-card',
    '.pcds-evaluation-metric-card', '.pcds-estimation-card', '.pcds-estimation-stage',
    '.pcds-estimation-flow-node', '.pcds-project-command', '.pcds-notice', '.card', '.bslib-card',
    '.pcds-learning-path-card', '.pcds-learning-model-card', '.pcds-learning-simulation-card',
    '.pcds-learning-journey-step', '.pcds-learning-sim-main', '.pcds-learning-sim-explain',
    '.pcds-learning-model-mechanism', '.pcds-learning-resource-main', '.pcds-learning-resource-note',
    '.workflow-step', '.status-chip', '.info-row-card'
  ].join(',');
  var FLAT_INSIDE = '.dataTables_wrapper, .js-plotly-plot, .plotly, .selectize-control, .shiny-plot-output, .shiny-image-output, table.dataTable, textarea, .irs';
  var cur = null, curRX = 0, curRY = 0, rafId = 0, lastEvt = null;

  function isLeaf(el) { return !el.querySelector(TILT_SEL); }
  function ensureGlare(el) {
    if (el.__p3dGlare) return el.__p3dGlare;
    var g = doc.createElement('i'); g.className = 'p3d-glare'; g.setAttribute('aria-hidden', 'true');
    el.appendChild(g); el.__p3dGlare = g; el.classList.add('p3d-tiltable');
    return g;
  }
  function clearTilt(el) {
    if (!el) return;
    el.classList.remove('p3d-hot');
    el.style.removeProperty('--p3d-rx'); el.style.removeProperty('--p3d-ry');
    el.style.removeProperty('--p3d-mx'); el.style.removeProperty('--p3d-my');
  }
  function onMove() {
    rafId = 0; var e = lastEvt; if (!e) return;
    if (isOff() || RM) return;
    var t = e.target && e.target.closest ? e.target.closest(TILT_SEL) : null;
    if (t && (t.classList.contains('p3d-stage') || t.closest('.p3d-stage'))) t = null;
    if (t && !isLeaf(t)) { // container: pick the leaf under pointer if any, else no tilt
      t = null;
    }
    if (cur && cur !== t) { clearTilt(cur); cur = null; }
    if (!t) return;
    var r = t.getBoundingClientRect();
    if (r.width < 8 || r.height < 8) return;
    var px = clamp((e.clientX - r.left) / r.width, 0, 1), py = clamp((e.clientY - r.top) / r.height, 0, 1);
    var flat = t.matches(':focus-within') || !!t.querySelector(FLAT_INSIDE);
    var maxDeg = flat ? 0 : clamp(2800 / Math.max(r.width, 1), 1.6, 9);
    if (!flat && r.height > 420) maxDeg = Math.min(maxDeg, 2.2);
    ensureGlare(t);
    t.style.setProperty('--p3d-ry', (((px - 0.5) * 2) * maxDeg).toFixed(2) + 'deg');
    t.style.setProperty('--p3d-rx', ((-(py - 0.5) * 2) * maxDeg).toFixed(2) + 'deg');
    t.style.setProperty('--p3d-mx', (px * 100).toFixed(1) + '%');
    t.style.setProperty('--p3d-my', (py * 100).toFixed(1) + '%');
    t.classList.add('p3d-hot');
    t.classList.toggle('p3d-flat', flat);
    cur = t;
  }
  function initTilt() {
    if (COARSE) return;
    doc.addEventListener('pointermove', function (e) {
      if (e.pointerType === 'touch' || e.buttons) return;
      lastEvt = e; if (!rafId) rafId = requestAnimationFrame(onMove);
    }, { passive: true });
    doc.addEventListener('pointerleave', function () { if (cur) { clearTilt(cur); cur = null; } }, true);
    doc.addEventListener('pointerdown', function (e) { // don't fight the user while they interact with a control
      if (cur && e.target.closest && e.target.closest('input,select,textarea,button,a,.selectize-control,.irs')) { cur.classList.remove('p3d-hot'); }
    }, true);
    window.addEventListener('blur', function () { if (cur) { clearTilt(cur); cur = null; } });
  }

  /* Landing-page hero (Learning Center) parallax */
  function initLearningParallax() {
    doc.addEventListener('pointermove', function (e) {
      if (isOff() || RM || COARSE) return;
      var hv = e.target.closest && e.target.closest('.pcds-learning-hero');
      var vis = doc.querySelector('.pcds-learning-hero-visual');
      if (!vis) return;
      if (!hv) { vis.style.setProperty('--p3d-rx', '0deg'); vis.style.setProperty('--p3d-ry', '0deg'); return; }
      var r = hv.getBoundingClientRect(), px = (e.clientX - r.left) / r.width - 0.5, py = (e.clientY - r.top) / r.height - 0.5;
      vis.style.setProperty('--p3d-ry', (px * 26).toFixed(1) + 'deg'); vis.style.setProperty('--p3d-rx', (-py * 20).toFixed(1) + 'deg');
    }, { passive: true });
  }

  /* ========================================================================
     5. ENTRANCE ANIMATIONS, KPI COUNT-UP, RIPPLE, NAV
     ======================================================================== */
  var epoch = 0, epochUntil = 0;
  var ENTER_SEL = TILT_SEL + ',.page-intro,.pcds-dashboard-heading,.workflow-strip,.pcds-heading-status,.pcds-learning-hero,.pcds-learning-section-heading,.pcds-learning-sim-toolbar,.pcds-estimation-flow,.pcds-dashboard-grid > *,.pcds-kpi-grid > *';
  function animateIn(nodes) {
    var list = [], i;
    for (i = 0; i < nodes.length; i++) {
      var n = nodes[i];
      if (n.nodeType !== 1 || n.__p3dIn) continue;
      if (n.matches && n.matches(ENTER_SEL)) list.push(n);
      if (n.querySelectorAll) { var inner = n.querySelectorAll(ENTER_SEL); for (var j = 0; j < inner.length; j++) list.push(inner[j]); }
    }
    var seen = [], idx = 0, now = performance.now(), page = now < epochUntil;
    for (i = 0; i < list.length; i++) {
      var el = list[i]; if (el.__p3dIn) continue; el.__p3dIn = true;
      if (el.closest && el.closest('.p3d-stage')) continue;
      if (page) {
        el.style.setProperty('--p3d-d', Math.min(idx, 16) * 55 + 'ms');
        el.classList.add('p3d-rise'); idx++;
      } else {
        el.classList.add('p3d-pop');
      }
      (function (x) { setTimeout(function () { x.classList.remove('p3d-rise', 'p3d-pop'); x.style.removeProperty('--p3d-d'); }, 1300); })(el);
    }
  }

  function countUp(el) {
    if (el.__p3dCount === el.textContent) return;
    var txt = el.textContent.trim(), m = /^(-?\d[\d,]*)(\.\d+)?(%?)$/.exec(txt);
    el.__p3dCount = txt;
    if (!m || RM || isOff() || el.children.length) return;
    var target = parseFloat(txt.replace(/,/g, '').replace('%', '')); if (!isFinite(target)) return;
    var dec = m[2] ? m[2].length - 1 : 0, suf = m[3] || '', thousands = m[1].indexOf(',') > -1;
    var t0 = performance.now(), dur = 900;
    function fmt(v) { var s = v.toFixed(dec); if (thousands) { var parts = s.split('.'); parts[0] = parts[0].replace(/\B(?=(\d{3})+(?!\d))/g, ','); s = parts.join('.'); } return s + suf; }
    (function step(now) {
      var u = clamp((now - t0) / dur, 0, 1), v = target * (1 - Math.pow(1 - u, 3));
      el.textContent = u >= 1 ? txt : fmt(v); el.__p3dCount = el.textContent;
      if (u < 1) requestAnimationFrame(step); else el.__p3dCount = txt;
    })(t0);
  }
  var COUNT_SEL = '.metric-value, .pcds-kpi-copy > strong, .pcds-evaluation-metric-card strong';
  function scanCounters(nodes) {
    for (var i = 0; i < nodes.length; i++) {
      var n = nodes[i]; if (n.nodeType !== 1) continue;
      if (n.matches && n.matches(COUNT_SEL)) countUp(n);
      if (n.querySelectorAll) { var q = n.querySelectorAll(COUNT_SEL); for (var j = 0; j < q.length; j++) countUp(q[j]); }
    }
  }

  function initRipple() {
    doc.addEventListener('pointerdown', function (e) {
      if (isOff() || RM) return;
      var b = e.target.closest && e.target.closest('.btn, .pcds-learning-btn, .p3d-tool');
      if (!b || b.disabled || b.classList.contains('disabled') || b.classList.contains('btn-close') || b.classList.contains('btn-link')) return;
      var r = b.getBoundingClientRect(), s = Math.max(r.width, r.height) * 1.6;
      var sp = doc.createElement('span'); sp.className = 'p3d-ripple';
      sp.style.width = sp.style.height = s + 'px';
      sp.style.left = (e.clientX - r.left - s / 2) + 'px'; sp.style.top = (e.clientY - r.top - s / 2) + 'px';
      b.classList.add('p3d-has-ripple'); b.appendChild(sp);
      setTimeout(function () { if (sp.parentNode) sp.parentNode.removeChild(sp); }, 700);
    }, true);
  }

  function pageSweep() {
    if (isOff() || RM) return;
    var s = doc.querySelector('.p3d-sweep');
    if (!s) { s = doc.createElement('div'); s.className = 'p3d-sweep'; s.setAttribute('aria-hidden', 'true'); doc.body.appendChild(s); }
    s.classList.remove('run'); void s.offsetWidth; s.classList.add('run');
  }

  /* 3D switch in the top bar */
  function mountToggle() {
    var bar = doc.querySelector('.topbar-right');
    if (!bar || bar.querySelector('.p3d-toggle')) return;
    var b = doc.createElement('button'); b.type = 'button'; b.className = 'p3d-toggle';
    function sync() { var on = !isOff(); b.setAttribute('aria-pressed', on ? 'true' : 'false'); b.innerHTML = '<i class="fa fa-cube"></i><span>3D ' + (on ? 'ON' : 'OFF') + '</span>'; b.title = on ? 'Turn 3D effects off (better performance)' : 'Turn 3D effects on'; }
    b.addEventListener('click', function () { root.classList.toggle('p3d-off'); safeSet('pcds3d', isOff() ? 'off' : 'on'); sync(); });
    sync(); bar.insertBefore(b, bar.firstChild);
  }

  /* ========================================================================
     6. OBSERVERS + BOOT
     ======================================================================== */
  var pending = [], flushQ = 0;
  function flush() {
    flushQ = 0; var nodes = pending; pending = [];
    mountToggle();
    mountHero();
    if (!isOff()) { animateIn(nodes); }
    scanCounters(nodes);
  }
  function queue(nodes) { for (var i = 0; i < nodes.length; i++) pending.push(nodes[i]); if (!flushQ) flushQ = requestAnimationFrame(flush); }

  function boot() {
    if (safeGet('pcds3d') === 'off') root.classList.add('p3d-off');
    root.classList.add('p3d-ready');
    initBackground(); initTilt(); initRipple(); initLearningParallax();

    var ap = doc.getElementById('active_page');
    var mo = new MutationObserver(function (muts) {
      var added = [];
      for (var i = 0; i < muts.length; i++) {
        var m = muts[i];
        if (m.target === ap && m.type === 'childList') { epochUntil = performance.now() + 700; epoch++; pageSweep(); }
        for (var j = 0; j < m.addedNodes.length; j++) {
          var n = m.addedNodes[j];
          if (n.nodeType === 1 && !(n.classList && (n.classList.contains('p3d-glare') || n.classList.contains('p3d-ripple') || n.classList.contains('p3d-stage')))) added.push(n);
        }
      }
      if (added.length) queue(added);
    });
    mo.observe(doc.body, { childList: true, subtree: true });

    // text updates (Shiny re-renders values in place) → count-up
    var mo2 = new MutationObserver(function (muts) {
      var els = [];
      for (var i = 0; i < muts.length; i++) { var t = muts[i].target, p = t.nodeType === 3 ? t.parentNode : t; if (p && p.nodeType === 1) els.push(p); }
      if (els.length) scanCounters(els);
    });
    mo2.observe(doc.body, { characterData: true, subtree: true });

    epochUntil = performance.now() + 900;
    queue([doc.body]);
    // Shiny emits this once outputs are bound — make sure the first page also gets its scene
    if (window.jQuery) { window.jQuery(doc).on('shiny:connected shiny:idle', function () { queue([doc.body]); }); }
    // nav click = page change; make the transition feel immediate
    doc.addEventListener('click', function (e) { var a = e.target.closest && e.target.closest('#main_nav a[data-value]'); if (a) { epochUntil = performance.now() + 900; } }, true);
  }

  if (doc.readyState === 'loading') doc.addEventListener('DOMContentLoaded', boot); else boot();
})();
