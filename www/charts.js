// Custom echarts renderers for the infographic charts (wired from R as htmlwidgets::JS("bigal.xxx(...)")).
window.bigal = {
  // Violin drawn as stacked trapezoids: item = [group, y0, y1, halfWidth0, halfWidth1] (half widths in category units)
  violin: function (colors) {
    return function (params, api) {
      var k = api.value(0), bw = api.size([1, 0])[0];
      var a = api.coord([k, api.value(1)]), b = api.coord([k, api.value(2)]);
      var w0 = api.value(3) * bw, w1 = api.value(4) * bw;
      return { type: 'polygon', silent: false,
        shape: { points: [[a[0] - w0, a[1]], [b[0] - w1, b[1]], [b[0] + w1, b[1]], [a[0] + w0, a[1]]] },
        style: { fill: colors[k % colors.length], opacity: 0.38, stroke: colors[k % colors.length], lineWidth: 0.4 } };
    };
  },
  // Grey silhouette behind a group: item = [group, lo, hi, iconIndex].
  // fit = true: fitted inside the band between lo and hi; fit = false: height is exactly lo..hi (size proportional to value).
  silhouette: function (imgs, aspect, fit) {
    return function (params, api) {
      var k = api.value(0), i = api.value(3), ar = aspect[i] || 1;
      var lo = api.coord([k, api.value(1)]), hi = api.coord([k, api.value(2)]);
      var span = Math.abs(lo[1] - hi[1]), top = Math.min(lo[1], hi[1]), bw = api.size([1, 0])[0], w, hh;
      if (fit) { var h = Math.max(24, span); w = Math.min(bw * 0.95, h * ar); hh = w / ar; top = top + (span - hh) / 2; }
      else { hh = span; w = span * ar; }
      return { type: 'image', silent: true,
        style: { image: imgs[i], x: lo[0] - w / 2, y: top, width: w, height: hh, opacity: fit ? 0.13 : 0.16 } };
    };
  },
  // Line segment in data coordinates (dendrograms): item = [x1, y1, x2, y2]
  segment: function (color) {
    return function (params, api) {
      var a = api.coord([api.value(0), api.value(1)]), b = api.coord([api.value(2), api.value(3)]);
      return { type: 'line', silent: true, shape: { x1: a[0], y1: a[1], x2: b[0], y2: b[1] }, style: { stroke: color, lineWidth: 1.5 } };
    };
  },
  // Pictogram: repeated icons, one per `unit`, the last one clipped to the fraction.
  // item = [category, value, unit, background]; cfg = {icon, aspect, horizontal, offset (band fraction), size, bg}
  pictogram: function (cfg) {
    return function (params, api) {
      var cat = api.value(0), v = api.value(1), unit = api.value(2), bgv = api.value(3), ch = [];
      var H = cfg.horizontal, band = H ? api.size([0, 1])[1] : api.size([1, 0])[0];
      var base = H ? api.coord([0, cat]) : api.coord([cat, 0]);
      var cell = H ? api.size([unit, 0])[0] : api.size([0, unit])[1];
      var s = Math.min(cfg.size || 22, band * 0.72, cell * 0.95), w = s * (cfg.aspect || 1);
      var off = (cfg.offset || 0) * band;
      if (bgv > 0) {
        var L = H ? api.size([bgv, 0])[0] : api.size([0, bgv])[1];
        ch.push(H ? { type: 'rect', shape: { x: base[0], y: base[1] - s * 0.62 + off, width: L, height: s * 1.24, r: s * 0.62 }, style: { fill: cfg.bg || '#EFE6CF' } }
                  : { type: 'rect', shape: { x: base[0] - w * 0.62 + off, y: base[1] - L, width: w * 1.24, height: L, r: w * 0.62 }, style: { fill: cfg.bg || '#EFE6CF' } });
      }
      var n = Math.ceil(v / unit - 1e-9);
      for (var i = 0; i < n; i++) {
        var frac = Math.min(1, v / unit - i);
        var cx = H ? base[0] + (i + 0.5) * cell : base[0] + off, cy = H ? base[1] + off : base[1] - (i + 0.5) * cell;
        var img = { type: 'image', style: { image: cfg.icon, x: cx - w / 2, y: cy - s / 2, width: w, height: s } };
        if (frac < 1) img.clipPath = H ? { type: 'rect', shape: { x: cx - w / 2, y: cy - s / 2, width: w * frac, height: s } }
                                      : { type: 'rect', shape: { x: cx - w / 2, y: cy + s / 2 - s * frac, width: w, height: s * frac } };
        ch.push(img);
      }
      return { type: 'group', children: ch };
    };
  },
  // Circle pack in a unit box: item = [x, y, r, kind, index]; kind 0 = bubble (colour index), 1 = cluster outline, 2 = cluster badge (icon + label)
  pack: function (cfg) {
    return function (params, api) {
      var W = api.getWidth(), H = api.getHeight(), s = Math.min(W, H - 20) / 2 * 0.92, cx = W / 2, cy = (H - 20) / 2 + 8;
      var x = cx + api.value(0) * s, y = cy + api.value(1) * s, r = api.value(2) * s, kind = api.value(3), i = api.value(4);
      if (kind === 0) return { type: 'circle', shape: { cx: x, cy: y, r: Math.max(r, 1.5) },
        style: { fill: cfg.colors[i], stroke: '#FBF8F0', lineWidth: 1.2 } };
      if (kind === 1) return { type: 'circle', silent: true, shape: { cx: x, cy: y, r: r },
        style: { fill: 'rgba(30,77,43,0.045)', stroke: '#A9BCA3', lineWidth: 1, lineDash: [4, 3] } };
      var b = Math.max(11, Math.min(18, r * 0.3));
      return { type: 'group', children: [
        { type: 'circle', shape: { cx: x, cy: y - r, r: b }, style: { fill: '#FBF8F0', stroke: '#8FA88A', lineWidth: 1 } },
        { type: 'image', style: { image: cfg.icons[i], x: x - b * 0.62, y: y - r - b * 0.62, width: b * 1.24, height: b * 1.24 } },
        { type: 'text', style: { text: cfg.labels[i], x: x, y: y - r + b + 2, align: 'center', verticalAlign: 'top',
          fill: '#1F2A22', font: '600 11px Inter, sans-serif', backgroundColor: 'rgba(251,248,240,0.9)', padding: [1, 5], borderRadius: 4 } }
      ] };
    };
  }
};

// Taxonomic tree tooltip: circular medallion, name, then records (monitoring) or species count (butterfly inventory)
bigal.treeTip = function (lab) {
  return function (p) {
    var d = p.data || {}, h = d.img ? '<img class="bf-thumb tree-img" src="' + d.img + '" alt="">' : '';
    h += '<b>' + p.name + '</b>';
    if (d.inv) h += '<br>' + (d.n ? d.n + ' ' + lab.sp + ' · ' : '') + lab.inv;
    else if (p.value != null && !isNaN(p.value)) h += '<br>' + p.value + ' ' + lab.reg;
    if (d.genus_photo) h += '<br><small>' + lab.genus + '</small>';
    return h;
  };
};
// Taxonomic tree: clicking a branch redraws the tree from that branch; a breadcrumb over the chart goes back up.
// Each render (filters changed) starts again from the full tree.
bigal.treeReset = function (el) {
  el.__tz = null;
  var c = el.parentNode.querySelector('.tree-crumbs'); if (c) c.remove();
};
bigal.treeZoom = function (chart, p) {
  var el = chart.getDom(), z = el.__tz || (el.__tz = { stack: [chart.getOption().series[0].data[0]] });
  // treeAncestors: from echarts' virtual root down to the clicked node; keep the part below the node shown as root
  var names = p.treeAncestors.map(function (a) { return a.name; }), node = z.stack[z.stack.length - 1];
  names.slice(names.indexOf(node.name) + 1).forEach(function (n) {
    node = (node.children || []).filter(function (c) { return c.name === n; })[0] || node;
    if (z.stack.indexOf(node) < 0) z.stack.push(node);
  });
  bigal.treeShow(chart, el);
};
bigal.treeShow = function (chart, el) {
  var z = el.__tz, root = z.stack[z.stack.length - 1];
  chart.setOption({ series: [{ data: [root] }] });
  var bar = el.parentNode.querySelector('.tree-crumbs');
  if (!bar) { bar = document.createElement('div'); bar.className = 'tree-crumbs'; el.parentNode.style.position = 'relative'; el.parentNode.appendChild(bar); }
  bar.innerHTML = '';
  if (z.stack.length < 2) { bar.remove(); return; }
  z.stack.forEach(function (n, i) {
    if (i) bar.appendChild(document.createTextNode(' › '));
    var b = document.createElement(i < z.stack.length - 1 ? 'button' : 'b');
    b.textContent = n.name;
    if (b.tagName === 'BUTTON') { b.type = 'button'; b.onclick = function () { z.stack = z.stack.slice(0, i + 1); bigal.treeShow(chart, el); }; }
    bar.appendChild(b);
  });
};
// Clicking a legend name shows only that series; clicking it again shows them all
bigal.legendIsolate = function (el) {
  var c = echarts.getInstanceByDom(el); if (!c) return;
  c.__solo = null;
  c.off('legendselectchanged');
  c.on('legendselectchanged', function (p) {
    var names = Object.keys(p.selected), again = c.__solo === p.name;
    names.forEach(function (n) { c.dispatchAction({ type: again || n === p.name ? 'legendSelect' : 'legendUnSelect', name: n }); });
    c.__solo = again ? null : p.name;
  });
};
// Species discovery: circular medallions beside the curve, each with a connector to its point (HTML over the chart, so photos crop
// without distortion). Moving the mouse near any other point shows that species the same way, with a name label.
bigal.discovery = function (el, d) {
  var c = echarts.getInstanceByDom(el); if (!c) return;
  var box = el.querySelector('.disc-layer');
  if (!box) { box = document.createElement('div'); box.className = 'disc-layer'; el.appendChild(box); }
  var R = 21, placed = [], hover = -1;
  var at = function (i) { return c.convertToPixel({ seriesIndex: 0 }, [d.ms[i], d.cum[i]]); };
  // First free spot, off the curve and inside the plot, so medallions never cover each other or the axis labels
  function spot(p, prefer) {
    var W = el.clientWidth, H = el.clientHeight, opts = [];
    [66, 104, 145, 190].forEach(function (dist) { [prefer, -prefer].forEach(function (s) {
      opts.push([p[0] + s * 0.62 * dist, p[1] + s * 0.78 * dist]);
    }); });
    var inside = opts.filter(function (o) { return o[0] > 50 + R && o[0] < W - 24 - R && o[1] > R + 4 && o[1] < H - 34 - R; });
    var free = inside.filter(function (o) { return placed.every(function (q) { return Math.hypot(q[0] - o[0], q[1] - o[1]) > 2 * R + 6; }); });
    return free[0] || null;
  }
  function line(p, x, y) {
    return '<svg class="disc-line"><line x1="' + p[0] + '" y1="' + p[1] + '" x2="' + x + '" y2="' + y + '"/><circle cx="' + p[0] + '" cy="' + p[1] + '" r="3.5"/></svg>';
  }
  function med(i, x, y) {
    return '<img class="bf-thumb disc-med" src="' + d.img[i] + '" alt="" style="left:' + (x - R) + 'px;top:' + (y - R) + 'px;width:' + (2 * R) + 'px;height:' + (2 * R) + 'px">';
  }
  function fixed(i, side) {
    var p = at(i); if (!p || !d.img[i]) return '';
    var s = spot(p, side); if (!s) return '';
    placed.push(s);
    return line(p, s[0], s[1]) + med(i, s[0], s[1]);
  }
  // The hovered species always shows, even over other medallions, on the side with more room. Species without a photo get the label only.
  function hovered(i) {
    var p = at(i); if (!p) return '';
    var W = el.clientWidth, H = el.clientHeight, s = p[0] > W / 2 ? -1 : 1, up = p[1] > H / 2 ? -1 : 1;
    var x = Math.min(Math.max(p[0] + s * 70, 50 + R), W - 24 - R), y = Math.min(Math.max(p[1] + up * 70, R + 4), H - 34 - R);
    var lx = s > 0 ? 'left:' + (x + R + 6) + 'px' : 'right:' + (W - x + R + 6) + 'px';
    return '<div class="disc-hover">' + line(p, x, y) + (d.img[i] ? med(i, x, y) : '') +
      '<div class="disc-label" style="' + lx + ';top:' + (y - 22) + 'px"><b>' + d.name[i] + '</b><br>' + d.when[i] + ' · ' + d.src[i] + ' · #' + d.cum[i] + '</div></div>';
  }
  function draw() {
    placed = [];
    box.innerHTML = d.shown.map(function (i, k) { return fixed(i, k % 2 ? 1 : -1); }).join('') + (hover >= 0 ? hovered(hover) : '');
  }
  // nearest point within reach: a 7 px dot on a step curve is too small a target to rely on echarts' own hover
  var zr = c.getZr();
  zr.off('mousemove'); zr.off('globalout');
  zr.on('mousemove', function (e) {
    var best = -1, dist = 40;
    d.ms.forEach(function (_, i) { var p = at(i); var m = p && Math.hypot(p[0] - e.offsetX, p[1] - e.offsetY); if (p && m < dist) { dist = m; best = i; } });
    if (best !== hover) { hover = best; draw(); }
  });
  zr.on('globalout', function () { if (hover >= 0) { hover = -1; draw(); } });
  c.off('finished'); c.on('finished', draw);
  draw();
};
