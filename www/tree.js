// Overview taxonomic tree: a radial tree drawn from one flat table (message 'tree'). It opens as many ranks as stay readable for the
// space it has, down to species with their photo; clicking a branch enters it, the centre and the path go back up.
(() => {
  const RANKS = ['class', 'order', 'family', 'genus'], THREAT = ['VU', 'EN', 'CR'], MIN_GAP = 9.3;  // px between two outer labels
  const esc = bigal.esc, box = () => document.getElementById('c_tree');
  let data = null, root = null, focus = null, nodes = [], drawn = '', watching = false;

  function build(m) {
    const top = { name: 'RioBigal', rank: -1, kids: [], by: {} };
    m.name.forEach((name, i) => {
      let at = top;
      RANKS.forEach((k, rank) => {
        const key = m[k].l[m[k].i[i] - 1];
        if (!at.by[key]) { at.by[key] = { name: rank ? key : m.cls[key].label, key, rank, up: at, kids: [], by: {} }; at.kids.push(at.by[key]); }
        at = at.by[key];
      });
      at.kids.push({ name, key: m.key[i], rank: 4, up: at, sp: m.sp[i], n: m.n[i], ec: m.ec[i], img: m.img[i], genusPhoto: !m.own[i], credit: m.credit[i] });
    });
    (function sum(x) {
      if (x.rank === 4) { x.thr = THREAT.includes(x.ec) ? 1 : 0; return; }
      x.kids.forEach(sum);
      const add = k => x.kids.reduce((s, c) => s + (c[k] || 0), 0);
      x.sp = add('sp'); x.n = add('n'); x.thr = add('thr');
      x.ec = THREAT[Math.max(...x.kids.map(c => THREAT.indexOf(c.ec)))];  // most severe category inside
      if (x.rank >= 0) x.kids.sort((a, b) => b.sp - a.sp || b.n - a.n);
      const pic = x.kids.find(c => c.img && !c.img.startsWith('https:')) || x.kids.find(c => c.img);  // a bundled photo first
      if (pic) { x.img = pic.img; x.credit = pic.credit; }
    })(top);
    return top;
  }
  const outer = (x, depth) => !depth || !x.kids ? [x] : x.kids.flatMap(c => outer(c, depth - 1));
  const weight = x => 1 + .25 * Math.sqrt(Math.max(x.sp, 1));
  const cls = x => { while (x.rank > 0) x = x.up; return x; };
  const color = x => x.rank < 0 ? '#12301B' : data.cls[cls(x).key].col;
  const pt = (a, r) => (r * Math.cos(a)).toFixed(1) + ' ' + (r * Math.sin(a)).toFixed(1);
  const count = x => `${x.sp.toLocaleString('fr')} ${x.sp === 1 ? data.labels.sp1 : data.labels.sp}`;

  // crossorigin: without it the browser caches a copy of a linked photo that the image and PDF exports may not read
  // photo cropped to a disc; without one (or if it can't load) the coloured disc stays
  const disc = (x, r, ring, w) => `<circle r="${r}" fill="${color(x)}" stroke="${ring}" stroke-width="${w}"/>` + (x.img && r >= 8 ?
    `<image crossorigin="anonymous" href="${esc(bigal.thumb(x.img, r * 2))}" x="${-r}" y="${-r}" width="${2 * r}" height="${2 * r}" preserveAspectRatio="xMidYMid slice" style="clip-path:circle(${r - w / 2}px)" onerror="this.remove()"/>` : '');
  function label(x, a, off, size, text) {
    const flip = Math.cos(a) < -1e-6, deg = a * 180 / Math.PI + (flip ? 180 : 0);
    return `<text transform="rotate(${deg.toFixed(1)})" x="${flip ? -off : off}" dy=".34em" text-anchor="${flip ? 'end' : 'start'}" font-size="${size}" class="${x.rank >= 3 ? 'it' : ''}${x.rank < 2 ? ' strong' : ''}">${text}</text>`;
  }

  function draw() {
    const el = box(); if (!el || !root || !el.offsetWidth) return;
    const W = el.clientWidth, H = el.clientHeight, S = Math.min(W, H), core = Math.max(26, S * .05);
    drawn = W + 'x' + H; nodes = [];
    if (!root.kids.length) { el.innerHTML = `<p class="tree-empty">${esc(data.labels.none)}</p>`; return crumbs(); }
    // deepest level whose outer labels keep their distance
    let depth = 1, leaves, unit, R;
    const GAP = focus === root ? 3 : 1;  // the classes stand apart, so their names don't touch
    const fit = k => {
      const out = outer(focus, k), long = Math.min(26, Math.max(...out.map(x => x.name.length + (x.rank < 4 ? 4 : 0))));
      const r = S / 2 - Math.min(S * .27, long * 5.3 + 24), gaps = focus.kids.length > 1 ? focus.kids.length * GAP : 0;
      return { out, r, u: 2 * Math.PI / (out.reduce((s, x) => s + weight(x), 0) + gaps) };
    };
    for (let k = 1; k <= 4 - focus.rank; k++) {
      const f = fit(k);
      if (k > 1 && f.u * f.r * 1.25 < MIN_GAP) break;
      depth = k; leaves = f.out; unit = f.u; R = f.r;
    }
    const last = new Set(leaves), most = Math.sqrt(Math.max(...leaves.map(x => x.sp), 1));
    let a = -Math.PI / 2; const links = [], marks = [], texts = [], anglesOf = new Map();
    const RING = { 2: [0, .6, 1], 3: [0, .3, .55, 1], 4: [0, .25, .45, .68, 1] }[depth];  // more room before the outer ring, for the names there
    const radius = lev => core + (R - core) * (RING ? RING[lev] : lev / depth);
    (function place(x, lev) {
      const id = nodes.push(x) - 1, c = color(x); x.id = id;
      let ang;
      if (last.has(x)) { const w = weight(x) * unit; ang = a + w / 2; a += w; }
      else {
        const first = a; x.kids.forEach(k => { place(k, lev + 1); if (!lev && focus.kids.length > 1) a += unit * GAP; });
        ang = lev === 0 ? 0 : (first + a) / 2;
      }
      anglesOf.set(x, ang);
      if (!lev) return;
      const r = radius(lev), pos = `translate(${pt(ang, r)})`, ring = x.thr ? data.ec_col[x.ec] : '#FBF8F0', hit = x.kids || x.key ? ' go' : '';
      const open = tag => `<g class="tn${hit}" data-id="${id}" transform="${pos}"${tag}>`;
      const aria = x.kids ? ` tabindex="0" role="button" aria-label="${esc(x.name)}, ${count(x)}"` : '';
      const name = x.name.length > 26 ? x.name.slice(0, 25) + '…' : x.name;
      if (last.has(x)) {
        const room = weight(x) * unit * R / 2;
        const s = x.rank === 4 ? Math.max(3.5, Math.min(26, room - 1)) : Math.max(3, Math.min(30, room + 2, 4 + (Math.min(26, room * 1.1)) * Math.sqrt(x.sp) / most));
        marks.push(open(aria) + disc(x, +s.toFixed(1), ring, x.thr ? 2.5 : 1) + label(x, ang, s + 5, x.rank === 4 && room > 9 ? 11 : 10, esc(name) + (x.kids ? `<tspan class="num" dx="4">${x.sp}</tspan>` : '')) + '</g>');
      } else if (x.rank === 0) {
        const q = S < 600 ? 13 : 17;
        marks.push(open(aria) + `<circle r="${q}" fill="${c}" stroke="#FBF8F0" stroke-width="2"/><image href="${data.cls[x.key].icon}" x="${-q / 2}" y="${-q / 2}" width="${q}" height="${q}"/><text y="${q + 12}" text-anchor="middle" font-size="12" class="strong">${esc(x.name)}<tspan class="num" dx="4">${x.sp}</tspan></text></g>`);
      } else {
        const s = 3 + 5 * Math.sqrt(x.sp / Math.max(focus.sp, 1));
        // named only if the name ends before the next ring, and not for a single child (its own name says enough); the tooltip always has it
        const named = x.kids.length > 1 && s + 4 + x.name.length * 5.4 < radius(lev + 1) - radius(lev);
        marks.push(open(aria) + `<circle r="${s.toFixed(1)}" fill="${c}" stroke="#FBF8F0"/>` + (named ? label(x, ang, s + 4, 10, esc(name)) : '') + '</g>');
      }
    })(focus, 0);
    nodes.forEach(x => {
      if (x === focus) return;
      const p = x.up, lev = x.rank - focus.rank, r1 = radius(lev), r0 = p === focus ? core : radius(lev - 1), a1 = anglesOf.get(x), a0 = p === focus ? a1 : anglesOf.get(p), m = (r0 + r1) / 2;
      links.push(`<path data-id="${x.id}" d="M${pt(a0, r0)}C${pt(a0, m)} ${pt(a1, m)} ${pt(a1, r1)}" stroke="${color(x)}" stroke-width="${(1 + 9 * Math.sqrt(x.sp / Math.max(focus.sp, 1))).toFixed(1)}"/>`);
    });
    const up = focus !== root;
    el.innerHTML = `<svg viewBox="${-W / 2} ${-H / 2} ${W} ${H}" width="${W}" height="${H}" role="group" aria-label="${esc(data.labels.title)}"><g class="tl">${links.join('')}</g>${marks.join('')}` +
      `<g class="tc${up ? ' go' : ''}"${up ? ` tabindex="0" role="button" aria-label="${esc(data.labels.back)}"` : ''}><circle r="${core}" fill="${color(focus)}"/><text text-anchor="middle" y="${up ? -2 : 3}" font-size="${core * .55}">${focus.sp.toLocaleString('fr')}</text>` +
      `<text text-anchor="middle" y="${core * .42}" font-size="${core * .27}">${data.labels.sp}</text>${up ? `<text text-anchor="middle" y="${core * .8}" font-size="${core * .36}">↑</text>` : ''}</g></svg>`;
    crumbs();
  }
  function crumbs() {
    const path = []; for (let x = focus; x; x = x.up) path.unshift(x);
    let bar = box().parentNode.querySelector('.tree-crumbs');
    if (path.length < 2) { if (bar) bar.remove(); return; }
    if (!bar) { bar = document.createElement('div'); bar.className = 'tree-crumbs'; box().parentNode.style.position = 'relative'; box().parentNode.appendChild(bar); }
    bar.innerHTML = path.map((x, i) => i < path.length - 1 ? `<button type="button" data-up="${path.length - 1 - i}">${esc(x.name)}</button>` : `<b>${esc(x.name)}</b>`).join(' › ');
  }
  function enter(x) {
    bigal.hideTip();
    if (x.rank === 4) return Shiny.setInputValue('sunburst_click', x.key, { priority: 'event' });
    while (x.kids.length === 1 && x.kids[0].kids) x = x.kids[0];  // Insects › Lepidoptera: no step with a single choice
    focus = x; draw();
  }
  function back() { let x = focus.up; while (x.up && x.kids.length === 1) x = x.up; focus = x; draw(); }

  $(document)
    .on('shiny:connected', () => Shiny.addCustomMessageHandler('tree', m => {
      data = m; root = focus = build(m); draw();
      if (!watching) {  // hidden page or full screen: redraw when the size changes
        new ResizeObserver(() => requestAnimationFrame(() => { const el = box(); if (el.offsetWidth && drawn !== el.clientWidth + 'x' + el.clientHeight) draw(); })).observe(box());
        watching = true;
      }
    }))
    .on('click', '#c_tree .tn', function () { enter(nodes[this.dataset.id]); })
    .on('click', '#c_tree .tc.go', back)
    .on('keydown', '#c_tree [role=button]', function (e) { if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); $(this).trigger('click'); } })
    .on('click', '.tree-crumbs button', function () { let x = focus; for (let i = +this.dataset.up; i--;) x = x.up; focus = x; draw(); })
    .on('mouseenter', '#c_tree .tn', function () {  // light up the branch: ancestors and everything inside
      const x = nodes[this.dataset.id], on = new Set(), svg = box().firstChild;
      for (let p = x; p && p !== focus; p = p.up) on.add(p.id);
      nodes.forEach(n => { for (let p = n; p && p !== focus; p = p.up) if (p === x) { on.add(n.id); break; } });
      svg.classList.add('dim'); svg.querySelectorAll('[data-id]').forEach(g => g.classList.toggle('on', on.has(+g.dataset.id)));
    })
    .on('mousemove', '#c_tree .tn', function (e) {
      const x = nodes[this.dataset.id], L = data.labels;
      bigal.showTip(e, (x.img ? `<img class="bf-thumb tree-img" crossorigin="anonymous" src="${esc(x.img)}" alt="" onerror="this.remove()">` : '') + `<b class="${x.rank >= 3 ? 'it' : ''}">${esc(x.name)}</b>` +
        (x.rank === 4 ? '' : `<br>${count(x)}`) + (x.n ? `<br>${x.n.toLocaleString('fr')} ${L.rec}` : `<br>${L.inv}`) +
        (x.thr ? `<br><span class="tree-ec" style="background:${data.ec_col[x.ec]}"></span>${x.rank === 4 ? x.ec : x.thr} · ${L.thr}` : '') +
        (x.credit ? `<br><small>${x.genusPhoto ? L.genus + ' · ' : ''}${esc(x.credit)} · iNaturalist</small>` : ''));
    })
    .on('mouseleave', '#c_tree .tn', () => { box().firstChild.classList.remove('dim'); bigal.hideTip(); })
    .on('click', '#tree_png', async () => {
      const a = document.createElement('a'); a.download = 'RioBigal_tree.png';
      a.href = await htmlToImage.toPng(box(), { pixelRatio: 2, backgroundColor: '#FBF8F0', fontEmbedCSS: await fontCSS() }); a.click();
    });
})();
