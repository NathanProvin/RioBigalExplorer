// Checklist pages: photo treemap with drill-down (butterflies 'bf', birds 'bd') and the observed / unseen species grid (butterflies only).
// Data comes from the message named like the prefix.
['bf', 'bd'].forEach(pre => {
  const TREE = pre + '_treemap', CRUMBS = pre + '_crumbs';
  let data = null, path = [], sel = { fam: null, sub: null }, grid = [], watching = false, drawn = '';
  const { esc, showTip, hideTip } = bigal;
  const byId = id => document.getElementById(id);
  const level = () => path.length ? path[path.length - 1].kids : data.tree;

  // Squarified treemap: items need v; returns [{item, x, y, w, h}] filling the box
  function squarify(items, x, y, w, h) {
    const total = items.reduce((s, i) => s + i.v, 0), out = [];
    if (!total || w <= 0 || h <= 0) return out;
    const k = w * h / total, rest = items.map(i => ({ item: i, a: i.v * k }));
    const worst = (row, side) => {
      const s = row.reduce((t, r) => t + r.a, 0), hi = Math.max(...row.map(r => r.a)), lo = Math.min(...row.map(r => r.a));
      return Math.max(side * side * hi / (s * s), s * s / (side * side * lo));
    };
    while (rest.length) {
      const side = Math.min(w, h), row = [rest[0]]; let n = 1;
      while (n < rest.length && worst([...row, rest[n]], side) <= worst(row, side)) row.push(rest[n++]);
      rest.splice(0, n);
      const thick = row.reduce((t, r) => t + r.a, 0) / side; let pos = 0;
      row.forEach(r => {
        const len = r.a / thick;
        out.push(w >= h ? { item: r.item, x, y: y + pos, w: thick, h: len } : { item: r.item, x: x + pos, y, w: len, h: thick });
        pos += len;
      });
      if (w >= h) { x += thick; w -= thick; } else { y += thick; h -= thick; }
    }
    return out;
  }

  const count = n => n.rank <= 3 ? `${n.n} ${n.n === 1 ? data.labels.sp1 : data.labels.sp}` : n.n ? `${n.n} ${data.labels.ssp}` : '';
  const box = r => `left:${r.x}px;top:${r.y}px;width:${Math.max(r.w - 2, 0)}px;height:${Math.max(r.h - 2, 0)}px;`;
  function tile(r, col, ref) {
    const n = r.item, big = r.w > 74 && r.h > 34, d = Math.floor(Math.min(r.w - 12, r.h - (big ? 40 : 8), 170));
    const name = n.other ? `+${n.other}` : esc(n.name);
    const photo = n.img && d >= 18 ? `<img class="bf-thumb" crossorigin="anonymous" src="${esc(bigal.thumb(n.img, d))}" alt="" onerror="this.remove()" style="width:${d}px;height:${d}px;border-color:${col}">` : '';
    return `<div class="bf-tile${n.kids || n.other ? ' drill' : ''}" data-ref="${ref}" style="${box(r)}background-color:${col}70">${photo}` +
      (big ? `<span class="bf-lab${n.rank >= 3 ? ' it' : ''}">${name}<small>${n.other ? '' : count(n)}</small></span>` : '') + '</div>';
  }
  function drawTree() {
    const el = byId(TREE); if (!el || !data || !el.offsetWidth) return;
    drawn = el.clientWidth + 'x' + el.clientHeight;
    const refs = [], add = n => { refs.push(n); return refs.length - 1; };
    let html = '';
    squarify(level(), 0, 0, el.clientWidth, el.clientHeight).forEach(r => {
      const n = r.item, col = path.length ? path[0].col : n.col;
      // family or subfamily: header + its largest children, the rest folds into a "+N" tile. Genera stay flat so their photos show.
      if (n.kids && n.rank < 3 && r.w > 90 && r.h > 70) {
        const left = n.kids.slice(12);
        const shown = left.length ? [...n.kids.slice(0, 12), { v: left.reduce((s, k) => s + k.v, 0), other: left.length, target: n }] : n.kids;
        html += `<div class="bf-group" style="${box(r)}"><div class="bf-ghead drill" data-ref="${add(n)}" style="background:${col}"><b class="${n.rank >= 3 ? 'it' : ''}">${esc(n.name)}</b> ${count(n)}</div><div class="bf-gbody">`;
        squarify(shown, 0, 0, r.w - 2, r.h - 24).forEach(c => { html += tile(c, col, add(c.item.other ? c.item.target : c.item)); });
        html += '</div></div>';
      } else html += tile(r, col, add(n));
    });
    el.innerHTML = html; el._refs = refs;
    byId(CRUMBS).innerHTML = [`<button data-depth="0">${esc(data.labels.all)}</button>`,
      ...path.map((p, i) => `<button class="${p.rank >= 3 ? 'it' : ''}" data-depth="${i + 1}">${esc(p.name)}</button>`)].join('<span>›</span>');
  }
  function drawGrid() {
    const el = byId('bf_grid'); if (!el || !data || !data.grid) return;
    let chips = data.grid.map(f => `<button class="bf-chip${sel.fam === f.name ? ' on' : ''}" data-fam="${esc(f.name)}"><i style="background:${f.col}"></i>${esc(f.name)}</button>`).join('');
    const fam = data.grid.find(f => f.name === sel.fam);
    if (fam) chips += '<div class="bf-chips2">' + fam.subs.map(s => `<button class="bf-chip${sel.sub === s.name ? ' on' : ''}" data-sub="${esc(s.name)}"><i style="background:${s.col}"></i>${esc(s.name)}</button>`).join('') + '</div>';
    byId('bf_chips').innerHTML = chips;
    grid = []; let html = '';
    data.grid.filter(f => !sel.fam || f.name === sel.fam).forEach(f => {
      const subs = f.subs.filter(s => !sel.sub || s.name === sel.sub);
      html += `<div class="bf-gfam"><h6 style="color:${f.col}">${esc(f.name)}</h6><div class="bf-blocks${sel.fam ? ' big' : ''}">`;
      subs.forEach(s => {
        const names = s.sp.split('|'), cols = Math.max(5, Math.ceil(Math.sqrt(names.length * 1.6)));  // a compact rectangle per subfamily
        html += `<div class="bf-block"><small title="${esc(s.name)}">${esc(s.name)}</small><div class="bf-squares" style="grid-template-columns:repeat(${cols},var(--sq))">`;
        names.forEach((name, i) => {
          grid.push({ name, sub: s.name, fam: f.name, seen: s.obs[i] === '1' });
          html += `<i data-i="${grid.length - 1}" style="background:${s.col}"${s.obs[i] === '1' ? '' : ' class="off"'}></i>`;
        });
        html += '</div></div>';
      });
      html += '</div></div>';
    });
    el.innerHTML = html;
  }

  $(document).on('shiny:connected', () => Shiny.addCustomMessageHandler(pre, m => {
    data = m; path = []; drawTree(); drawGrid();
    if (!watching) {  // the tab can be hidden (zero width) when data arrives. Same size = no redraw: rebuilding the tiles restarts their image loads
      const el = byId(TREE);
      new ResizeObserver(() => requestAnimationFrame(() => { if (drawn !== el.clientWidth + 'x' + el.clientHeight) drawTree(); })).observe(el);
      watching = true;
    }
  }));
  $(document)
    .on('click', `#${TREE} .drill`, function () {
      const n = byId(TREE)._refs[+this.dataset.ref]; hideTip();
      if (!level().includes(n)) path.push(level().find(k => k.kids && k.kids.includes(n)));  // tile inside a group: enter the group too
      path.push(n); drawTree();
    })
    .on('click', `#${CRUMBS} button`, function () { path = path.slice(0, +this.dataset.depth); drawTree(); })
    .on('mousemove', `#${TREE} [data-ref]`, function (e) {
      const n = byId(TREE)._refs[+this.dataset.ref], c = count(n);
      showTip(e, `<b class="${n.rank >= 3 ? 'it' : ''}">${esc(n.name)}</b>${c ? '<br>' + c : ''}${n.credit ? `<br><small>${esc(n.credit)} · iNaturalist</small>` : ''}`);
    })
    .on('mouseleave', `#${TREE}`, hideTip);
  if (pre === 'bd') $(document)  // abundance: one bird per species
    .on('mousemove', '.ab-birds i', function (e) {
      const x = this.dataset;
      showTip(e, (x.img ? `<img class="bf-thumb tree-img" crossorigin="anonymous" src="${esc(x.img)}" alt="" onerror="this.remove()">` : '') + `<b class="it">${esc(x.n)}</b><br>${esc(x.c)}<br>${esc(x.f)}` + (x.credit ? `<br><small>${esc(x.credit)} · iNaturalist</small>` : ''));
    })
    .on('mouseleave', '.ab-birds', hideTip);
  if (pre === 'bf') $(document)  // species grid
    .on('click', '#bf_chips [data-fam]', function () {
      sel = { fam: sel.fam === this.dataset.fam ? null : this.dataset.fam, sub: null }; drawGrid();
    })
    .on('click', '#bf_chips [data-sub]', function () { sel.sub = sel.sub === this.dataset.sub ? null : this.dataset.sub; drawGrid(); })
    .on('mousemove', '#bf_grid [data-i]', function (e) {
      const s = grid[+this.dataset.i];
      showTip(e, `<b class="it">${esc(s.name)}</b><br>${esc(s.fam)} · ${esc(s.sub)}<br>${s.seen ? data.labels.seen : data.labels.unseen}`);
    })
    .on('mouseleave', '#bf_grid', hideTip);
});
