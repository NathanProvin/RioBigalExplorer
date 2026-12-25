// Language swap for [data-i18n] elements, including ones rendered later by renderUI.
let bigalDict = null;
function bigalApply(root) {
  if (!bigalDict || !root.querySelectorAll) return;
  const els = root.matches && root.matches('[data-i18n]') ? [root] : [];
  els.concat([...root.querySelectorAll('[data-i18n]')]).forEach(el => {
    const v = bigalDict[el.dataset.i18n];
    if (v !== undefined && el.textContent !== v) el.textContent = v;
  });
}
$(document).on('shiny:connected', () => {
  Shiny.addCustomMessageHandler('i18n', d => { bigalDict = d; bigalApply(document); });
  new MutationObserver(ms => ms.forEach(m => m.addedNodes.forEach(n => n.nodeType === 1 && bigalApply(n))))
    .observe(document.body, { childList: true, subtree: true });
});
// 3D terrain view ("3D view" layer switch): MapLibre over the leaflet map, built on first use then shown/hidden
let bigal3d = null;
$(document).on('shiny:connected', () => Shiny.addCustomMessageHandler('map3d', m => {
  document.body.classList.toggle('view3d', m.on);
  if (!m.on || !window.maplibregl) return;
  if (bigal3d) { bigal3d.resize(); return; }
  const div = document.createElement('div'); div.className = 'map3d';
  document.querySelector('.map-wrap').appendChild(div);
  const lf = HTMLWidgets.find('#map').getMap(), c = lf.getCenter();
  const dem = { type: 'raster-dem', encoding: 'terrarium', tileSize: 256, maxzoom: 15,  // AWS open terrain tiles (SRTM ~30 m), no key
                tiles: ['https://s3.amazonaws.com/elevation-tiles-prod/terrarium/{z}/{x}/{y}.png'] };
  bigal3d = new maplibregl.Map({
    container: div, center: [c.lng, c.lat], zoom: lf.getZoom() - 0.5, pitch: 65, bearing: -20, maxPitch: 85,
    preserveDrawingBuffer: true,  // lets the PDF export snapshot the WebGL canvas
    style: {
      version: 8,
      sources: {
        sat: { type: 'raster', tileSize: 256, maxzoom: 18, attribution: 'Esri World Imagery',
               tiles: ['https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/{z}/{y}/{x}'] },
        dem, shade: dem,  // separate source for hillshade, as MapLibre recommends
        trails: { type: 'geojson', data: m.trails }, balises: { type: 'geojson', data: m.balises }
      },
      layers: [
        { id: 'sat', type: 'raster', source: 'sat' },
        { id: 'shade', type: 'hillshade', source: 'shade', paint: { 'hillshade-exaggeration': 0.35, 'hillshade-shadow-color': '#0e1f14' } },
        { id: 'trails', type: 'line', source: 'trails', paint: { 'line-color': ['get', 'col'], 'line-width': 4, 'line-opacity': 0.95 },
          layout: { 'line-join': 'round', 'line-cap': 'round' } },
        { id: 'balises', type: 'circle', source: 'balises', paint: { 'circle-radius': 2.5, 'circle-color': ['get', 'col'],
          'circle-stroke-color': '#fff', 'circle-stroke-width': 0.8 } }
      ],
      terrain: { source: 'dem', exaggeration: 1.5 },
      sky: { 'sky-color': '#9CC3D9', 'horizon-color': '#F6F1E4', 'sky-horizon-blend': 0.6, 'fog-color': '#DCE6E0', 'fog-ground-blend': 0.4 }
    }
  });
  bigal3d.addControl(new maplibregl.NavigationControl({ visualizePitch: true }), 'bottom-right');
}));
// Widgets initialised inside a hidden tab have zero width: re-measure when a tab is shown or a card goes full screen
$(document).on('shown.bs.tab bslib.card', () => setTimeout(() => window.dispatchEvent(new Event('resize')), 50));
// PDF export: snapshot the visible page (chart rows, or the map with its legend) with html-to-image, lay it out with jsPDF
// html-to-image can't read the cross-origin Google Fonts sheets: fetch them (latin subsets only) with the woff2 files inlined
const toDataURL = b => new Promise(ok => { const r = new FileReader(); r.onload = () => ok(r.result); r.readAsDataURL(b); });
let bigalFonts = null;
const fontCSS = () => bigalFonts ??= Promise.all([...document.querySelectorAll('link[href*="fonts.googleapis.com/css"]')]
  .map(l => fetch(l.href).then(r => r.text()))).then(async sheets => {
    const css = sheets.join('\n').match(/\/\* latin(-ext)? \*\/\s*@font-face\s*{[^}]*}/g)?.join('\n') || '';
    const urls = [...new Set(css.match(/https:[^)'"]+/g) || [])];
    const data = await Promise.all(urls.map(u => fetch(u).then(r => r.blob()).then(toDataURL)));
    return urls.reduce((c, u, i) => c.split(u).join(data[i]), css);
  }).catch(() => '');
$(document).on('click', '#pdf_export', async function () {
  const btn = this; if (btn.classList.contains('busy')) return;
  btn.classList.add('busy');
  try {
    const visible = el => el.offsetHeight > 0;  // hidden or empty (e.g. no load errors) blocks
    const pane = document.querySelector('.bslib-page-main > .tab-content > .tab-pane.active');
    const map = pane.querySelector('.map-wrap');
    const name = (document.querySelector('.navbar .nav-link.active')?.textContent || '').trim();
    const day = new Date().toISOString().slice(0, 10);
    const skip = n => !(n.classList && n.matches('.toolbox, .intro, .leaflet-control-zoom, .maplibregl-ctrl-group, .placing-banner, .info, .btn-png, .tooltip, .bslib-full-screen-enter'));
    const opts = { filter: skip, pixelRatio: 2, quality: .92, backgroundColor: '#F6F1E4',
                   fontEmbedCSS: await fontCSS() };
    const pdf = new jspdf.jsPDF({ orientation: map ? 'landscape' : 'portrait', unit: 'mm', format: 'a4' });
    const W = pdf.internal.pageSize.getWidth(), H = pdf.internal.pageSize.getHeight(), M = 10;
    pdf.setFontSize(9); pdf.setTextColor('#1E4D2B');
    pdf.text(`RioBigal Explorer — ${name} — ${day}`, M, M - 3);
    let y = M;
    for (const el of map ? [map] : [...pane.children].filter(visible)) {
      const px = el.offsetHeight + 8;  // slack: cloned text renders a hair taller and clipped the page subtitles
      let w = W - 2 * M, h = w * px / el.offsetWidth;
      if (h > H - 2 * M) { w *= (H - 2 * M) / h; h = H - 2 * M; }  // taller than a page: shrink to fit
      if (y + h > H - M && y > M) { pdf.addPage(); y = M; }        // never split a chart row across pages
      // cream fills the corners; the block keeps its own background (backgroundColor alone would repaint the green species banner)
      const bg = getComputedStyle(el).backgroundColor;
      const own = bg === 'rgba(0, 0, 0, 0)' ? {} : { style: { backgroundColor: bg } };
      pdf.addImage(await htmlToImage.toJpeg(el, { ...opts, ...own, height: px }), 'JPEG', M, y, w, h);
      y += h + 4;
    }
    pdf.save(`RioBigal_${name.replace(/[^\p{L}\p{N}]+/gu, '_')}_${day}.pdf`);
  } catch (e) { console.error('PDF export failed', e); }
  finally { btn.classList.remove('busy'); }
});
// Keep the navbar on one row: measures the bar itself, since label widths depend on the language and the browser's fonts
function fitNav() {
  const nav = document.querySelector('.navbar'), levels = ['nav-1', 'nav-2', 'nav-3', 'nav-4'], st = document.documentElement.style;
  if (!nav) return;
  st.removeProperty('--nav-s');
  if (innerWidth < 992) return;  // below this the bar collapses to a menu
  document.body.classList.remove(...levels);
  for (const c of levels) { if (nav.offsetHeight <= 60) break; document.body.classList.add(c); }
  if (nav.offsetHeight > 60) return;
  // wide screens: grow the bar while it stays on one row (its one-row height grows with it)
  let k = 0;
  while (k < 24) {
    st.setProperty('--nav-s', 1 + (k + 1) * .05);
    if (nav.offsetHeight > 60 * (1 + (k + 1) * .05)) break;
    k++;
  }
  st.setProperty('--nav-s', 1 + k * .05);
}
$(fitNav);
$(window).on('resize load', fitNav);
$(document).on('shiny:idle', fitNav);
document.fonts?.ready.then(fitNav);

// First visit: a short welcome on the map, shown until it is closed once in this browser
$(() => {
  let seen = false; try { seen = !!localStorage.introSeen; } catch (e) { /* storage blocked: show it each time */ }
  $('#intro').prop('hidden', seen).on('click', 'button', () => { $('#intro').prop('hidden', true); try { localStorage.introSeen = 1; } catch (e) { /* idem */ } });
});

// Full-screen button in the navbar
$(document).on('click', '#fs_toggle', () => document.fullscreenElement ? document.exitFullscreen() : document.documentElement.requestFullscreen());
document.addEventListener('fullscreenchange', () => document.body.classList.toggle('app-fs', !!document.fullscreenElement));
