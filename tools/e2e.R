# Dev check: drives the running app (http://127.0.0.1:4321) with real mouse events. Usage: Rscript tools/e2e.R <outdir> [lang]
# Starts on the Map page like a visitor. Prints PASS/FAIL per check and exits non-zero if any fails.
Sys.setenv(CHROMOTE_CHROME = "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe")
a <- commandArgs(TRUE); out <- a[1]; lang <- if (length(a) > 1) a[2] else "en"
b <- chromote::ChromoteSession$new(width = 1600, height = 1000)
invisible(b$Page$enable())
# ignored: the leaflet heat plugin throws getImageData on a hidden map; ResizeObserver loop is a browser notice, not a fault
invisible(b$Page$addScriptToEvaluateOnNewDocument("window.__errs=[]; window.addEventListener('error', e => { if (!/getImageData|ResizeObserver loop/.test(e.message)) window.__errs.push(e.message); }, true); window.__blobs=[]; const _c = URL.createObjectURL; URL.createObjectURL = function(x){ window.__blobs.push(x.type); return _c.call(URL, x); };"))
invisible(b$Page$navigate(sprintf("http://127.0.0.1:4321/?lang=%s", lang))); Sys.sleep(15)
js <- function(x) { r <- b$Runtime$evaluate(x, awaitPromise = TRUE); invisible(if (!is.null(r$exceptionDetails)) paste("EXC", r$exceptionDetails$exception$description) else r$result$value) }
fails <- 0
check <- function(name, ok, detail = "") { if (!isTRUE(ok)) fails <<- fails + 1; cat(if (isTRUE(ok)) "PASS" else "FAIL", name, detail, "\n") }
xy <- function(sel) { r <- js(sprintf("(()=>{const e=document.querySelector(%s);if(!e)return null;e.scrollIntoView({block:'center'});const r=e.getBoundingClientRect();return JSON.stringify([r.x+r.width/2,r.y+r.height/2])})()", jsonlite::toJSON(sel, auto_unbox = TRUE))); if (is.null(r)) stop("not found: ", sel); jsonlite::fromJSON(r) }
press <- function(p) { for (t in c("mouseMoved", "mousePressed", "mouseReleased")) b$Input$dispatchMouseEvent(type = t, x = p[1], y = p[2], button = if (t == "mouseMoved") "none" else "left", clickCount = if (t == "mouseMoved") 0 else 1) }
click <- function(sel) invisible(press(xy(sel)))
tab <- function(v) { click(sprintf("a[data-value='%s']", v)); Sys.sleep(10) }
shot <- function(n) writeBin(jsonlite::base64_dec(b$Page$captureScreenshot()$data), file.path(out, paste0("e2e_", n, ".png")))
ec <- function(id) sprintf("echarts.getInstanceByDom(document.getElementById('%s'))", id)
drawn <- function(id) js(sprintf("(()=>{const c=document.querySelector('#%s canvas');if(!c||!c.width)return 0;return new Set(c.getContext('2d').getImageData(0,0,c.width,c.height).data).size})()", id))

# navbar
one_row <- function() js("document.querySelector('.navbar').offsetHeight <= 60 * (parseFloat(getComputedStyle(document.documentElement).getPropertyValue('--nav-s')) || 1)")
check("one-row navbar", one_row(), js("getComputedStyle(document.documentElement).getPropertyValue('--nav-s')"))
check("full-screen button is last on the right", js("(()=>{const f=document.getElementById('fs_toggle').getBoundingClientRect();return [...document.querySelectorAll('.navbar .nav-item button, .navbar .nav-item .synced, #refresh')].every(e=>e.getBoundingClientRect().right<=f.right+1) && innerWidth-f.right<40})()"))
click("#fs_toggle"); Sys.sleep(2)
check("full-screen button enters", js("!!document.fullscreenElement"))
click("#fs_toggle"); Sys.sleep(2)
check("full-screen button exits", js("!document.fullscreenElement"))
check("Data quality tab hidden", js("!document.querySelector('a[data-value=quality]')"))
js("(()=>{const s=document.createElement('style');s.id='wide';s.textContent='.navbar .nav-link{letter-spacing:.09em}';document.head.append(s);window.dispatchEvent(new Event('resize'))})()"); Sys.sleep(1)
check("navbar fits with wider fonts", one_row(), js("document.body.className"))
js("document.getElementById('wide').remove();window.dispatchEvent(new Event('resize'))"); Sys.sleep(1)

check("tab icons and title visible", js("(()=>{const i=document.querySelector('.navbar .nav-link .bi'),t=document.querySelector('.navbar .brand > span');return getComputedStyle(i).display!=='none'&&getComputedStyle(t).display!=='none'})()"))

# filter button: a real click must reach it, closing then reopening the sidebar
fb <- ".bslib-sidebar-layout > .collapse-toggle"
check("filter button on top", js(sprintf("(()=>{const t=document.querySelector('%s'),r=t.getBoundingClientRect();return t.contains(document.elementFromPoint(r.x+r.width/2,r.y+r.height/2))})()", fb)))
open_side <- function() js("document.querySelector('.bslib-sidebar-layout > .sidebar').getBoundingClientRect().width > 50")
check("sidebar starts closed", !open_side())
click(fb); Sys.sleep(2); check("filter button opens", open_side())
click(fb); Sys.sleep(2); check("filter button closes", !open_side())
shot("filters_closed")
click(fb); Sys.sleep(2); check("filter button opens", open_side())

# map
sw <- function(id, on) js(sprintf("(()=>{const e=document.getElementById('%s');if(e.checked!==%s)e.click()})()", id, tolower(on)))
check("camera names off by default", js("document.querySelectorAll('.cam-label').length") == 0)
sw("lyr_heat", FALSE); Sys.sleep(6)
check("legend without heatmap", js("document.querySelectorAll('.map-legend .leg-row, .map-legend .leg-ramp').length") > 0)
for (v in c("source", "species", "class", "family", "trail", "moon", "hour", "year", "date", "prec")) {
  js(sprintf("(()=>{const s=document.getElementById('color_by');s.value='%s';s.dispatchEvent(new Event('change',{bubbles:true}))})()", v)); Sys.sleep(4)
  check(paste("colour by", v), js("document.querySelectorAll('.map-legend .leg-row, .map-legend .leg-ramp').length") > 0)
}
js("document.querySelector('#toolbox .accordion-button.collapsed')?.click()"); Sys.sleep(2)
click(".btn-3d label"); Sys.sleep(3)
check("3D button turns on", js("document.body.classList.contains('view3d') && document.getElementById('lyr_3d').checked"))
shot("3d")
click(".btn-3d label"); Sys.sleep(3)
check("3D button turns off", js("!document.body.classList.contains('view3d')"))
sw("lyr_cam_names", TRUE); Sys.sleep(4)
check("camera names switch", js("document.querySelectorAll('.cam-label').length") > 0)
sw("lyr_bal_names", TRUE); Sys.sleep(4)
check("marker names switch", js("document.querySelectorAll('.bal-label').length") > 0)
sw("lyr_bal_names", FALSE); shot("map")
n0 <- js("document.querySelector('.map-count b').textContent")
js("$('#f_class')[0].selectize.setValue(['Anfibio'])"); Sys.sleep(5)
check("class filter narrows", js("document.querySelector('.map-count b').textContent") != n0)
click("#f_reset"); Sys.sleep(5)
check("reset restores", js("document.querySelector('.map-count b').textContent") == n0)

# overview, opened by clicking from the map
tab("overview")
check("tree drawn", drawn("c_tree") > 50, drawn("c_tree"))
check("tree has the insect branch", js(paste0(ec("c_tree"), ".getOption().series[0].data[0].children.length")) == 4)
check("butterflies open to species", js(paste0("(()=>{const f=", ec("c_tree"), ".getOption().series[0].data[0].children.at(-1).children[0].children;return f.every(x=>!x.collapsed&&x.children.every(g=>!g.collapsed&&g.children.length>0))})()")))
shot("tree")
click(".tree-card .bslib-full-screen-enter"); Sys.sleep(3)
check("tree full screen", js("document.querySelector('.tree-card').getAttribute('data-full-screen')") == "true" && js("document.getElementById('c_tree').offsetHeight") > 500)
js("(document.querySelector('.bslib-full-screen-exit')||{click(){}}).click()"); Sys.sleep(2)
check("tree square", abs(js("document.getElementById('c_tree').offsetHeight") - js("document.getElementById('c_tree').offsetWidth")) < 5)
check("tree zooms into a branch and back", js(paste0("(()=>{const c=", ec("c_tree"), ",r=c.getOption().series[0].data[0],k=r.children[0].name;",
  "bigal.treeZoom(c,{treeAncestors:[{name:''},{name:r.name},{name:k}]});",
  "const ok=c.getOption().series[0].data[0].name===k&&!!document.querySelector('.tree-crumbs');",
  "document.querySelector('.tree-crumbs button').click();",
  "return ok&&c.getOption().series[0].data[0].name===r.name&&!document.querySelector('.tree-crumbs')})()")))
invisible(xy("#c_discovery")); Sys.sleep(1)
check("discovery medallions", js("document.querySelectorAll('#c_discovery .disc-med').length") >= 5)
p <- jsonlite::fromJSON(js(paste0("(()=>{const c=", ec("c_discovery"), ",v=c.getOption().series[0].data[50].value,p=c.convertToPixel({seriesIndex:0},[v[0],v[1]]),r=document.getElementById('c_discovery').getBoundingClientRect();return JSON.stringify([r.x+p[0],r.y+p[1]])})()")))
invisible(b$Input$dispatchMouseEvent(type = "mouseMoved", x = p[1], y = p[2])); Sys.sleep(2)
check("discovery hover label", nzchar(js("(document.querySelector('#c_discovery .disc-hover .disc-label')||{}).textContent||''")), js("(document.querySelector('#c_discovery .disc-hover .disc-label')||{}).textContent||''"))
check("discovery hover connector", js("!!document.querySelector('#c_discovery .disc-hover line')"))
shot("discovery")
invisible(b$Input$dispatchMouseEvent(type = "mouseMoved", x = 5, y = 5)); Sys.sleep(1)

# other pages
tab("primates")
n <- function() js(paste0("Object.values(", ec("c_pr_rate"), ".getOption().legend[0].selected).filter(Boolean).length"))
all_n <- js(paste0(ec("c_pr_rate"), ".getOption().legend[0].data.length"))
nm <- js(paste0(ec("c_pr_rate"), ".getOption().series[0].name"))
tog <- sprintf("%s.dispatchAction({type:'legendToggleSelect',name:%s})", ec("c_pr_rate"), jsonlite::toJSON(nm, auto_unbox = TRUE))
js(tog); Sys.sleep(1); check("legend isolates", n() == 1)
js(tog); Sys.sleep(1); check("legend restores", n() == all_n)
js("document.getElementById('pr_norm').click()"); Sys.sleep(5)
check("normalize starts at 100", js(paste0(ec("c_pr_rate"), ".getOption().series.filter(s=>s.type==='line').every(s=>Math.round(s.data[0][1])===100)")))
check("normalize axis stops at 400", js(paste0(ec("c_pr_rate"), ".getOption().yAxis[0].max")) == 400)
tab("cameras"); check("no camera table", js("!document.getElementById('cam_table')"))
tab("butterflies")
check("butterfly treemap photos load", js("[...document.querySelectorAll('#bf_treemap img')].every(i=>i.complete&&i.naturalWidth>0)"))
check("butterfly grid", js("document.querySelectorAll('.bf-squares i').length") > 1000)
tab("overview")
click("#pdf_export"); Sys.sleep(40)
check("PDF export", grepl("pdf", js("JSON.stringify(window.__blobs)")))
check("no JS errors", js("window.__errs.length") == 0, js("JSON.stringify(window.__errs)"))
b$close()
cat(if (fails) sprintf("%d FAILED\n", fails) else "ALL PASSED\n")
quit(status = if (fails) 1 else 0)
