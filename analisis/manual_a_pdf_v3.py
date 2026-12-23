"""manual_a_pdf_v2.py · Un solo PDF del manual técnico LEEDUCA (español) a partir de la web ya publicada (rama gh-pages).
Uso: python manual_a_pdf_v2.py <sitio> <_quarto-es.yml> <salida.pdf> --fecha "10/12/2026" --commit 1a88e6f [--resumen]
  <sitio>: git archive origin/gh-pages | tar -x -C <sitio>
Imprime cada capítulo con Chromium, los une en el orden del libro, y añade portada, índice, marcadores y números de página.
Fuera (solo tienen sentido en la web): consultas, novedades, colaborar, agenda, avances, estructura.
--resumen: sin las fichas automáticas (fichas/auto/) ni el catálogo.
En las dos ediciones, las tablas de datos completas («datos/agregados/…») se quedan en la web, salvo las de baremos.  Requisitos: playwright (chromium), pypdf, reportlab, pyyaml.
"""
import argparse, functools, html, http.server, io, os, re, threading
import yaml
from playwright.sync_api import sync_playwright
from pypdf import PdfReader, PdfWriter, Transformation
from reportlab.pdfgen import canvas

WEB = "https://abarejo.github.io/leeduca-manual/"
FUERA = {"consultas.qmd", "novedades.qmd", "colaborar.qmd", "agenda.qmd", "avances.qmd", "estructura.qmd"}
CSS = """
body::before{display:none!important}
#quarto-header,#quarto-sidebar,#quarto-margin-sidebar,.nav-page,.page-navigation,footer,.nav-footer,#TOC,.toc-actions,.sidebar,
.quarto-title-breadcrumbs,.quarto-secondary-nav,.code-copy-button,.anchorjs-link,#leeduca-idioma,.idioma,[class*=idioma],[id*=idioma]{display:none!important}
body,#quarto-content,main.content,.page-columns{display:block!important;margin:0!important;padding:0!important;max-width:100%!important;width:100%!important;background:#fff!important}
main.content *{max-width:100%}
html{font-size:13px} body{font-size:13px!important;line-height:1.45}
h1{font-size:23px!important} h2{font-size:18px!important} h3{font-size:15px!important}
h1,h2,h3,h4{break-after:avoid} figure,img,svg,.callout,tr{break-inside:avoid} img{max-height:225mm;object-fit:contain}
.collapse,.callout-collapse{display:block!important;height:auto!important;visibility:visible!important}
.tab-content>.tab-pane{display:block!important;opacity:1!important}
table{font-size:10px!important;width:100%!important;display:table!important} thead{display:table-header-group}
td,th{padding:2px 4px!important;white-space:normal!important;overflow-wrap:break-word}
img.pantalla{max-height:62mm!important;width:auto!important} .quarto-layout-row{display:flex!important;flex-wrap:wrap;gap:8px} .quarto-layout-cell{flex:1 1 30%!important;max-width:48%!important}
.solo-web{font-size:10px;color:#667;font-style:italic;margin:4px 0}
button,.btn{display:none!important} .cell-output-display,.table-responsive,div{overflow:visible!important}
iframe{display:none!important}
"""
JS = r"""(web)=>{
 document.querySelectorAll('details').forEach(d=>d.open=true);
 document.querySelectorAll('img').forEach(i=>{if(/figuras\/(plataforma|pantallas)\//.test(i.src)) i.classList.add('pantalla')});
 let q=0; [...document.querySelectorAll('main details')].reverse().forEach(d=>{const t=d.querySelector('summary')?.innerText||''; const datos=/datos\/agregados/.test(t);
   if(datos && !/baremo/i.test(t)){ d.remove(); q++; }});
 [...document.querySelectorAll('main details')].forEach(d=>{const x=d.cloneNode(true); x.querySelector('summary')?.remove(); if(!x.innerText.trim()&&!x.querySelector('img,svg')) d.remove();});
 if(q){const n=document.createElement('p'); n.className='solo-web'; n.textContent='Las '+q+' tablas de datos completas de este capítulo se pueden consultar en la web del manual.'; document.querySelector('main').appendChild(n);}
 document.querySelectorAll('main th').forEach(t=>{if(!t.children.length) t.innerHTML=t.innerHTML.replace(/_/g,'_<wbr>')});
 document.querySelectorAll('img[loading=lazy]').forEach(i=>i.loading='eager');
 document.querySelectorAll('a[href]').forEach(a=>{const h=a.href; if(h.startsWith(location.origin)) a.href=web+h.slice(location.origin.length+1)});
 document.querySelectorAll('table').forEach(t=>{const n=Math.max(...[...t.rows].map(r=>r.cells.length)); const f=n>14?6.5:n>10?7.5:n>7?8.5:10;
   t.style.setProperty('font-size',f+'px','important');});
 const w=document.documentElement.clientWidth;
 document.querySelectorAll('main table').forEach(t=>{const b=t.getBoundingClientRect(); if(b.right>w+1){t.style.zoom=Math.max(.45,(w-b.left)/b.width*.98)}}); return [...document.querySelectorAll('main table, main img')].filter(e=>e.getBoundingClientRect().right>w+4).length }"""

ap = argparse.ArgumentParser()
for x in ("sitio", "yml", "salida"): ap.add_argument(x)
ap.add_argument("--fecha", required=True); ap.add_argument("--commit", required=True); ap.add_argument("--resumen", action="store_true"); ap.add_argument("--logo", help="SVG del logo para la portada")
a = ap.parse_args()
L = yaml.safe_load(open(a.yml, encoding="utf-8"))["book"]
caps = []
for x in L["chapters"] + [{"part": "Apéndices", "chapters": L["appendices"]}]:
    parte, cs = (x["part"], x["chapters"]) if isinstance(x, dict) else (None, [x])
    for c in cs:
        if c in FUERA or (a.resumen and (c.startswith("fichas/auto/") or c == "catalogo.qmd")): continue
        caps.append((parte, c[:-4] + ".html"))

class H(http.server.SimpleHTTPRequestHandler):
    def log_message(self, *k): pass
srv = http.server.ThreadingHTTPServer(("127.0.0.1", 0), functools.partial(H, directory=a.sitio))
threading.Thread(target=srv.serve_forever, daemon=True).start()
base = f"http://127.0.0.1:{srv.server_port}/"
PDF = dict(format="A4", print_background=True, margin=dict(top="16mm", bottom="18mm", left="16mm", right="16mm"))
hechos, avisos = [], []
with sync_playwright() as p:
    b = p.chromium.launch(); pg = b.new_page(viewport=dict(width=673, height=1000))
    pg.route("**/*", lambda r: r.continue_() if r.request.url.startswith(base) else r.abort())
    pg.emulate_media(media="print")
    for parte, f in caps:
        if not os.path.exists(os.path.join(a.sitio, f)): avisos.append(f"FALTA {f}"); continue
        pg.goto(base + f, wait_until="load"); (pg.wait_for_selector(".mermaid svg, svg[id^=mermaid], .cell-output-display svg", timeout=20000) if pg.query_selector("pre.mermaid") else None); pg.add_style_tag(content=CSS)
        ancho = pg.evaluate(JS, WEB); pg.wait_for_function("[...document.images].every(i=>i.complete)", timeout=20000)
        rotas = pg.evaluate("[...document.querySelectorAll('main img')].filter(i=>!i.naturalWidth).length")
        if ancho or rotas: avisos.append(f"{f}: {ancho} elementos anchos, {rotas} imágenes rotas")
        t = pg.evaluate("(document.querySelector('h1')||{}).innerText||document.title").strip()
        hechos.append((parte, t, PdfReader(io.BytesIO(pg.pdf(**PDF)))))
    e = html.escape
    aut = "<br>".join(e(x["name"]) for x in L["author"])
    alcance = "Edición resumida: sin el catálogo ni las fichas automáticas de cada tarea, que están en la web." if a.resumen else "Edición completa, con el catálogo y todas las fichas de tarea."
    logo = open(a.logo, encoding="utf-8").read() if a.logo else ""; logo = logo[logo.find("<svg"):] if logo else ""
    PALETA = ("#2689b7", "#b7ba34", "#e58713", "#f1b115", "#f5f4ef")   # colores LEEDUCA (Juan Luis, 23/12/2026)
    franja = "".join(f"<i style='display:inline-block;height:9px;background:{c};width:{w}%'></i>" for c, w in zip(PALETA, (44, 14, 14, 14, 14)))
    port = f"""<style>html{{-webkit-print-color-adjust:exact}}.logo svg{{width:300px;height:auto;max-height:150px}}body{{font-family:'Source Sans Pro',Arial,sans-serif;text-align:center;padding-top:18mm;color:#223}}h1{{font-size:31px;margin:34px 0 10px;color:#2689b7}}
      .b{{display:inline-block;border:2px solid #e58713;color:#9a5505;padding:7px 18px;font-weight:bold;margin:26px 0;letter-spacing:.5px}}p{{line-height:1.6}}.s{{color:#556;font-size:12.5px;margin-top:30px}}</style>
      <div class=logo>{logo}</div><h1>{e(L['title'])}</h1><p style="font-size:17px">{e(L['subtitle'])}</p><div style="font-size:0;margin:22px 0 0">{franja}</div><div class=b>BORRADOR · NO CITAR COMO VERSIÓN DEFINITIVA</div><p>{aut}</p>
      <p class=s>Copia en PDF de la web publicada el {a.fecha} (versión {a.commit}).<br>{alcance}<br>La versión al día está en {WEB}</p>"""
    pg.set_content(port); P0 = PdfReader(io.BytesIO(pg.pdf(**PDF)))
    def indice(ini):
        s, ant, n = [], object(), ini
        for parte, t, r in hechos:
            if parte != ant and parte: s.append(f"<h3>{e(parte)}</h3>")
            ant = parte; s.append(f"<div><span>{e(t)}</span><i></i><b>{n}</b></div>"); n += len(r.pages)
        pg.set_content("<style>body{font-family:Arial,sans-serif;font-size:11.5px;color:#223}h1,h3{color:#2689b7}h3{font-size:13px;margin:13px 0 4px;break-after:avoid}div{display:flex;margin:2px 0;break-inside:avoid}span{max-width:88%}i{flex:1;border-bottom:1px dotted #999;margin:0 6px 3px}b{font-weight:normal}</style><h1>Índice</h1>" + "".join(s))
        return PdfReader(io.BytesIO(pg.pdf(**PDF)))
    I = indice(1); I = indice(1 + len(P0.pages) + len(I.pages))
    b.close()

W = PdfWriter(); ini = len(P0.pages) + len(I.pages)
for r in (P0, I):
    for q in r.pages: W.add_page(q)
W.add_outline_item("Portada", 0); W.add_outline_item("Índice", len(P0.pages))
n, padre, ant = ini, None, object()
for parte, t, r in hechos:
    for q in r.pages: W.add_page(q)
    if parte != ant: padre = W.add_outline_item(parte, n) if parte else None
    ant = parte; W.add_outline_item(t, n, parent=padre); n += len(r.pages)
total = len(W.pages)
buf = io.BytesIO(); c = canvas.Canvas(buf, pagesize=(595.3, 841.9))
for k in range(total):
    if k:
        c.setFont("Helvetica", 8); c.setFillGray(.4); c.drawRightString(550, 26, str(k + 1)); c.drawString(45, 26, f"Manual técnico LEEDUCA · borrador · {a.fecha}")
    c.showPage()
c.save(); N = PdfReader(buf)
for k, q in enumerate(W.pages): q.merge_page(N.pages[k])
W.compress_identical_objects(remove_duplicates=True, remove_unreferenced=True)
W.add_metadata({"/Title": L["title"] + " (borrador)", "/Author": "; ".join(x["name"] for x in L["author"]), "/Subject": f"Copia de la web publicada, versión {a.commit}"})
W.write(a.salida)
print(f"{len(hechos)} capítulos, {total} páginas, {os.path.getsize(a.salida)/1e6:.1f} MB"); print("\n".join(avisos) or "sin avisos")
