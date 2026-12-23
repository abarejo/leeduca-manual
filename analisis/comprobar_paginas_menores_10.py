"""Busca en las páginas ya generadas (HTML) filas de tablas con grupos de 1 a 9 niños. Uso: python analisis/comprobar_paginas_menores_10.py _book
Termina con error si queda alguna. Mira el resultado publicado y no los CSV: las páginas congeladas (_freeze) pueden llevar cifras antiguas."""
import re, html, sys, glob
COL = re.compile(r"(?i)n|n_ap|niños|n_ninos|children|n_children|aplicaciones|administrations|sin preleo|con preleo|non-preleo|preleo|n_(excluidos|responden|dislexia|igualacion|\d)")
total = 0
for f in sorted(glob.glob(sys.argv[1] + "/**/*.html", recursive=True)):
    k = 0
    for tb in re.findall(r"<table.*?</table>", open(f, encoding="utf-8").read(), re.S):
        H = [html.unescape(re.sub("<.*?>", "", x)).strip() for x in re.findall(r"<th.*?>(.*?)</th>", tb, re.S)]
        idx = [i for i, x in enumerate(H) if COL.fullmatch(x)]
        for tr in re.findall(r"<tr.*?</tr>", tb, re.S):
            c = [html.unescape(re.sub("<.*?>", "", x)).strip() for x in re.findall(r"<td.*?>(.*?)</td>", tr, re.S)]
            if any(i < len(c) and re.fullmatch(r"[1-9]", c[i]) for i in idx): k += 1; ej = (H[:8], c[:8])
    if k: total += k; print(k, f, ej)
print("filas con menos de 10 niños:", total)
sys.exit(1 if total else 0)
