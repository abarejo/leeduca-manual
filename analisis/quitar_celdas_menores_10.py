"""Quita de datos/agregados las filas calculadas con menos de 10 niños (decisión de P. J. López-Pérez, 23/12/2026).
Ejecutar desde la raíz del libro cada vez que se copien tablas nuevas, ANTES del commit:
    python analisis/quitar_celdas_menores_10.py            # las quita
    python analisis/quitar_celdas_menores_10.py --comprobar   # solo avisa; termina con error si queda alguna
- Columna del número de niños: N, n, ninos (la primera que exista).
- Hojas 0_* (recuentos de limpieza y de marcas): se conserva la fila y el recuento pasa a «<10».
- REDES/Nodos.csv queda fuera: su columna n es el número del nodo.
"""
import csv, glob, io, sys
solo = "--comprobar" in sys.argv; quitadas = tapadas = 0; tocados = []
def pocos(x):
    try: return 0 < float(x) < 10
    except (TypeError, ValueError): return False
for f in sorted(glob.glob("datos/agregados/**/*.csv", recursive=True)):
    if f.replace("\\", "/").endswith("REDES/Nodos.csv"): continue
    crudo = open(f, "rb").read(); bom = crudo.startswith(b"\xef\xbb\xbf"); txt = crudo.decode("utf-8-sig"); nl = "\r\n" if "\r\n" in txt else "\n"
    L = list(csv.reader(io.StringIO(txt)))
    if len(L) < 2: continue
    k = next((L[0].index(c) for c in ("N", "n", "ninos") if c in L[0]), None)
    if k is None: continue
    hoja0 = f.replace("\\", "/").split("/")[-1].startswith("0_"); mal = [i for i, r in enumerate(L) if i and len(r) > k and pocos(r[k])]
    if not mal: continue
    tocados.append(f)
    if hoja0: tapadas += len(mal)
    else: quitadas += len(mal)
    if solo: continue
    if hoja0:
        for i in mal: L[i][k] = "<10"
    else: L = [r for i, r in enumerate(L) if i not in set(mal)]
    s = io.StringIO(); csv.writer(s, lineterminator=nl).writerows(L)
    open(f, "wb").write((b"\xef\xbb\xbf" if bom else b"") + s.getvalue().encode("utf-8"))
print(f"{len(tocados)} archivos; {quitadas} filas {'por quitar' if solo else 'quitadas'}; {tapadas} recuentos «<10»")
if solo and tocados: sys.exit(1)
