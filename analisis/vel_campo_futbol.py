# vel_campo_futbol.py (Claude, 23/12/2026) · Ficha VEL, § 2 bis: «una palabra, un metro» (idea de P. J. López-Pérez).
# Entrada: baremos_agrupados_1_4.csv (FV-035, solo agregados; no está en este repositorio).
# Salidas: datos/agregados/VEL_texto_1_4/1_Texto_en_voz_alta_ppm_eq.csv y figuras/Ficha_VEL_F8_campo_futbol.png
# Uso, desde la raíz del libro: python analisis/vel_campo_futbol.py [ruta/baremos_agrupados_1_4.csv]
# Sin argumento, dibuja la figura con el CSV agregado ya guardado.
import sys, pandas as pd, matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.patches import Rectangle, Circle

CSV = "datos/agregados/VEL_texto_1_4/1_Texto_en_voz_alta_ppm_eq.csv"
LARGO, ADULTO = 105, 183        # campo de 105 m; adulto en voz alta (Brysbaert, 2019, en inglés)
if len(sys.argv) > 1:
    d = pd.read_csv(sys.argv[1], encoding="utf-8-sig", dtype={"momento": str})
    d = d[(d.grupo == "SIN") & (d.tarea_canonica == "LEC_VEL_TEXTO") & (d.medida == "ppm_eq") & (d.N >= 100)]
    s = d[["momento", "N", "cohortes", "P10", "P25", "P50", "P75", "P90"]].rename(columns={"momento": "mom"}).copy()
    for p in ("P10", "P50", "P90"):
        s[f"min_300_palabras_{p}"] = (300 / s[p]).round(1)
        s[f"min_1000_palabras_{p}"] = (1000 / s[p]).round(1)
    s[["P10", "P25", "P50", "P75", "P90"]] = s[["P10", "P25", "P50", "P75", "P90"]].round(2)
    s.to_csv(CSV, index=False)
s = pd.read_csv(CSV, dtype={"mom": str}).set_index("mom")
print(s.drop(columns="cohortes").to_string())

AZ, VO, NA, TI, CR = "#2689B7", "#7C8710", "#E58713", "#22223B", "#F5F4EF"
plt.rcParams["font.family"] = ["Poppins", "DejaVu Sans"]
fig, ax = plt.subplots(figsize=(11, 7.4), dpi=170)
L = dict(ec="#B7BA34", fc="none", lw=1.8, zorder=1)
ax.add_patch(Rectangle((0, 0), LARGO, 68, ec="#B7BA34", fc=CR, lw=2.4, zorder=0))
ax.plot([52.5] * 2, [0, 68], color="#B7BA34", lw=1.8, zorder=1)
ax.add_patch(Circle((52.5, 34), 9.15, **L))
for x0, a in ((0, 1), (LARGO, -1)):
    ax.add_patch(Rectangle((min(x0, x0 + a * 16.5), 13.84), 16.5, 40.32, **L))
    ax.add_patch(Rectangle((min(x0, x0 + a * 5.5), 24.84), 5.5, 18.32, **L))
    ax.plot(x0 + a * 11, 34, "o", color="#B7BA34", ms=5, zorder=1)
filas = [("Final de 1.º", "6.3", 58), ("Final de 2.º", "7.3", 41.5), ("Mitad de 3.º", "8.2", 25)]
E = [("P10", NA, "v"), ("P50", AZ, "o"), ("P90", VO, "^")]
def corre(m, y, col, mk, rot):
    if m <= LARGO:
        ax.plot([0, m], [y, y], color=col, lw=3, zorder=2); x, yy = m, y
    else:                       # llega a la otra portería y vuelve
        x, yy = 2 * LARGO - m, y - 2.6
        ax.plot([0, LARGO - .8, LARGO - .8, x], [y, y, yy, yy], color=col, lw=3, zorder=2)
    ax.plot(x, yy, mk, color=col, ms=13, mec="white", mew=1.4, zorder=4)
    der = m <= LARGO and x < 92
    ax.text(x + (2 if der else -2), yy, rot, ha="left" if der else "right", va="center", fontsize=11, color=TI, weight="bold",
            zorder=5, bbox=dict(fc=CR, ec="none", pad=1.2, alpha=.92))
for rot, mom, y in filas:
    ax.text(-2.5, y, rot, ha="right", va="center", fontsize=12.5, color=TI, weight="bold")
    for (p, c, mk), dy in zip(E, (4.6, 0, -4.6)):
        v = round(s.loc[mom, p]); corre(v, y + dy, c, mk, f"{v} m")
ax.text(-2.5, 8, "Adulto", ha="right", va="center", fontsize=12.5, color=TI, weight="bold")
corre(ADULTO, 8, TI, "s", f"{ADULTO} m")
for i, (t, c, mk) in enumerate((("Lector lento (P10)", NA, "v"), ("Lector típico (P50)", AZ, "o"), ("Lector rápido (P90)", VO, "^"))):
    ax.plot(4 + i * 35, -5, mk, color=c, ms=12); ax.text(6.5 + i * 35, -5, t, va="center", fontsize=11.5, color=TI)
ax.set_xlim(-25, 107); ax.set_ylim(-9, 78); ax.set_aspect("equal"); ax.axis("off")
ax.text(-25, 75.5, "Si cada palabra bien leída fuera un metro…", fontsize=17, weight="bold", color=AZ, va="center")
ax.text(-25, 71, "Hasta dónde llega cada lector en un minuto de lectura en voz alta, en un campo de 105 metros", fontsize=11.5, color=TI, va="center")
fig.savefig("figuras/Ficha_VEL_F8_campo_futbol.png", bbox_inches="tight", facecolor="white", pad_inches=.15)
