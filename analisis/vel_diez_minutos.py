# vel_diez_minutos.py (Claude, 23/12/2026) · Ficha VEL, § 2 bis: «lo que a ti te lleva diez minutos».
# Entrada: baremos_agrupados_1_4.csv (FV-035, solo agregados; no está en este repositorio).
# Salidas: datos/agregados/VEL_texto_1_4/1_Texto_en_voz_alta_ppm_eq.csv y figuras/Ficha_VEL_F7_diez_minutos.png
# Uso, desde la raíz del libro: python analisis/vel_diez_minutos.py [ruta/baremos_agrupados_1_4.csv]
# Sin argumento, dibuja la figura con el CSV agregado ya guardado. Minutos = 10 × 183 / ppm del niño.
import sys, pandas as pd, matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

CSV = "datos/agregados/VEL_texto_1_4/1_Texto_en_voz_alta_ppm_eq.csv"
ADULTO = 183                    # adulto en voz alta (Brysbaert, 2019, en inglés)
if len(sys.argv) > 1:
    d = pd.read_csv(sys.argv[1], encoding="utf-8-sig", dtype={"momento": str})
    d = d[(d.grupo == "SIN") & (d.tarea_canonica == "LEC_VEL_TEXTO") & (d.medida == "ppm_eq") & (d.N >= 100)]
    s = d[["momento", "N", "cohortes", "P10", "P25", "P50", "P75", "P90"]].rename(columns={"momento": "mom"}).copy()
    for p in ("P10", "P50", "P90"):
        s[f"min_300_palabras_{p}"] = (300 / s[p]).round(1)
        s[f"min_1000_palabras_{p}"] = (1000 / s[p]).round(1)
    P = ["P10", "P25", "P50", "P75", "P90"]; s[P] = s[P].round(2)
    s.to_csv(CSV, index=False)
s = pd.read_csv(CSV, dtype={"mom": str}).set_index("mom")
plt.rcParams["font.family"] = ["Poppins", "DejaVu Sans"]
TI = "#22223B"; E = [("P10", "#E58713", "Lector lento (P10)"), ("P50", "#2689B7", "Lector típico (P50)"), ("P90", "#7C8710", "Lector rápido (P90)")]
fig, ax = plt.subplots(figsize=(11, 6.6), dpi=170); ax.set_facecolor("#F5F4EF")
y = 0
ax.barh(y, 10, color=TI, height=.8); ax.text(12, y, "10 min", va="center", weight="bold", fontsize=12, color=TI); tk, tl = [0], ["Adulto"]
for rot, mom in (("Final de 1.º", "6.3"), ("Final de 2.º", "7.3"), ("Mitad de 3.º", "8.2")):
    y -= 1.5; y0 = y
    for p, c, t in E:
        v = 10 * ADULTO / s.loc[mom, p]; print(mom, p, round(v, 1))
        ax.barh(y, v, color=c, height=.8, label=t if mom == "6.3" else None)
        ax.text(v + 2, y, f"{v:.0f} min" + (" (casi 3 horas)" if v > 170 else ""), va="center", weight="bold", fontsize=12, color=TI); y -= .95
    tk.append(y0 - .95); tl.append(rot); y += .95
ax.axvline(10, color=TI, lw=1.2, ls=(0, (4, 3)), zorder=0)
ax.set_yticks(tk, tl, fontsize=12.5, weight="bold", color=TI); ax.tick_params(length=0)
ax.set_xlim(0, 230); ax.set_xticks(range(0, 181, 30)); ax.tick_params(axis="x", colors="#666666")
ax.set_xlabel("Minutos para leer lo mismo en voz alta", fontsize=11.5, color=TI)
for k in ax.spines.values(): k.set_visible(False)
ax.grid(axis="x", color="#E4E1D6", zorder=0); ax.set_axisbelow(True)
ax.legend(frameon=False, loc="lower right", fontsize=11.5)
fig.text(.01, .985, "Lo que a ti te lleva diez minutos", fontsize=17, weight="bold", color="#2689B7", va="top")
fig.text(.01, .925, "Tiempo que tarda cada niño en leer en voz alta lo que un adulto lee en 10 minutos", fontsize=11.5, color=TI, va="top")
fig.tight_layout(rect=(0, 0, 1, .89)); fig.savefig("figuras/Ficha_VEL_F7_diez_minutos.png", facecolor="white")
