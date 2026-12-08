# figuras_ficha_auto_base10.py (Claude, 08/12/2026) · Figuras de las fichas automáticas desde la base LEEDUCA 1.0
#   figuras/Ficha_auto_<tarea>_F1_baremo_base10.png   bandas P10–P90 y P25–P75, mediana y p16, un panel por forma
#   figuras/Ficha_auto_<tarea>_F2_validez_base10.png  AUC (IC 95 %) frente a la baja comprensión posterior (hoja 4c)
# Lee solo los agregados del libro (datos/agregados/AUTO_<tarea>/0_Ficha.csv, 5_Baremo_SIN.csv, 4c_Baja_comprension_posterior.csv)
# y solo de las fichas cuya fuente es la base 1.0. Sustituye a figuras_ficha_auto_paleta.R, que además dibujaba la hoja 4b
# (validez frente a la etiqueta de certeza), todavía calculada con la tabla larga v2: hasta rehacerla, no se dibuja.
# Misma paleta que R/libro.R (PAL_GRUPO). Uso, desde la raíz del libro: python analisis/figuras_ficha_auto_base10.py
import csv, os, glob
import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt

G = dict(azul="#2689B7", verde="#ABBB10", naranja="#E57813", tinta="#22223B", gris="#888888", rejilla="#E4E1D6", crema="#F5F4EF")
plt.rcParams.update({"font.size": 10, "axes.edgecolor": G["gris"], "axes.labelcolor": G["tinta"], "xtick.color": G["gris"],
                     "ytick.color": G["gris"], "axes.titlecolor": G["tinta"], "axes.titleweight": "bold", "axes.titlelocation": "left"})


def lee(f):
    if not os.path.exists(f) or os.path.getsize(f) < 5:
        return []
    with open(f, encoding="utf-8-sig", newline="") as h:
        return list(csv.DictReader(h))


def num(x):
    try:
        return float(x)
    except (TypeError, ValueError):
        return float("nan")


def ejes(ax):
    ax.set_facecolor(G["crema"]); ax.grid(axis="y", color=G["rejilla"], linewidth=.6); ax.set_axisbelow(True)
    for s in ("top", "right"):
        ax.spines[s].set_visible(False)


def f1(t, nom, pun, B, fam):
    formas = list(dict.fromkeys(r["forma"] for r in B))
    n = {f: len({r["mom"] for r in B if r["forma"] == f}) for f in formas}
    fig, axs = plt.subplots(1, len(formas), figsize=(max(6.5, 1.3 + 0.75 * sum(n.values()) + 0.4 * len(formas)), 4.4), sharey=True,
                            gridspec_kw={"width_ratios": [max(n[f], 1.5) for f in formas]}, squeeze=False)
    for ax, f in zip(axs[0], formas):
        R = sorted([r for r in B if r["forma"] == f], key=lambda r: num(r["mom"]))
        x = range(len(R))
        ax.vlines(x, [num(r["P10"]) for r in R], [num(r["P90"]) for r in R], colors=G["azul"], linewidth=14, alpha=.28)
        ax.vlines(x, [num(r["P25"]) for r in R], [num(r["P75"]) for r in R], colors=G["azul"], linewidth=14, alpha=.85)
        ax.hlines([num(r["P16"]) for r in R], [i - .2 for i in x], [i + .2 for i in x], colors=G["naranja"], linewidth=2.2)
        ax.plot(list(x), [num(r["P50"]) for r in R], "o", color=G["tinta"], markersize=6.5, zorder=3)
        ax.set_xticks(list(x)); ax.set_xticklabels([r["mom"] for r in R]); ax.set_xlim(-.6, len(R) - .4)
        if len(formas) > 1:
            ax.set_title("Forma " + f, fontsize=9, loc="left", fontweight="normal")
        ejes(ax)
    axs[0][0].set_ylabel(pun)
    if fam == "B":
        axs[0][0].invert_yaxis()
    fig.supxlabel("Momento (edad.trimestre)", color=G["tinta"], fontsize=10, y=.085)
    fig.suptitle("Baremo: " + nom, x=.01, ha="left", fontweight="bold", color=G["tinta"])
    ref = {r["referencia"] for r in B}
    nota = "Bandas: P10–P90 y P25–P75; punto: mediana; raya naranja: p16. Referencia: " + \
        ("niños sin Preleo." if ref == {"SIN Preleo"} else "niños sin Preleo; donde no llegan a 100, todos (ver tabla).") + \
        (" Tiempo: el eje va de más lento (abajo) a más rápido (arriba)." if fam == "B" else "") + " Base LEEDUCA 1.0."
    import textwrap
    fig.text(.01, .01, "\n".join(textwrap.wrap(nota, 150)), ha="left", va="bottom", fontsize=7.5, color=G["tinta"])
    fig.tight_layout(rect=(0, .12, 1, .95))
    fig.savefig(os.path.join("figuras", f"Ficha_auto_{t}_F1_baremo_base10.png"), dpi=200, facecolor="white"); plt.close(fig)


def f2(t, nom, V):
    V = [v for v in V if num(v["AUC"]) == num(v["AUC"])]
    if not V:
        return False
    import re
    for v in V:
        m = re.search(r"a los ([0-9]+) años", v["criterio"]); v["_a"] = m.group(1) if m else "?"
    V.sort(key=lambda v: (num(v["desde"]), num(v["_a"])))
    fig, ax = plt.subplots(figsize=(max(6, 1.2 + .8 * len(V)), 4.2))
    x = range(len(V)); a = [num(v["AUC"]) for v in V]
    lo = [num(v["AUC"]) - num(v["IC_inf"]) for v in V]; hi = [num(v["IC_sup"]) - num(v["AUC"]) for v in V]
    ax.axhline(.5, linestyle=":", color=G["gris"])
    ax.errorbar(list(x), a, yerr=[lo, hi], fmt="o", color=G["azul"], ecolor=G["azul"], elinewidth=2, markersize=7, capsize=0)
    ax.set_xticks(list(x)); ax.set_xticklabels([f'{v["desde"]} → {v["_a"]} años' for v in V], rotation=30 if len(V) > 6 else 0, ha="right" if len(V) > 6 else "center")
    ax.set_ylim(min(.4, min(num(v["IC_inf"]) for v in V) - .02), 1); ax.set_ylabel("AUC (IC 95 %)")
    ax.set_title("Validez: " + nom); ejes(ax)
    fig.text(.99, .01, "Frente a la baja comprensión lectora posterior (≤ p25). n y casos en la tabla. Base LEEDUCA 1.0.", ha="right", va="bottom", fontsize=7.5, color=G["tinta"])
    fig.tight_layout(rect=(0, .04, 1, 1))
    fig.savefig(os.path.join("figuras", f"Ficha_auto_{t}_F2_validez_base10.png"), dpi=200, facecolor="white"); plt.close(fig)
    return True


if __name__ == "__main__":
    n1 = n2 = 0
    for d in sorted(glob.glob(os.path.join("datos", "agregados", "AUTO_*"))):
        t = os.path.basename(d)[5:]
        fi = lee(os.path.join(d, "0_Ficha.csv"))
        if not fi or not fi[0].get("fuente", "").startswith("base 1.0"):
            continue
        nom, pun, fam = fi[0]["tarea"], fi[0]["puntuacion"], fi[0]["familia"]
        B = lee(os.path.join(d, "5_Baremo_SIN.csv"))
        if B:
            f1(t, nom, pun, B, fam); n1 += 1
        if f2(t, nom, lee(os.path.join(d, "4c_Baja_comprension_posterior.csv"))):
            n2 += 1
    print("F1:", n1, " F2:", n2)
