# figuras_paleta_leeduca.py (Claude, 23/12/2026) · Pasa a la paleta LEEDUCA las figuras PNG antiguas (mar, coral, añil, ocre).
# Paleta confirmada por Juan Luis el 23/12/2026: #2689b7, #b7ba34, #e58713, #f1b115, #f5f4ef.
# No recalcula nada: cambia el tono de cada píxel en proporción a su intensidad y conserva formas, textos y transparencias.
# Las nueve figuras cuyo rótulo decía «rojo» se rotulan de nuevo con «naranja». Se ejecuta UNA vez sobre los originales
# (commit anterior a esta fecha); si una figura se vuelve a generar con sus datos, usar ya PAL_GRUPO de R/libro.R.
# Uso, desde la raíz del libro: python analisis/figuras_paleta_leeduca.py
import glob, os
import numpy as np
from PIL import Image, ImageDraw, ImageFont

h = lambda s: np.array([int(s[i:i + 2], 16) for i in (1, 3, 5)], float)
# (tono desde, hasta, croma mínimo, color antiguo, color nuevo)
MAPA = [(160, 210, 6, "#008FA3", "#2689B7"), (345, 360, 8, "#D64545", "#E58713"), (0, 17, 8, "#D64545", "#E58713"),
        (30, 55, 16, "#B07A10", "#F1B115"), (225, 285, 9, "#5E4FA2", "#7A7D1F"), (95, 160, 8, "#3E8E5A", "#B7BA34"),
        (285, 345, 8, "#B8527F", "#B8560A")]
FUENTE = "/usr/share/fonts/truetype/liberation/LiberationSans-Regular.ttf"
# figura: [(caja a borrar, texto, x, y, ancho original del texto)]
ROTULOS = {
    "Ficha_CF523_F1_baremo": [((320, 838, 1771, 880), "Bandas: P10–P90 y P25–P75; punto: mediana; raya naranja: p16. Referencia: niños SIN Preleo (todos los niños si no hay 100 SIN).", 1755, 841, "der")],
    "Ficha_TECLE_F1_baremo": [((320, 838, 1771, 880), "Bandas: P10–P90 y P25–P75; punto: mediana; raya naranja: p16. Referencia: niños SIN Preleo (todos los niños si no hay 100 SIN).", 1755, 841, "der")],
    "Ficha_TECLE_F4_papel_plataforma": [((140, 1378, 1417, 1470), "Proporción de acierto entre quienes alcanzan el ítem.\nr = 0.51 en 24 ítems; sin los ítems en naranja (15, 19), r = 0.99.\nEn naranja: casi nadie los acierta en la plataforma (probable clave errónea).", 149, 1380, "izq")],
    "Nivel_lector_F2_condicionado": [((10, 62, 1771, 105), "Línea naranja: P16 para ese nivel (bajo ella, alteración). Línea negra: mediana. Banda: P5–P25.", 17, 64, "izq")]}
for n, k in ((4, 62), (5, 273), (6, 317), (7, 137), (8, 135)):
    ROTULOS[f"Red_tareas_{n}_anios"] = [((40, 70, 1500, 104), f"Correlaciones parciales regularizadas (EBICglasso). {k} aristas; azul = positiva, naranja = negativa; grosor = intensidad; tamaño del nodo = fuerza.", 44, 75, "izq")]
TAM = {"Nivel_lector_F2_condicionado": 34, **{f"Red_tareas_{n}_anios": 22 for n in range(4, 9)}}


def recolorea(a):
    rgb = a[..., :3].astype(float); mx = rgb.max(-1); mn = rgb.min(-1); c = mx - mn
    r, g, b = rgb[..., 0], rgb[..., 1], rgb[..., 2]; d = np.where(c == 0, 1, c)
    H = np.where(mx == r, ((g - b) / d) % 6, np.where(mx == g, (b - r) / d + 2, (r - g) / d + 4)) * 60
    out = rgb.copy()
    for lo, hi, cmin, v, n in MAPA:
        m = (H >= lo) & (H <= hi) & (c >= cmin)
        if lo == 225: m &= (c >= 30) & (mx > 60) | (mx > 200)      # deja la tinta (#22223B) y sus bordes
        v, n = h(v), h(n)
        t = np.clip(c / (v.max() - v.min()), 0, 1)[..., None]
        out = np.where(m[..., None], rgb + t * (n - v), out)
    a = a.copy(); a[..., :3] = np.clip(out, 0, 255).round(); return a


if __name__ == "__main__":
    for f in sorted(glob.glob("figuras/*.png")):
        k = os.path.basename(f)[:-4]
        if k.startswith("Ficha_auto"): continue        # esas se regeneran con figuras_ficha_auto_base10.py
        im = Image.open(f); dpi = im.info.get("dpi"); im = im.convert("RGBA"); im = Image.fromarray(recolorea(np.array(im)))
        d = ImageDraw.Draw(im); fu = ImageFont.truetype(FUENTE, TAM.get(k, 25))
        for caja, txt, x, y, lado in ROTULOS.get(k, []):
            d.rectangle(caja, fill="white")
            if lado == "der": d.text((x, y), txt, font=fu, fill="black", anchor="ra")
            else: d.multiline_text((x, y), txt, font=fu, fill="black", spacing=2)
        im.convert("RGB").save(f, **({"dpi": dpi} if dpi else {})); print(k)
