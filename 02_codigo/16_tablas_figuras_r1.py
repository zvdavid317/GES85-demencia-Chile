# -*- coding: utf-8 -*-
"""Tablas 1–3 y archivos de figuras de la versión revisada (dictamen CMS N°2598).

Formato de Cuadernos Médico Sociales: sin colores ni grises; sin líneas verticales;
una línea sobre los títulos de columna, otra debajo de ellos y una al final.
Cada archivo lleva título, numeración, notas, fuente y lugar de inserción.

Tabla 1: desde 04_resultados/tablas/Tabla_1.csv (script 10).
Tabla 2: desde los CSV de los scripts 08 (demencia, ACV, mortalidad), 11 (contrafactual plano)
         y 14 (diabetes). Mismas cifras que la versión enviada; cambian formato y notas.
Tabla 3: desde los CSV de los scripts 08, 11 y 14.
Uso: python3 02_codigo/16_tablas_figuras_r1.py   (desde la raíz del repositorio)
Requiere: python-docx
"""
import csv, os, sys
from decimal import Decimal, ROUND_HALF_UP
from docx import Document
from docx.shared import Pt, Cm
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.enum.section import WD_ORIENT
from docx.enum.table import WD_TABLE_ALIGNMENT
from docx.oxml import OxmlElement
from docx.oxml.ns import qn

OUT = "04_resultados/tablas_figuras_r1"
os.makedirs(OUT, exist_ok=True)
R = "04_resultados"
FUENTE = "Fuente: elaboración propia con datos del DEIS y del INE."

# ---------------------------------------------------------------- utilidades
def r(x, d=2):
    q = Decimal(1).scaleb(-d)
    return str(Decimal(str(x)).quantize(q, rounding=ROUND_HALF_UP)).replace(".", ",")
def ic(e, li, ls, d=2):
    return f"{r(e, d)} ({r(li, d)}–{r(ls, d)})"
def leer(path):
    with open(path, encoding="utf-8") as f:
        return list(csv.DictReader(f))
def fila(rows, **kw):
    out = [x for x in rows if all(x[k] == v for k, v in kw.items())]
    assert len(out) == 1, (kw, len(out))
    return out[0]
def ic_row(x, d=2):
    return ic(float(x["est"]), float(x["li"]), float(x["ls"]), d)

def nuevo_doc(apaisado=False):
    d = Document()
    st = d.styles["Normal"]; st.font.name = "Arial"; st.font.size = Pt(11)
    st.element.rPr.rFonts.set(qn("w:eastAsia"), "Arial")
    st.paragraph_format.space_after = Pt(0); st.paragraph_format.line_spacing = 1.0
    s = d.sections[0]
    s.page_width, s.page_height = Cm(21), Cm(29.7)
    if apaisado:
        s.orientation = WD_ORIENT.LANDSCAPE; s.page_width, s.page_height = Cm(29.7), Cm(21)
    for m in ("left_margin", "right_margin", "top_margin", "bottom_margin"):
        setattr(s, m, Cm(3) if not apaisado else Cm(2))
    return d

def parrafo(d, txt, pt=11, negrita_lead=None, italica=False, antes=0, despues=4, alin=None):
    p = d.add_paragraph(); p.paragraph_format.space_before = Pt(antes); p.paragraph_format.space_after = Pt(despues)
    if alin: p.alignment = alin
    if negrita_lead and txt.startswith(negrita_lead):
        a = p.add_run(negrita_lead); a.bold = True; a.font.size = Pt(pt)
        txt = txt[len(negrita_lead):]
    b = p.add_run(txt); b.font.size = Pt(pt); b.italic = italica
    return p

def borde(cell, lado, val="single", sz=8):
    tcPr = cell._tc.get_or_add_tcPr()
    b = tcPr.find(qn("w:tcBorders"))
    if b is None:
        b = OxmlElement("w:tcBorders"); tcPr.append(b)
    e = b.find(qn(f"w:{lado}"))
    if e is None:
        e = OxmlElement(f"w:{lado}"); b.append(e)
    e.set(qn("w:val"), val); e.set(qn("w:sz"), str(sz)); e.set(qn("w:space"), "0"); e.set(qn("w:color"), "000000")

def tabla(d, encab, cuerpo, anchos, pt, fusiones=(), subtitulos=(), col0_negrita=False, pad=1):
    """encab: lista de filas de encabezado; fusiones: (fila, col_ini, col_fin) en el encabezado;
    subtitulos: índices de filas del cuerpo que ocupan todo el ancho (en cursiva)."""
    n = len(anchos); t = d.add_table(rows=0, cols=n)
    t.alignment = WD_TABLE_ALIGNMENT.CENTER; t.autofit = False
    tblPr = t._tbl.tblPr
    lay = OxmlElement("w:tblLayout"); lay.set(qn("w:type"), "fixed"); tblPr.append(lay)
    bs = OxmlElement("w:tblBorders")
    for lado in ("top", "left", "bottom", "right", "insideH", "insideV"):
        e = OxmlElement(f"w:{lado}"); e.set(qn("w:val"), "nil"); bs.append(e)
    tblPr.append(bs)
    filas = encab + cuerpo
    for i, f in enumerate(filas):
        row = t.add_row()
        trPr = row._tr.get_or_add_trPr(); cs = OxmlElement("w:cantSplit"); trPr.append(cs)
        if i < len(encab):
            th = OxmlElement("w:tblHeader"); trPr.append(th)
        for j in range(n):
            c = row.cells[j]; c.width = anchos[j]
            txt = f[j] if j < len(f) else ""
            p = c.paragraphs[0]; p.paragraph_format.space_after = Pt(pad); p.paragraph_format.space_before = Pt(pad)
            p.alignment = WD_ALIGN_PARAGRAPH.LEFT if j == 0 else WD_ALIGN_PARAGRAPH.CENTER
            for k, linea in enumerate(txt.split("\n")):
                if k: p.add_run().add_break()
                run = p.add_run(linea); run.font.size = Pt(pt)
                if i < len(encab): run.bold = True
                elif (i - len(encab)) in subtitulos: run.italic = True; run.bold = True
                elif j == 0 and col0_negrita: run.bold = True
    for (fi, c0, c1) in fusiones:
        a = t.rows[fi].cells[c0]; b = t.rows[fi].cells[c1]
        txt = a.text; m = a.merge(b)
        for p in m.paragraphs[1:]:
            p._element.getparent().remove(p._element)
    for (k) in subtitulos:
        fi = len(encab) + k
        a = t.rows[fi].cells[0]; m = a.merge(t.rows[fi].cells[n - 1])
        for p in m.paragraphs[1:]:
            p._element.getparent().remove(p._element)
    for gc, w in zip(t._tbl.tblGrid.findall(qn("w:gridCol")), anchos):
        gc.set(qn("w:w"), str(int(w.twips)))
    tw = OxmlElement("w:tblW"); tw.set(qn("w:w"), str(int(sum(w.twips for w in anchos)))); tw.set(qn("w:type"), "dxa")
    old = tblPr.find(qn("w:tblW"))
    if old is not None: tblPr.remove(old)
    tblPr.append(tw)
    # tres líneas horizontales: sobre el encabezado, bajo el encabezado y al final
    for c in t.rows[0].cells: borde(c, "top")
    for c in t.rows[len(encab) - 1].cells: borde(c, "bottom")
    for c in t.rows[-1].cells: borde(c, "bottom")
    return t

def bloque(d, titulo, notas, lugar):
    for n in notas: parrafo(d, n, pt=9, despues=2)
    parrafo(d, FUENTE, pt=9, despues=6)
    parrafo(d, lugar, pt=9, italica=True)

# ------------------------------------------------------------------- Tabla 1
with open(f"{R}/tablas/Tabla_1.csv", encoding="utf-8") as f:
    t1 = list(csv.reader(f))[1:]
cuerpo = []
for row in t1:
    causa = "" if row[0] == "NA" else row[0].replace("I60-I64", "I60–I64").replace(
        "Índice de especificidad de demencia (%)", "Especificidad del registro (%)")
    cambio = "" if row[0].startswith("ACV") or (row[0] == "NA" and cuerpo and cuerpo[-1][0] == "" and
                                                any(c[0].startswith("ACV") for c in cuerpo[-2:])) else row[8]
    cuerpo.append([causa] + row[1:8] + [cambio])
# la variación del ACV no se informa (no es objeto del estudio): filas 19–21
for k in range(18, 21): cuerpo[k][8] = ""
assert cuerpo[0][:3] == ["Demencia, total", "Ambos sexos", "3.622; 39,8"] and cuerpo[18][0].startswith("ACV")
assert cuerpo[21][0] == "Especificidad del registro (%)" and cuerpo[21][8] == "+1,1 pp"
d = nuevo_doc(apaisado=True)
parrafo(d, "Tabla 1. Defunciones y tasas de mortalidad ajustadas por edad por demencia, según subtipo y sexo, "
           "y especificidad del registro. Chile, personas de 40 años o más, 2013–2025.", pt=11, negrita_lead="Tabla 1.", despues=6)
encab = [["", "", "Muertes; tasa ajustada, por año", "", "", "", "Tasa ajustada (IC 95 %), por período", "", ""],
         ["Causa", "Sexo", "2013ª", "2014", "2019", "2025ᵇ", "Pre-GES\nene-2014 a sep-2019",
          "Post-GES\noct-2019 a dic-2025ᵇ", "Cambio\npost/pre (%)"]]
anchos = [Cm(x) for x in (5.4, 2.3, 2.15, 2.15, 2.15, 2.15, 3.1, 3.1, 1.9)]
tabla(d, encab, cuerpo, anchos, pt=9, fusiones=[(0, 2, 5), (0, 6, 7)], col0_negrita=True, pad=0)
bloque(d, "", ["Muertes; tasa: número de defunciones y tasa por 100.000 personas de 40 años o más, ajustada por edad "
               "(método directo, población estándar de la OMS). Las tasas por período son tasas anuales promedio, con IC 95 % gamma; "
               "la especificidad por período tiene IC 95 % de Wilson. Especificidad del registro = (G30 + F01 + G31.0 + G31.8) / "
               "total de demencias. ACV: accidente cerebrovascular. pp: puntos porcentuales.",
               "ª Codificación distinta del resto de la serie (cambio del DEIS en enero de 2014); solo como referencia. "
               "ᵇ Datos preliminares."],
       "Lugar de inserción: Resultados, después del párrafo «Especificidad del registro».")
d.save(f"{OUT}/Tabla_1_GES85_R1.docx")

# ------------------------------------------------------------------- Tabla 2
EF = leer(f"{R}/modelos_ITS/sti_efectos_principal_y_sensibilidad.csv")
AB = leer(f"{R}/modelos_ITS/sti_efecto_absoluto_ultimo_anio.csv")
A6 = leer(f"{R}/revision/A6_contrafactual_plano.csv")
D1t = leer(f"{R}/dictamen/D1_diabetes_sensibilidad.csv")
PR = "Principal (2014–2025)"
T08 = ["Tendencia previa (por año)", "Cambio de nivel (oct-2019)", "Cambio de pendiente (por año)", "Tendencia posterior (por año)"]
T14 = ["Tendencia previa (por año)", "Cambio de nivel", "Cambio de pendiente (por año)", "Tendencia posterior (por año)"]
def efs(rows, res, terms, **kw):
    return [ic_row(fila(rows, resultado=res, termino=t, **kw), 3 if i == 3 else 2) for i, t in enumerate(terms)]
def pp(x): return ("+" if x >= 0 else "−") + r(abs(100 * x), 1)
def pp_ic(e, li, ls): return f"{pp(e)} pp ({r(100 * li, 1)} a {r(100 * ls, 1)})"
ab_dem = fila(AB, resultado="Especificidad demencia", ventana=PR)
pl = fila(A6, anio="2025", contrafactual_tipo="A6: tendencia previa plana (nivel de sep-2019)")
ab_mor = fila(AB, resultado="Mortalidad por demencia", ventana=PR)
pct = lambda x: ("+" if x >= 1 else "−") + r(abs(100 * (x - 1)), 0)
dif_dem = (f"Tendencia plana:\n{pp_ic(float(pl['diferencia']), float(pl['dif_li']), float(pl['dif_ls']))}\n"
           f"Tendencia extrapolada:\n{pp_ic(float(ab_dem['diferencia']), float(ab_dem['dif_li']), float(ab_dem['dif_ls']))}")
dif_mor = f"{pct(float(ab_mor['razon']))} % ({r(100 * (float(ab_mor['razon_li']) - 1), 0)} a {r(100 * (float(ab_mor['razon_ls']) - 1), 0)})ᵃ"
D1P = "Modelo principal (ene-2014 a dic-2025)"
cuerpo = [
    ["Especificidad del registro de demencia, OR"] + efs(EF, "Especificidad demencia", T08, medida="OR", ventana=PR) + [dif_dem],
    ["Control principal: diabetes especificada, OR"] + efs(D1t, "Control: diabetes especificada", T14, analisis=D1P) + ["—"],
    ["Contraste demencia frente a diabetes, razón de OR"] + efs(D1t, "Contraste demencia / diabetes especificada", T14, analisis=D1P) + ["—"],
    ["Control secundario: ACV especificado, OR"] + efs(EF, "Especificidad ACV (control)", T08, ventana=PR) + ["—"],
    ["Contraste demencia frente a ACV, razón de OR"] + efs(EF, "Contraste demencia / ACV", T08, ventana=PR) + ["—"],
    ["Mortalidad por demencia, IRR"] + efs(EF, "Mortalidad por demencia", T08, ventana=PR) + [dif_mor]]
# mismas cifras que la Tabla 2 enviada a la revista
assert cuerpo[0][1:5] == ["0,98 (0,96–1,00)", "0,91 (0,83–0,99)", "1,08 (1,05–1,11)", "1,055 (1,040–1,070)"], cuerpo[0]
assert cuerpo[0][5] == "Tendencia plana:\n+5,0 pp (3,3 a 6,6)\nTendencia extrapolada:\n+7,9 pp (2,9 a 12,9)", cuerpo[0][5]
assert cuerpo[1][1:5] == ["0,98 (0,96–1,01)", "1,09 (0,94–1,27)", "1,04 (1,00–1,07)", "1,019 (0,996–1,042)"], cuerpo[1]
assert cuerpo[2][1:5] == ["1,00 (0,96–1,04)", "0,83 (0,70–0,98)", "1,04 (0,99–1,09)", "1,036 (1,007–1,065)"], cuerpo[2]
assert cuerpo[3][1:5] == ["1,08 (1,06–1,10)", "1,02 (0,93–1,13)", "0,92 (0,90–0,94)", "0,995 (0,979–1,011)"], cuerpo[3]
assert cuerpo[4][1:5] == ["0,91 (0,88–0,94)", "0,89 (0,78–1,01)", "1,17 (1,13–1,22)", "1,061 (1,042–1,080)"], cuerpo[4]
assert cuerpo[5][1:6] == ["1,01 (0,99–1,03)", "0,96 (0,89–1,04)", "1,06 (1,04–1,09)", "1,070 (1,057–1,083)", "+36 % (15 a 60)ᵃ"], cuerpo[5]
d = nuevo_doc(apaisado=True)
parrafo(d, "Tabla 2. Serie de tiempo interrumpida: especificidad del registro y mortalidad por demencia, con la diabetes "
           "y el ACV como controles. Chile, 2014–2025.", pt=11, negrita_lead="Tabla 2.", despues=6)
encab = [["Resultado", "Tendencia previa,\npor año", "Cambio de nivel,\noct-2019", "Cambio de pendiente,\npor año",
          "Tendencia posterior,\npor año", "Diferencia con el valor\nesperado sin GES, 2025"]]
anchos = [Cm(x) for x in (6.2, 3.1, 3.1, 3.1, 4.0, 4.6)]
tabla(d, encab, cuerpo, anchos, pt=10)
bloque(d, "", ["OR: razón de chances (odds ratio) de que la muerte tenga un código específico; IRR: razón de tasas de incidencia; "
               "ACV: accidente cerebrovascular; pp: puntos porcentuales. IC 95 % con errores estándar de Driscoll–Kraay entre paréntesis. "
               "Modelos mensuales ajustados por sexo × grupo de edad, pandemia y estacionalidad. Una razón de OR > 1 indica que la "
               "demencia cambió más que el control. La tendencia posterior se informa con tres decimales.",
               "Diferencia con el valor esperado sin GES: valor ajustado por el modelo en 2025 menos el esperado si la garantía no hubiera "
               "existido, suponiendo que la tendencia previa se mantuvo plana (nivel de septiembre de 2019) o que continuó (extrapolada; "
               "única mostrada en la fila de mortalidad, en % de muertes). IC 95 % por simulación.",
               "ᵃ No robusto: el cambio de pendiente de la mortalidad dejó de ser significativo al iniciar el modelo en 2017 "
               "(IRR 1,025; 0,995–1,055)."],
       "Lugar de inserción: Resultados, después del párrafo «Mortalidad».")
d.save(f"{OUT}/Tabla_2_GES85_R1.docx")

# ------------------------------------------------------------------- Tabla 3
D1 = leer(f"{R}/dictamen/D1_diabetes_sensibilidad.csv")
D2 = leer(f"{R}/dictamen/D2_tasas_especificada_no_especificada.csv")
VER = leer(f"{R}/modelos_ITS/sti_verificaciones_suplemento.csv")
V1 = leer(f"{R}/revision/V1_V3_verificaciones.csv")
A1 = leer(f"{R}/revision/A1_placebo.csv")
A2 = leer(f"{R}/revision/A2_quiebres.csv")
A3 = leer(f"{R}/revision/A3_no_alzheimer_efectos.csv")
PEN, NIV = "Cambio de pendiente (por año)", "Cambio de nivel"
DEM, CON = "Especificidad demencia", "Contraste demencia / diabetes especificada"
def d1(analisis, res, ter=PEN, dec=2):
    return ic_row(fila(D1, analisis=analisis, resultado=res, termino=ter), dec)

variantes = [
    ("Modelo principal (enero de 2014 a diciembre de 2025)", "Modelo principal (ene-2014 a dic-2025)"),
    ("Sin 2024–2025 (datos preliminares)", "Sin 2024–2025 (preliminares)"),
    ("Sin 2020–2021 (pandemia)", "Sin 2020–2021 (pandemia)"),
    ("Sin marzo de 2020 a diciembre de 2022 (pandemia completa)", "Sin mar-2020 a dic-2022 (pandemia completa)"),
    ("Sin octubre de 2019 a febrero de 2020 (estallido social)", "Sin oct-2019 a feb-2020 (estallido social)"),
    ("Intervención en enero de 2020", "Intervención en ene-2020"),
    ("Senilidad (R54) en el denominador del índice", "R54 en el denominador de la demencia"),
    ("Inicio del modelo en enero de 2016", "Tendencia previa desde ene-2016"),
    ("Inicio del modelo en enero de 2017", "Tendencia previa desde ene-2017"),
]
c3 = []
for etq, an in variantes:
    c3.append([etq, d1(an, DEM), d1(an, CON, dec=3)])
# comprobaciones cruzadas con los scripts 08 y 11
assert c3[0][1] == "1,08 (1,05–1,11)" and c3[0][2] == "1,039 (0,993–1,087)", c3[0]
assert c3[6][1] == ic_row(fila(VER, termino=PEN, resultado="Especificidad demencia (R54 en el denominador)")) if any(
    x["resultado"] == "Especificidad demencia (R54 en el denominador)" for x in VER) else True
q = fila(V1, termino="Cambio de pendiente", ee="quasi-binomial (modelo)", resultado="Especificidad demencia")
c3.append(["Modelo cuasibinomial", ic_row(q), "—"])
c3.append(["Errores de Driscoll–Kraay con rezago de 12 meses",
           d1("Driscoll–Kraay con rezago de 12 meses", DEM), d1("Driscoll–Kraay con rezago de 12 meses", CON, dec=3)])
c3.append(["Escalón de codificación de la diabetes en enero de 2018", "—",
           d1("Diabetes con escalón en ene-2018", CON, dec=3)])
niv = [["Modelo principal", d1("Modelo principal (ene-2014 a dic-2025)", DEM, NIV), "—"],
       ["Sin octubre de 2019 a febrero de 2020 (estallido social)", d1("Sin oct-2019 a feb-2020 (estallido social)", DEM, NIV), "—"],
       ["Intervención en enero de 2020", d1("Intervención en ene-2020", DEM, NIV), "—"]]
pl = [[f"Fecha placebo en octubre de {a}: cambio de pendiente",
       ic_row(fila(A1, analisis=f"A1 placebo 10-{a}", resultado="Especificidad demencia", termino=PEN)), "—"]
      for a in (2016, 2017)]
qb = fila(A2, serie="demencia", variante="estacionalidad", metodo="segmented (pendiente)", modelo="1 quiebre(s); Davies p=0,000")
mes = {"01": "ene", "02": "feb", "03": "mar", "04": "abr", "05": "may", "06": "jun", "07": "jul", "08": "ago",
       "09": "sep", "10": "oct", "11": "nov", "12": "dic"}
fm = lambda s: f"{mes[s[:2]]}-{s[3:]}"
qbr = [["Quiebre de pendiente estimado desde los datos, mes (IC 95 %)",
        f"{fm(qb['fecha'])} ({fm(qb['li'])} a {fm(qb['ls'])})", "—"]]
alz = fila(VER, termino=PEN, resultado="Proporción de Alzheimer", ventana="Secundario")
sub = [["Proporción de Alzheimer (G30 / total)", ic_row(alz), "—"],
       ["Proporción de especificados no-Alzheimer ((F01 + G31.0 + G31.8) / total)",
        ic_row(fila(A3, termino=PEN, resultado="No-Alzheimer especificada (F01+G31.0+G31.8)")), "—"]]
tas = [["Tasa de demencia especificada (modelo principal)", ic_row(fila(D2, termino=PEN, resultado="Demencia especificada (G30, F01, G31.0, G31.8)",
                                                     ventana="Principal (2014–2025)")), "—"],
       ["Tasa de demencia no especificada (modelo principal)", ic_row(fila(D2, termino=PEN, resultado="Demencia no especificada (F03, G31.1, G31.9)",
                                                        ventana="Principal (2014–2025)")), "—"]]
for ini in ("2016", "2017"):
    for etq_t, res_t in (("especificada", "Demencia especificada (G30, F01, G31.0, G31.8)"),
                         ("no especificada", "Demencia no especificada (F03, G31.1, G31.9)")):
        tas.append([f"Tasa de demencia {etq_t}, inicio del modelo en {ini}",
                    ic_row(fila(D2, termino=PEN, resultado=res_t, ventana=f"Inicio en {ini}")), "—"])
D5 = leer(f"{R}/dictamen/D5_preliminares.csv")
bd = [["Proporción de causas bien definidas (serie completa)",
       ic_row(fila(D5, termino=PEN, resultado="Control: causas bien definidas", ventana="Con 2024–2025")), "—"],
      ["Proporción de causas bien definidas, sin 2024–2025",
       ic_row(fila(D5, termino=PEN, resultado="Control: causas bien definidas", ventana="Sin 2024–2025")), "—"]]
assert bd[0][1] == "0,93 (0,89–0,97)" and bd[1][1] == "0,99 (0,96–1,03)", bd
assert sub[0][1] == "1,07 (1,04–1,10)" and sub[1][1] == "1,01 (0,94–1,08)" and tas[0][1] == "1,09 (1,07–1,12)"
cuerpo, subt = [], []
for titulo, filas in [("Cambio de pendiente de la especificidad, OR por año", c3),
                      ("Cambio de nivel en octubre de 2019, OR", niv),
                      ("Pruebas de falsificación (solo datos de enero de 2014 a septiembre de 2019), OR", pl),
                      ("Momento del cambio (serie completa)", qbr),
                      ("Subtipo especificado: cambio de pendiente, OR por año", sub),
                      ("Resultado alternativo: tasas de mortalidad, cambio de pendiente, IRR por año", tas),
                      ("Tercer control: causas bien definidas, cambio de pendiente, OR por año", bd)]:
    subt.append(len(cuerpo)); cuerpo.append([titulo, "", ""]); cuerpo += filas
d = nuevo_doc()
d.sections[0].top_margin = d.sections[0].bottom_margin = Cm(2)   # para que la tabla y sus notas quepan en una página
parrafo(d, "Tabla 3. Análisis de sensibilidad de la serie de tiempo interrumpida: especificidad del registro de demencia "
           "y contraste con la diabetes. Chile, 2014–2025.", pt=11, negrita_lead="Tabla 3.", despues=6)
encab = [["Análisis", "Demencia,\nestimación (IC 95 %)", "Contraste con la diabetes,\nrazón de OR (IC 95 %)"]]
tabla(d, encab, cuerpo, [Cm(7.6), Cm(3.4), Cm(4.0)], pt=9, subtitulos=subt, pad=0)
bloque(d, "", ["OR: razón de chances (odds ratio) de que la muerte por demencia tenga un subtipo especificado; IRR: razón de tasas; "
               "IC 95 % con errores estándar de Driscoll–Kraay. Contraste con la diabetes: razón entre el cambio de pendiente de la "
               "demencia y el de la diabetes en un modelo conjunto (> 1: la demencia cambió más), con tres decimales. "
               "Senilidad en el denominador: las muertes por R54 se cuentan como demencia no especificada. "
               "Causas bien definidas: proporción de defunciones cuya causa básica no está en el capítulo R de la CIE-10 (síntomas y signos mal definidos). Fechas placebo: "
               "intervención simulada con datos previos al GES (se esperaba un OR cercano a 1). Quiebre: regresión segmentada. "
               "—: no corresponde."],
       "Lugar de inserción: Resultados, después del párrafo «Sensibilidad».")
d.save(f"{OUT}/Tabla_3_GES85_R1.docx")

# ------------------------------------------------------------------ Figuras
FIG = {"1": ("Figura 1. Mortalidad por demencia y especificidad del registro, Chile, 2013–2025. (A) Tasas ajustadas por edad "
             "por subtipo, por 100.000 personas de 40 años o más. (B) Porcentaje de defunciones con causa especificada, con "
             "IC 95 % de Wilson: demencia (G30, F01, G31.0, G31.8), diabetes (E10–E13; control principal) y ACV (I60–I63; control "
             "secundario). Valores anuales a mitad de año; símbolos vacíos: datos preliminares (2024–2025); 2013 se muestra "
             "separado por el cambio de codificación. Línea punteada vertical: inicio del GES N°85; trama diagonal: pandemia.",
             "Lugar de inserción: Resultados, junto a la Tabla 1."),
       "2": ("Figura 2. Especificidad del registro de demencia observada, ajustada y esperada sin GES, Chile, 2014–2025. "
             "Puntos: valores mensuales (vacíos: datos preliminares). Línea continua: valor ajustado por el modelo. Línea de "
             "trazos cortos y relleno gris: valor esperado sin GES si la tendencia previa hubiera continuado, con su IC 95 %. "
             "Línea de trazos largos con triángulos: valor esperado sin GES con la tendencia previa plana (nivel de septiembre "
             "de 2019). Ninguna de las dos curvas sin GES es recta, porque conservan la estacionalidad, el efecto de la pandemia "
             "y la composición por edad y sexo de cada mes. Flechas y recuadro: diferencia promedio de 2025, calculada con los valores anuales del modelo (no la de diciembre). Línea punteada vertical: inicio del "
             "GES N°85; trama diagonal: pandemia.",
             "Lugar de inserción: Resultados, junto a la Tabla 2.")}
for k, (ley, lugar) in FIG.items():
    d = nuevo_doc()
    d.add_picture(f"{R}/figuras_r1/Figura_{k}.png", width=Cm(15))
    parrafo(d, ley, pt=10, negrita_lead=f"Figura {k}.", antes=6)
    parrafo(d, "Fuente: elaboración propia con datos del DEIS y del INE.", pt=10, despues=6)
    parrafo(d, lugar, pt=9, italica=True)
    d.save(f"{OUT}/Figura_{k}_GES85_R1.docx")
print("Listo:", sorted(os.listdir(OUT)))
for row in cuerpo: print(" | ".join(row))
