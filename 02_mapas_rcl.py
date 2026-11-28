# -*- coding: utf-8 -*-
"""
02_mapas_rcl.py
-------------------------------------------------------------------------------
Mapas por categorías (análisis foliar, suelo y raíces) en ArcGIS Pro a partir
de los shapefiles *_rcl.shp que genera 01_cleanShapefile_v2.R.


-------------------------------------------------------------------------------
"""
import os
import re
import unicodedata

import openpyxl

try:
    import arcpy
except ImportError:  # permite probar las funciones puras fuera de ArcGIS Pro
    arcpy = None

# =============================================================================
# CONFIGURACIÓN
# =============================================================================
ROOT = r"C:\Users\chern\OneDrive\ALIA2\Proyectos\Banano\GIS_Automatizacion_Mapas"
EXCEL = os.path.join(ROOT, "Bdatos_Automatizacion_v2.xlsx")
SALIDA = os.path.join(ROOT, "maps")
APRX = "CURRENT"          # proyecto abierto en ArcGIS Pro

FECHA = "Octubre 2026"  # va en el título
FECHA_CORTA = "Oct2026"   # va en el nombre del archivo
PNG = False               # True = exporta también PNG
RESOLUCION = 300

# Una fila por hacienda: (prefijo del archivo, nombre del layout, nombre de la capa _rcl)
HACIENDAS = [
    ("SA", "Layout", "Categorías"),
    # ("Raq", "Layout_Raquelita", "Categorías"),
    # ("DF",  "Layout_DF",        "Categorías"),
]

# Campo numérico del shapefile: (título sin fecha, código para el nombre del archivo)
VARIABLES = {
    # Foliar
    "N":  ("N (%) foliar",   "Nfol"),
    "P":  ("P (%) foliar",   "Pfol"),
    "K":  ("K (%) foliar",   "Kfol"),
    "Ca": ("Ca (%) foliar",  "Cafol"),
    "Mg": ("Mg (%) foliar",  "Mgfol"),
    "S":  ("S (%) foliar",   "Sfol"),
    "Zn": ("Zn (ppm) foliar", "Znfol"),
    "Cu": ("Cu (ppm) foliar", "Cufol"),
    "Fe": ("Fe (ppm) foliar", "Fefol"),
    "Mn": ("Mn (ppm) foliar", "Mnfol"),
    "B":  ("B (ppm) foliar",  "Bfol"),
    # Suelo
    "pH_sue":  ("pH suelo",                  "pHsue"),
    "CE_sue":  ("CE (dS/m) suelo",           "CEsue"),
    "K_sue":   ("K (meq/100g ss) suelo",     "Ksue"),
    "Ca_sue":  ("Ca (meq/100g ss) suelo",    "Casue"),
    "Mg_sue":  ("Mg (meq/100g ss) suelo",    "Mgsue"),
    "P_sue":   ("P (ppm) suelo",             "Psue"),
    "S_sue":   ("S (ppm) suelo",             "Ssue"),
    "Zn_sue":  ("Zn (ppm) suelo",            "Znsue"),
    "Cu_sue":  ("Cu (ppm) suelo",            "Cusue"),
    "Fe_sue":  ("Fe (ppm) suelo",            "Fesue"),
    "Mn_sue":  ("Mn (ppm) suelo",            "Mnsue"),
    "B_sue":   ("B (ppm) suelo",             "Bsue"),
    "MO_sue":  ("Materia Orgánica (%)",      "MO"),
    "PSI_sue": ("PSI (%) suelo",             "PSIsue"),
    # Raíces y nematodos (solo Delia Francia)
    "RT":  ("Raíces totales (g/planta)",        "RT"),
    "RVT": ("Raíces Vivas totales (g/planta)",  "RVT"),
    "RV":  ("Raíces Vivas (%)",                 "RV"),
    "RS":  ("Radopholus similis/100g raíces",   "RS"),
}

# Nombres cortos del shapefile -> nombre de la variable en las hojas Rango_*
ALIAS = {"RT": "raices_totales", "RVT": "raices_vivas_totales",
         "RV": "raices_vivas", "RS": "radopholus_similis"}
HOJAS_SUE = ("Rango_pH", "Rango_CE", "Rango_PSI")   # en el Excel no llevan _sue


# =============================================================================
# FUNCIONES PURAS (no dependen de arcpy)
# =============================================================================
def nrml(texto):
    """'Raíces Vivas totales' -> 'raices_vivas_totales'."""
    txt = unicodedata.normalize("NFKD", str(texto)).encode("ascii", "ignore").decode()
    return "_".join(txt.split()).lower()


def limpiar_rango(texto):
    """'<0.5' -> '< 0.5' ; '2.25 -  2.5' -> '2.25 - 2.5'."""
    txt = " ".join(str(texto).split())
    txt = re.sub(r"^([<>])\s*", r"\1 ", txt)
    return re.sub(r"\s*-\s*", " - ", txt)


def leer_rangos(ruta=EXCEL):
    """{clave_variable: [(categoria, (r, g, b), rango), ...]} en el orden del Excel."""
    wb = openpyxl.load_workbook(ruta, data_only=True, read_only=True)
    rangos = {}
    for hoja in wb.sheetnames:
        if not hoja.startswith("Rango_") or hoja == "Rango_3vbajo":
            continue
        filas = list(wb[hoja].iter_rows(values_only=True))
        enc = filas[0]
        for j in range(3, len(enc)):
            if enc[j] is None:
                continue
            clave = nrml(enc[j]) + ("_sue" if hoja in HOJAS_SUE else "")
            clases = []
            for f in filas[1:]:
                if f[0] is None or j >= len(f) or f[j] is None:
                    continue
                hx = str(f[2]).strip().lstrip("#")
                rgb = tuple(int(hx[i:i + 2], 16) for i in (0, 2, 4))
                clases.append((" ".join(str(f[0]).split()), rgb, limpiar_rango(f[j])))
            rangos[clave] = clases
    return rangos


def campo_rcl(campo):
    """Nombre del campo categórico en el .shp (límite de 10 caracteres)."""
    return "PSI_s_rcl" if campo == "PSI_sue" else campo + "_rcl"


def clave_rango(campo):
    return ALIAS.get(campo, nrml(campo))


# =============================================================================
# FUNCIONES ARCPY
# =============================================================================
def buscar_capa(aprx, layout, capa):
    lyt = aprx.listLayouts(layout)
    if not lyt:
        raise ValueError(f"No existe el layout '{layout}'.")
    lyt = lyt[0]
    mf = lyt.listElements("MAPFRAME_ELEMENT")[0]
    lyr = mf.map.listLayers(capa)
    if not lyr:
        raise ValueError(f"La capa '{capa}' no está en el mapa '{mf.map.name}'.")
    return lyt, lyr[0]


def simbologia(lyr, campo, clases):
    """Valores únicos sobre <campo>_rcl con colores y etiquetas del Excel."""
    crl = campo_rcl(campo)
    info = {c: (rgb, f"{rng} ({c})") for c, rgb, rng in clases}
    orden = [c for c, _, _ in clases]

    sym = lyr.symbology
    sym.updateRenderer("SimpleRenderer")       # fuerza a regenerar las clases
    sym.updateRenderer("UniqueValueRenderer")
    sym.renderer.fields = [crl]
    for grp in sym.renderer.groups:
        for itm in grp.items:
            val = itm.values[0][0]
            if val in info:
                rgb, etq = info[val]
                itm.symbol.color = {"RGB": [*rgb, 100]}
                itm.symbol.outlineColor = {"RGB": [0, 0, 0, 100]}
                itm.symbol.outlineWidth = 0.5
                itm.label = etq
    lyr.symbology = sym

    # CIM: orden Muy Bajo -> Muy Alto, encabezado y sin <all other values>
    cim = lyr.getDefinition("V3")
    cim.renderer.useDefaultSymbol = False
    for grp in cim.renderer.groups:
        grp.heading = "Categorías"
        fuera = [c.values[0].fieldValues[0] for c in grp.classes
                 if c.values[0].fieldValues[0] not in info]
        if fuera:
            print(f"   aviso {crl}: valores sin rango en el Excel (no se dibujan): {fuera}")
        grp.classes = sorted([c for c in grp.classes if c.values[0].fieldValues[0] in info],
                             key=lambda c: orden.index(c.values[0].fieldValues[0]))
    lyr.setDefinition(cim)


def histograma(lyt, lyr, campo, titulo):
    """Cambia el campo y los títulos del histograma del chart frame. True si lo encontró."""
    cim_lyr = lyr.getDefinition("V3")
    uri = cim_lyr.uRI
    frames = [e for e in lyt.getDefinition("V3").elements
              if type(e).__name__ == "CIMChartFrame" and e.mapMemberURI == uri]
    if not frames:
        return False
    charts = [c for c in (cim_lyr.charts or []) if c.name == frames[0].chartName]
    ok = False
    for chart in charts[:1]:
        for s in chart.series:
            if type(s).__name__ == "CIMChartHistogramSeries":
                s.fields = [campo]
                ok = True
        gp = chart.generalProperties
        gp.title, gp.useAutomaticTitle, gp.showTitle = f"Distribución de {titulo}", False, True
        for i, ax in enumerate(chart.axes or []):
            for prop in ("calculateAutomaticMinimum", "calculateAutomaticMaximum"):
                if hasattr(ax, prop):
                    setattr(ax, prop, True)
            if i == 0:
                ax.title, ax.useAutomaticTitle = titulo, False
    lyr.setDefinition(cim_lyr)
    return ok


def leyenda(lyt, lyr):
    """Muestra nombre de capa (= título) y encabezado ('Categorías')."""
    uri = lyr.getDefinition("V3").uRI
    cim = lyt.getDefinition("V3")
    for e in cim.elements:
        if type(e).__name__ == "CIMLegend":
            for it in e.items:
                if it.layer == uri:
                    it.showLayerName, it.showHeading = True, True
    lyt.setDefinition(cim)


def crear_mapas(prefijo, layout, capa, variables=None, rangos=None, aprx=None):
    """Todos los mapas de una hacienda. Devuelve {campo: error}."""
    aprx = aprx or arcpy.mp.ArcGISProject(APRX)
    rangos = rangos or leer_rangos()
    os.makedirs(SALIDA, exist_ok=True)
    lyt, lyr = buscar_capa(aprx, layout, capa)
    campos = {f.name for f in arcpy.ListFields(lyr)}
    original = lyr.getDefinition("V3")           # para dejar la plantilla como estaba
    errores = {}
    print(f"== {prefijo} ({layout} / {capa})")
    try:
        for campo in (variables or VARIABLES):
            titulo, codigo = VARIABLES[campo]
            if campo not in campos or campo_rcl(campo) not in campos:
                print(f"   salta {campo}: no está en la capa")
                continue
            try:
                simbologia(lyr, campo, rangos[clave_rango(campo)])
                hst = histograma(lyt, lyr, campo, titulo)
                lyr.name = f"{titulo} - {FECHA}"
                leyenda(lyt, lyr)
                base = os.path.join(SALIDA, f"{prefijo}_{codigo}_{FECHA_CORTA}")
                lyt.exportToPDF(base + ".pdf", resolution=RESOLUCION, georef_info=True,
                                layers_attributes="LAYERS_AND_ATTRIBUTES")
                if PNG:
                    lyt.exportToPNG(base + ".png", resolution=RESOLUCION)
                print(f"   OK  {campo:<8} histograma={'sí' if hst else 'NO ENCONTRADO'} -> {base}.pdf")
            except Exception as e:      # una variable mala no detiene las demás
                errores[campo] = str(e)
                print(f"   ERR {campo}: {e}")
    finally:
        lyr.setDefinition(original)
    return errores


# =============================================================================
if __name__ == "__main__" and arcpy is not None:
    proyecto = arcpy.mp.ArcGISProject(APRX)
    tabla = leer_rangos()
    # Prueba con una sola variable:
    crear_mapas(*HACIENDAS[0], variables=["N"], rangos=tabla, aprx=proyecto)
    # Todas las variables y haciendas:
    # for h in HACIENDAS:
    #     crear_mapas(*h, rangos=tabla, aprx=proyecto)
#git 
