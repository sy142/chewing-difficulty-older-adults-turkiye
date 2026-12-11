import io
import posixpath
import re
import sys
import zipfile
from pathlib import Path

from openpyxl import load_workbook
from openpyxl.cell.rich_text import CellRichText, TextBlock
from openpyxl.cell.text import InlineFont

KALIP = re.compile(r"(_|\^|\*)\{([^}]*)\}")  # v1.1: *{...} italik
ILISKI = re.compile(r"<Relationship\b[^>]*/>")
BASLIK = re.compile(r"^(Table S?\d+[a-z]?\.)(.*)$", re.S)


def temiz_paket(dosya):
    giris = zipfile.ZipFile(dosya)
    adlar = set(giris.namelist())
    cikis = io.BytesIO()
    with zipfile.ZipFile(cikis, "w", zipfile.ZIP_DEFLATED) as z:
        for ad in giris.namelist():
            veri = giris.read(ad)
            if ad.endswith(".rels"):
                taban = posixpath.dirname(posixpath.dirname(ad))
                metin = veri.decode("utf-8")

                def tut(m):
                    hedef = re.search(r'Target="([^"]*)"', m.group(0)).group(1)
                    if 'TargetMode="External"' in m.group(0) or hedef.startswith("/"):
                        return m.group(0)
                    return m.group(0) if posixpath.normpath(posixpath.join(taban, hedef)) in adlar else ""

                veri = ILISKI.sub(tut, metin).encode("utf-8")
            z.writestr(ad, veri)
    cikis.seek(0)
    return cikis


def yazi(font, dikey=None, kalin=None, italik=None):
    return InlineFont(rFont=font.name, sz=font.sz, b=font.b if kalin is None else kalin, i=font.i if italik is None else italik, vertAlign=dikey)


def parcala(metin, font, kalin=None):
    parcalar = []
    son = 0
    for m in KALIP.finditer(metin):
        if m.start() > son:
            parcalar.append(TextBlock(yazi(font, kalin=kalin), metin[son:m.start()]))
        if m.group(1) == "*":
            parcalar.append(TextBlock(yazi(font, kalin=kalin, italik=True), m.group(2)))
        else:
            parcalar.append(TextBlock(yazi(font, "subscript" if m.group(1) == "_" else "superscript", kalin), m.group(2)))
        son = m.end()
    if son < len(metin):
        parcalar.append(TextBlock(yazi(font, kalin=kalin), metin[son:]))
    return parcalar


def zengin(metin, font):
    return CellRichText(parcala(metin, font))


def baslik(metin, font):
    m = BASLIK.match(metin)
    return CellRichText([TextBlock(yazi(font, kalin=True), m.group(1))] + parcala(m.group(2), font, False))


dosya = Path(sys.argv[1])
wb = load_workbook(temiz_paket(dosya), rich_text=True)
n = 0
nb = 0
for ws in wb.worksheets:
    h = ws["A1"]
    if isinstance(h.value, str) and BASLIK.match(h.value):
        h.value = baslik(h.value, h.font)
        nb += 1
    for satir in ws.iter_rows():
        for h in satir:
            if isinstance(h.value, str) and KALIP.search(h.value):
                h.value = zengin(h.value, h.font)
                n += 1
wb.save(dosya)
print(dosya.name, n, "hucrede alt/ust simge,", nb, "baslikta yalniz tablo numarasi kalin")
