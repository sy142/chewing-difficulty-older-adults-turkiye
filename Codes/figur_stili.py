import json
import logging
import math
import os
import sys
from pathlib import Path

import matplotlib

matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib import font_manager

KOK = Path(__file__).resolve().parents[1]
FONT_KLASORU = KOK / "Codes" / "fonts"
ETIKET = json.load(open(KOK / "Codes" / "etiketler.json", encoding="utf-8"))
sys.path.insert(0, str(KOK / "Codes"))

CM = 1 / 2.54
GEN_TAM = 17.4 * CM
GEN_METIN = 16.0 * CM
GEN_TEK = 8.5 * CM
YAZI = 7.5
YAZI_KUCUK = 7.0
YAZI_PANEL = 9.0
EN_KUCUK_YAZI = 7.0
# v1.1 (K138): hedef görsel genişlikleri 90, 140 ve 190 mm (tek sütun, 1,5 sütun, tam genişlik). Figürler 160 ve 174 mm genişlikte tasarlandı (en küçük yazı 7 pt);
# PNG ve TIFF tasarım değişmeden en küçük uygun hedef genişliğe (190 mm) ölçeklenir, dpi etiketi 600 kalır. Yazı ve çizgiler
# aynı oranda büyür; PDF vektör olduğu için tasarım boyutunda kalır. Ölçüler Results/denetim/figur_olcu_denetimi.csv'ye yazılır.
HEDEF_GEN_MM = (90.0, 140.0, 190.0)
RASTER_DPI = 600
OLCULER = []
CIZGI = 0.8
CIZGI_INCE = 0.5

ADAYLAR = {
    "A": {
        "font": "AtkinsonNextTab",
        "font_dosya": ["AtkinsonNextTab-Regular.ttf", "AtkinsonNextTab-SemiBold.ttf", "AtkinsonNextTab-Bold.ttf"],
        "murekkep": "#1E2124", "ikincil": "#555A60", "soluk": "#8C9198", "izgara": "#E4E6E8", "zemin": "#FFFFFF",
        "cigneme": {"1": "#DDDDDD", "2": "#FB9A29", "3": "#CC4C02", "4": "#662506"},
        "ciddi": "#993404", "ciddi_degil": "#BBBBBB",
        "dis": "#004488", "dis_acik_ton": "#6699CC", "bakim": "#882255", "bakim_acik_ton": "#CC6688",
        "kestirici": "#332288",
    },
    "B": {
        "font": "IBMSansTab",
        "font_dosya": ["IBMSansTab-Regular.ttf", "IBMSansTab-SemiBold.ttf", "IBMSansTab-Bold.ttf"],
        "murekkep": "#161616", "ikincil": "#525252", "soluk": "#8D8D8D", "izgara": "#E0E0E0", "zemin": "#FFFFFF",
        "cigneme": {"1": "#D9D9D9", "2": "#E3A857", "3": "#B5532A", "4": "#5B1F1A"},
        "ciddi": "#8E3A22", "ciddi_degil": "#B8B8B8",
        "dis": "#0072B2", "dis_acik_ton": "#56B4E9", "bakim": "#CC79A7", "bakim_acik_ton": "#E8B5D2",
        "kestirici": "#000000",
    },
    "C": {
        "font": "IBMSansTab",
        "font_dosya": ["IBMSansTab-Regular.ttf", "IBMSansTab-SemiBold.ttf", "IBMSansTab-Bold.ttf"],
        "murekkep": "#1E2124", "ikincil": "#555A60", "soluk": "#8C9198", "izgara": "#E4E6E8", "zemin": "#FFFFFF",
        "cigneme": {"1": "#DDDDDD", "2": "#FB9A29", "3": "#CC4C02", "4": "#662506"},
        "ciddi": "#993404", "ciddi_degil": "#BBBBBB",
        "dis": "#004488", "dis_acik_ton": "#6699CC", "bakim": "#CC6677", "bakim_acik_ton": "#EE99AA",
        "kestirici": "#1E2124",
        # v1.1 (K105): yol renkleri; bakım ve hizmet yolu mevcut bakım/diş renkleri. Beslenme (zeytin) ve iyi oluş (menekşe) renk körlüğü
        # simülasyonunda beş yol/çiğneme rengiyle en küçük ΔE'yi en büyük yapan orta açıklıktaki çift (bütün çiftler ≥ 18,5; Rapor K105)
        "beslenme": "#899603", "iyilik": "#7A6EC2", "saglik": "#555A60",
    },
}
SECILEN = os.environ.get("FIGUR_ADAY", "C")
S = ADAYLAR[SECILEN]
MUREKKEP = S["murekkep"]
IKINCIL = S["ikincil"]
SOLUK = S["soluk"]
IZGARA = S["izgara"]
ZEMIN = S["zemin"]
RENK_CIG = S["cigneme"]
RENK_CIDDI = S["ciddi"]
RENK_CIDDI_DEGIL = S["ciddi_degil"]
RENK_CIG3 = {"1": RENK_CIG["1"], "2": RENK_CIG["2"], "3": RENK_CIDDI}
RENK_DIS = S["dis"]
RENK_DIS_ACIK = S["dis_acik_ton"]
RENK_BAKIM = S["bakim"]
RENK_BAKIM_ACIK = S["bakim_acik_ton"]
RENK_KESTIRICI = S["kestirici"]
RENK_ESITLIK = {"cig_ciddi": RENK_CIDDI, "dis12": RENK_DIS, "dis_acik": RENK_DIS_ACIK}
CIZGI_ESITLIK = {"cig_ciddi": "-", "dis12": (0, (4, 1.6)), "dis_acik": (0, (1, 1.2))}
ISARET_BLOK = {"diet": "o", "care": "s", "services": "D", "wellbeing": "^"}
RENK_BESLENME = S.get("beslenme", "#899603")
RENK_IYILIK = S.get("iyilik", "#7A6EC2")
RENK_SAGLIK = S.get("saglik", IKINCIL)
RENK_YOL = {"care": RENK_BAKIM, "services": RENK_DIS, "diet": RENK_BESLENME, "wellbeing": RENK_IYILIK}


def ton(renk, oran):
    """Rengi beyazla karıştırır (oran = rengin payı)."""
    from matplotlib.colors import to_rgb
    r = to_rgb(renk)
    return tuple(oran * c + (1 - oran) * 1.0 for c in r)

EKSI = "−"
ENDASH = "–"


class FontDusmeHatasi(RuntimeError):
    pass


class _FontDenetci(logging.Handler):
    def emit(self, kayit):
        mesaj = kayit.getMessage()
        if "findfont" in mesaj and ("not found" in mesaj or "Generic family" in mesaj):
            raise FontDusmeHatasi(mesaj)


def font_yukle():
    for d in S["font_dosya"]:
        yol = FONT_KLASORU / d
        if not yol.exists():
            raise FontDusmeHatasi(f"Font dosyası yok: {yol}")
        font_manager.fontManager.addfont(str(yol))
    adlar = {f.name for f in font_manager.fontManager.ttflist}
    if S["font"] not in adlar:
        raise FontDusmeHatasi(f"{S['font']} matplotlib listesinde yok")
    logging.getLogger("matplotlib.font_manager").addHandler(_FontDenetci())
    logging.getLogger("matplotlib.font_manager").setLevel(logging.WARNING)
    plt.rcParams.update({
        "font.family": S["font"],
        "font.size": YAZI,
        "axes.unicode_minus": True,
        "mathtext.fontset": "custom",
        "mathtext.rm": S["font"],
        "mathtext.it": S["font"],
        "mathtext.bf": f"{S['font']}:bold",
        "pdf.fonttype": 42,
        "ps.fonttype": 42,
        "axes.edgecolor": IKINCIL,
        "axes.labelcolor": MUREKKEP,
        "axes.linewidth": CIZGI_INCE,
        "axes.spines.top": False,
        "axes.spines.right": False,
        "axes.titlesize": YAZI,
        "axes.labelsize": YAZI,
        "axes.prop_cycle": matplotlib.cycler(color=[MUREKKEP]),
        "xtick.color": IKINCIL,
        "ytick.color": IKINCIL,
        "xtick.labelcolor": MUREKKEP,
        "ytick.labelcolor": MUREKKEP,
        "xtick.labelsize": YAZI_KUCUK,
        "ytick.labelsize": YAZI_KUCUK,
        "xtick.major.width": CIZGI_INCE,
        "ytick.major.width": CIZGI_INCE,
        "xtick.major.size": 2.5,
        "ytick.major.size": 2.5,
        "legend.fontsize": YAZI_KUCUK,
        "legend.frameon": False,
        "figure.facecolor": ZEMIN,
        "axes.facecolor": ZEMIN,
        "savefig.facecolor": ZEMIN,
        "lines.linewidth": CIZGI,
        "lines.solid_capstyle": "butt",
        "svg.fonttype": "none",
    })
    eksik = [c for c in (EKSI, ENDASH, "≥", "×") if not _glif_var(c)]
    if eksik:
        raise FontDusmeHatasi(f"Fontta eksik karakter: {eksik}")


def _glif_var(karakter):
    from fontTools.ttLib import TTFont
    f = TTFont(FONT_KLASORU / S["font_dosya"][0])
    return ord(karakter) in f.getBestCmap()


def sayi(x, d=0):
    if x is None or (isinstance(x, float) and (math.isnan(x) or math.isinf(x))):
        return ""
    r = round(float(x), d)
    if r == 0:
        r = 0.0
    s = f"{abs(r):.{d}f}"
    tam, _, kes = s.partition(".")
    if len(tam) >= 4:  # APA 7: dört basamakta da binlik virgül (v1.1, K98)
        tam = f"{int(tam):,}"
    metin = tam + ("." + kes if kes else "")
    return (EKSI if r < 0 else "") + metin


def aralik(lo, hi, d=1):
    if round(lo, d) < 0 or round(hi, d) < 0:
        return f"{sayi(lo, d)} to {sayi(hi, d)}"
    return f"{sayi(lo, d)}{ENDASH}{sayi(hi, d)}"


def ga(e, lo, hi, d=1):
    return f"{sayi(e, d)} ({aralik(lo, hi, d)})"


class _SayiBicim(matplotlib.ticker.Formatter):
    def __init__(self, d):
        self.d = d

    def __call__(self, v, pos=None):
        d = self.d
        if d is None:
            d = 0
            konum = [x for x in self.locs if math.isfinite(x)]
            while d < 4 and any(abs(round(x, d) - x) > 1e-9 for x in konum):
                d += 1
        return sayi(v, d)


def eksen_bicim(ax, eksen="both", d=None):
    f = _SayiBicim(d)
    if eksen in ("x", "both"):
        ax.xaxis.set_major_formatter(f)
    if eksen in ("y", "both"):
        ax.yaxis.set_major_formatter(_SayiBicim(d))


def panel_etiketi(ax, harf, x=-0.02, y=1.02, ha="right"):
    ax.text(x, y, f"(${{\\mathbf{{{harf}}}}}$)", transform=ax.transAxes, fontsize=YAZI_PANEL, ha=ha, va="bottom", color=MUREKKEP)


def yazi_denetle(fig):
    fig.canvas.draw()
    rend = fig.canvas.get_renderer()
    fb = fig.bbox
    sorunlar = []
    cizilmeyen = set()
    for ax in fig.axes:
        for eksen in (ax.xaxis, ax.yaxis):
            cizilen = {id(lbl) for tk in eksen._update_ticks() for lbl in (tk.label1, tk.label2)}
            for tk in eksen.get_major_ticks() + eksen.get_minor_ticks():
                for lbl in (tk.label1, tk.label2):
                    if id(lbl) not in cizilen:
                        cizilmeyen.add(id(lbl))
    kutular = []
    boyutlar = []
    for t in fig.findobj(matplotlib.text.Text):
        if not t.get_visible() or not t.get_text().strip() or id(t) in cizilmeyen:
            continue
        boyutlar.append(t.get_fontsize())
        if t.get_fontsize() < EN_KUCUK_YAZI - 1e-6:
            sorunlar.append(f"küçük yazı {t.get_fontsize()} pt: {t.get_text()[:40]}")
        bb = t.get_window_extent(rend)
        if bb.x0 < fb.x0 - 1 or bb.x1 > fb.x1 + 1 or bb.y0 < fb.y0 - 1 or bb.y1 > fb.y1 + 1:
            sorunlar.append(f"figür dışına taşan yazı: {t.get_text()[:40]}")
        kutular.append((t.get_text().strip()[:30], bb))
    for i in range(len(kutular)):
        for j in range(i + 1, len(kutular)):
            a, b = kutular[i][1], kutular[j][1]
            kesisim_x = min(a.x1, b.x1) - max(a.x0, b.x0)
            kesisim_y = min(a.y1, b.y1) - max(a.y0, b.y0)
            if kesisim_x > 1 and kesisim_y > 1:
                sorunlar.append(f"üst üste binen yazılar: '{kutular[i][0]}' ve '{kutular[j][0]}'")
    for ax in fig.axes:
        lej = ax.get_legend()
        if lej is None or not lej.get_visible():
            continue
        lb = lej.get_window_extent(rend)
        for eksen in (ax.xaxis, ax.yaxis):
            for tk in eksen._update_ticks():
                for lbl in (tk.label1, tk.label2):
                    if lbl.get_visible() and lbl.get_text().strip():
                        tb = lbl.get_window_extent(rend)
                        if min(lb.x1, tb.x1) - max(lb.x0, tb.x0) > 1 and min(lb.y1, tb.y1) - max(lb.y0, tb.y0) > 1:
                            sorunlar.append(f"lejant eksen etiketinin üstünde: '{lbl.get_text()}'")
    if sorunlar and os.environ.get("FIGUR_DENETIM", "1") == "1":
        raise RuntimeError("; ".join(sorunlar))
    fig._en_kucuk_yazi = min(boyutlar) if boyutlar else None
    return sorunlar


def raster_olcu(fig):
    """v1.1 (K138): tasarım genişliği (mm), en küçük uygun hedef genişlik (mm) ve piksel genişliğini hedef × 600 dpi yapan kayıt dpi'si."""
    tasarim_mm = fig.get_figwidth() * 25.4
    uygun = [g for g in HEDEF_GEN_MM if g >= tasarim_mm - 0.05]
    if not uygun:
        raise RuntimeError(f"figür genişliği {tasarim_mm:.1f} mm, en büyük hedef genişlikten (190 mm) fazla")
    hedef_px = round(uygun[0] / 25.4 * RASTER_DPI)
    return tasarim_mm, uygun[0], (hedef_px + 0.5) / fig.get_figwidth()


def kaydet(fig, ad, klasor):
    import io
    from PIL import Image
    klasor = Path(klasor)
    klasor.mkdir(parents=True, exist_ok=True)
    yazi_denetle(fig)
    tasarim_mm, _, dpi_kayit = raster_olcu(fig)
    en_kucuk = fig._en_kucuk_yazi
    png = klasor / f"{ad}.png"
    pdf = klasor / f"{ad}.pdf"
    tif = klasor / f"{ad}.tiff"
    fig.savefig(png, dpi=dpi_kayit, metadata={"Software": None}, pil_kwargs={"dpi": (RASTER_DPI, RASTER_DPI)})
    fig.savefig(pdf, metadata={"Creator": None, "Producer": None, "CreationDate": None})
    fig.savefig(tif, dpi=dpi_kayit, pil_kwargs={"compression": "tiff_lzw", "dpi": (RASTER_DPI, RASTER_DPI)})
    plt.close(fig)
    # TIFF saydamlık kanalı olmadan (RGB): zemin opak beyaz, görünüm aynı
    im = Image.open(io.BytesIO(tif.read_bytes()))
    if im.mode == "RGBA":
        if im.getchannel("A").getextrema() != (255, 255):
            raise RuntimeError(f"{tif.name}: saydam piksel var, RGB'ye çevrilemez")
        im.convert("RGB").save(tif, compression="tiff_lzw", dpi=(RASTER_DPI, RASTER_DPI))
    sonuc = {str(p): None for p in (png, pdf, tif)}
    for p in (png, tif):
        with Image.open(p) as im:
            gx, gy = im.size
            dpi = float(im.info["dpi"][0])
            OLCULER.append({"dosya": str(p), "tasarim_genislik_mm": round(tasarim_mm, 1), "genislik_px": gx, "yukseklik_px": gy, "dpi": round(dpi, 1),
                            "genislik_mm": round(gx / dpi * 25.4, 1), "yukseklik_mm": round(gy / dpi * 25.4, 1),
                            "sikistirma": im.info.get("compression", "png (kayıpsız)"), "renk_modu": im.mode,
                            "en_kucuk_yazi_tasarim_pt": en_kucuk, "en_kucuk_yazi_nihai_pt": round(en_kucuk * (gx / dpi * 25.4) / tasarim_mm, 2)})
    return sonuc
