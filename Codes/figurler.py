import csv
import json
import sys
import textwrap
from pathlib import Path

import numpy as np
import pandas as pd

KOK = Path(__file__).resolve().parents[1]
sys.path.insert(0, str(KOK / "Codes"))
import figur_stili as st

import matplotlib.pyplot as plt
from matplotlib.lines import Line2D
from matplotlib.patches import Patch

FV = KOK / "R_Data ve Python Data" / "figur_verileri"
FIG = KOK / "Figures"
FIG_S = FIG / "Supplementary"
EK = {r["oge_kimligi"]: r["nihai_no"] for r in csv.DictReader(open(KOK / "Codes" / "ek_numaralari.csv", encoding="utf-8"))}
if len(set(EK.values())) != len(EK):
    raise SystemExit("Codes/ek_numaralari.csv: nihai numaralar tekil değil")


def ek_dosya(k):
    return EK[k].replace(" ", "")
E = st.ETIKET
DENETIM = []


def oku(ad, **kw):
    yol = FV / ad
    if not yol.exists():
        return None
    return pd.read_csv(yol, **kw)


def kayit(fig, ad, klasor):
    sonuc = st.kaydet(fig, ad, klasor)
    for k, v in sonuc.items():
        DENETIM.append({"dosya": str(Path(k).relative_to(KOK)), "ust_veri": v})


def nokta_ciz(ax, x, y, lo, hi, renk, isaret="o", dolu=True, boyut=3.6, kenar=None, cizgi_renk=None):
    ax.plot([lo, hi], [y, y], color=cizgi_renk or renk, lw=st.CIZGI, solid_capstyle="butt", zorder=2)
    ax.plot(x, y, isaret, ms=boyut, color=renk if dolu else "white", mec=kenar or renk, mew=0.7, zorder=3)


def sonuc_kisa(s):
    return E["sonuclar"][s]["kisa"].replace("^{2}", "²")


def _kutu(ax, x0, ust, gen, baslik, satirlar, renk, dolgu, alt_baslik=None, sar=34, baslik_renk=None, alt=None, kalin=(), rozet=None):
    """Şema kutusu: kalın başlık + satırlar; (x0, y0, x1, y1) döndürür. Koordinatlar figür oranı. alt: kutunun en az uzanacağı alt sınır.
    kalin: kalın yazılacak maddeler (birincil sonuçlar); rozet: kutunun sağ alt köşesinde kısa etiket (düzeltme kümesi; v1.1)."""
    from matplotlib.patches import FancyBboxPatch
    H = ax.figure.get_size_inches()[1] * 72
    sat = 1.32 * st.YAZI / H
    ic = 0.55 * sat
    metin = [("b", t, False) for t in textwrap.wrap(baslik, sar, break_on_hyphens=False)]
    if alt_baslik:
        metin += [("i", t, False) for t in textwrap.wrap(alt_baslik, sar + 4, break_on_hyphens=False)]
    for i, s in enumerate(satirlar):
        parca = textwrap.wrap(s, sar, break_on_hyphens=False)
        metin += [("n" if j == 0 else "d", t, s in kalin) for j, t in enumerate(parca)]
    yuk = 2 * ic + sat * len(metin) + (0.25 * sat if satirlar else 0) + (1.45 * sat if rozet else 0)
    if alt is not None and ust - alt > yuk:
        yuk = ust - alt
    y0 = ust - yuk
    ax.add_patch(FancyBboxPatch((x0, y0), gen, yuk, boxstyle="round,pad=0,rounding_size=0.012", transform=ax.transAxes,
                                facecolor=dolgu, edgecolor=renk, lw=st.CIZGI, zorder=2, mutation_aspect=1 / ax.figure.get_size_inches()[1] * ax.figure.get_size_inches()[0]))
    y = ust - ic - 0.5 * sat
    xm = x0 + 0.045 * gen
    for i, (tur, t, kl) in enumerate(metin):
        if tur == "b":
            ax.text(xm, y, t, ha="left", va="center", fontsize=st.YAZI, fontweight="bold", color=baslik_renk or renk, transform=ax.transAxes, zorder=3)
        elif tur == "i":
            ax.text(xm, y, t, ha="left", va="center", fontsize=st.YAZI_KUCUK, fontstyle="italic", color=st.IKINCIL, transform=ax.transAxes, zorder=3)
        else:
            if tur == "n" and metin[i - 1][0] in ("b", "i"):
                y -= 0.25 * sat
            on = "• " if tur == "n" else "   "
            ax.text(xm, y, on + t, ha="left", va="center", fontsize=st.YAZI_KUCUK, fontweight="bold" if kl else "normal", color=st.MUREKKEP, transform=ax.transAxes, zorder=3)
        y -= sat
    if rozet:
        ax.text(x0 + gen - 0.045 * gen, y0 + ic + 0.45 * sat, rozet, ha="right", va="center", fontsize=st.YAZI_KUCUK, fontweight="semibold", color=st.MUREKKEP,
                transform=ax.transAxes, zorder=3, bbox=dict(boxstyle="round,pad=0.28,rounding_size=0.5", facecolor="white", edgecolor=st.MUREKKEP, lw=st.CIZGI_INCE))
    return (x0, y0, x0 + gen, ust)


def _ok(ax, p0, p1, renk=None, kesik=False, cift=False, lw=None, baglanti="arc3"):
    from matplotlib.patches import FancyArrowPatch
    ok = FancyArrowPatch(p0, p1, transform=ax.transAxes, arrowstyle="<|-|>" if cift else "-|>", mutation_scale=8, lw=lw or st.CIZGI,
                         color=renk or st.MUREKKEP, linestyle=(0, (3, 2)) if kesik else "-", shrinkA=1.5, shrinkB=1.5, connectionstyle=baglanti, zorder=4)
    ax.add_patch(ok)


def figur1():
    """v1.1 (K105); v1.1 (K116): kavramsal model ve düzeltme stratejisi (DAG mantığında şema). Parantezler kaldırıldı;
    düzeltilen düğümler kutu etiketiyle işaretli (sosyodemografik "Model 1 · Model 2", sağlık durumu "Model 2"; çiğneme kutusunda işaret yok).
    Sağdaki iki ok çerçevenin dikey ortasındaki tek giriş noktasına gider; çerçeve belirgin; sol kutu içeriğe göre; birincil sonuçlar kalın.
    Kesik çizgi oksuz (nedensel ok değil; üç yapı altyazıda). Metin etiketler.json 'dag' bölümünden."""
    from matplotlib.patches import FancyBboxPatch
    D = E["dag"]
    fig = plt.figure(figsize=(st.GEN_TAM, 8.7 * st.CM))
    ax = fig.add_axes([0, 0, 1, 1])
    ax.set_axis_off()
    ax.set_xticks([])
    ax.set_yticks([])
    ust_sinir = 0.905
    birincil = {D["bakim_icerik"][0], D["hizmet_icerik"][0]}
    # sağ: yollar (kapsayıcı çerçeve içinde)
    yx0, ygen = 0.695, 0.29
    kutular = []
    y = ust_sinir
    for k, rk in [("bakim", "care"), ("hizmet", "services"), ("beslenme", "diet"), ("iyilik", "wellbeing")]:
        b = _kutu(ax, yx0, y, ygen, D[f"{k}_baslik"], D[f"{k}_icerik"], st.RENK_YOL[rk], st.ton(st.RENK_YOL[rk], 0.10), sar=40, kalin=birincil)
        kutular.append(b)
        y = b[1] - 0.02
    kx0, kx1, ky0, ky1 = yx0 - 0.02, yx0 + ygen + 0.01, kutular[-1][1] - 0.022, ust_sinir + 0.022
    ax.add_patch(FancyBboxPatch((kx0, ky0), kx1 - kx0, ky1 - ky0, boxstyle="round,pad=0,rounding_size=0.016", transform=ax.transAxes,
                                facecolor=st.ton(st.SOLUK, 0.07), edgecolor=st.IKINCIL, lw=st.CIZGI, zorder=1))
    ym = (ky0 + ky1) / 2
    # orta: çiğneme (üstte) ve sağlık durumu (altta; alt kenarı çerçeveyle hizalı)
    cg = _kutu(ax, 0.335, ym + 0.33, 0.245, D["cig_baslik"], [], st.RENK_CIDDI, st.ton(st.RENK_CIDDI, 0.14), alt_baslik=D["cig_alt"], sar=30)
    sg_ust = ky0 + (1.1 + 1 + 3 + 0.25 + 1.45) * 1.32 * st.YAZI / (fig.get_size_inches()[1] * 72)
    sg = _kutu(ax, 0.335, sg_ust, 0.245, D["saglik_baslik"], D["saglik_icerik"], st.RENK_SAGLIK, st.ton(st.SOLUK, 0.16), sar=34, baslik_renk=st.MUREKKEP, rozet=D["model2"])
    # sol: sosyodemografik (içeriğe göre; Model 1 · Model 2 etiketi)
    so = _kutu(ax, 0.012, ust_sinir, 0.205, D["sosyo_baslik"], D["sosyo_icerik"], st.MUREKKEP, st.ton(st.SOLUK, 0.16), sar=30, baslik_renk=st.MUREKKEP, rozet=D["model1"])
    cy = (cg[1] + cg[3]) / 2
    sy = (sg[1] + sg[3]) / 2
    # sosyodemografik -> çiğneme (yatay); sosyodemografik -> sağlık durumu (alt kenardan inen dirsek)
    _ok(ax, (so[2], cy), (cg[0], cy))
    sx = so[0] + 0.5 * (so[2] - so[0])
    ax.plot([sx, sx], [so[1], sy], color=st.IKINCIL, lw=st.CIZGI, transform=ax.transAxes, zorder=4, solid_capstyle="butt")
    _ok(ax, (sx - 0.0008, sy), (sg[0], sy), renk=st.IKINCIL)
    # sosyodemografik -> yollar (kutunun sağ üst köşesinden çerçevenin üst kenarına kısa dirsek)
    yol_y = ky1 + 0.04
    ux = so[2] - 0.035
    gx = kx0 + 0.07
    ax.plot([ux, ux, gx], [so[3], yol_y, yol_y], color=st.MUREKKEP, lw=st.CIZGI, transform=ax.transAxes, zorder=4, solid_joinstyle="miter")
    _ok(ax, (gx, yol_y), (gx, ky1))
    # çiğneme -> yollar; sağlık durumu -> yollar: çerçevenin dikey ortasında tek giriş noktası
    _ok(ax, (cg[2], cy), (kx0, ym + 0.008), renk=st.RENK_CIDDI, lw=1.3)
    _ok(ax, (sg[2], sy), (kx0, ym - 0.008), renk=st.IKINCIL)
    # çiğneme — sağlık durumu (kesik, oksuz: nedensel ok değil)
    ox = cg[0] + 0.30 * (cg[2] - cg[0])
    ax.plot([ox, ox], [cg[1] - 0.006, sg[3] + 0.006], color=st.IKINCIL, lw=st.CIZGI, ls=(0, (3, 2)), transform=ax.transAxes, zorder=4)
    ax.text(ox + 0.014, (cg[1] + sg[3]) / 2, "\n".join(textwrap.wrap(D["ortak_ok"], 20, break_on_hyphens=False)), ha="left", va="center", fontsize=st.YAZI_KUCUK,
            fontstyle="italic", color=st.IKINCIL, transform=ax.transAxes)
    kayit(fig, "Figure1", FIG)
    return "Figure 1 çizildi"


def figur2():
    """v1.1: eski Figure 1a ve 1b. v1.1 (K117): panel (b) yalnız şiddetli çiğneme güçlüğünün yoğunlaşma eğrisi (diş ziyareti
    eğrisi, indeksi ve HI ek tabloda); elle yerleşim: panel harfleri aynı yükseklikte, panel (b)'nin üst kenarı panel (a)'nın ilk çubuğuyla hizalı,
    panel (b) büyütüldü, lejant panelin içinde (eğrinin altındaki boş köşe)."""
    a = oku("fig1a_cigneme_dagilimi.csv", dtype={"grup": str, "cig3": str})
    b = oku("fig1b_yogunlasma_egrileri.csv")
    if a is None or b is None:
        return "Figure 2: veri yok"
    W, H = st.GEN_TAM, 9.4 * st.CM
    fig = plt.figure(figsize=(W, H))
    a_x0, a_x1, a_y0, a_y1 = 0.262, 0.575, 0.135, 0.865
    ax_a = fig.add_axes([a_x0, a_y0, a_x1 - a_x0, a_y1 - a_y0])
    satirlar = [("gelir5", g, E["gelir5"][g]) for g in ["1", "2", "3", "4", "5"]] + [("yas_cins", g, E["yas_cins"][g]) for g in ["1_0", "1_1", "2_0", "2_1"]]
    ypos = list(range(5)) + [i + 6.2 for i in range(4)]
    bar_yuk = 0.72
    for (gd, g, _), y in zip(satirlar, ypos):
        sol = 0.0
        for k in ["1", "2", "3"]:
            deg = float(a[(a.grup_deg == gd) & (a.grup == g) & (a.cig3 == k)].yuzde.sum())
            ax_a.barh(y, deg, left=sol, color=st.RENK_CIG3[k], height=bar_yuk, edgecolor="white", linewidth=0.4)
            sol += deg
        ciddi = float(a[(a.grup_deg == gd) & (a.grup == g) & (a.cig3 == "3")].yuzde.sum())
        ax_a.text(101.5, y, st.sayi(ciddi, 1), va="center", ha="left", fontsize=st.YAZI_KUCUK, color=st.RENK_CIDDI)
    ax_a.set_yticks(ypos, [s[2] for s in satirlar])
    y_ust, y_alt = -1.6, max(ypos) + 0.6
    ax_a.set_ylim(y_alt, y_ust)
    ax_a.text(-0.01, -1.15, E["eksen"]["gelir_besdebir"], transform=ax_a.get_yaxis_transform(), ha="right", va="center", fontsize=st.YAZI_KUCUK, fontweight="semibold", color=st.MUREKKEP)
    ax_a.text(-0.01, 5.1, E["eksen"]["yas_cinsiyet"], transform=ax_a.get_yaxis_transform(), ha="right", va="center", fontsize=st.YAZI_KUCUK, fontweight="semibold", color=st.MUREKKEP)
    ax_a.text(101.5, -1.15, E["figur"]["ciddi_yuzde"], ha="left", va="center", fontsize=st.YAZI_KUCUK, color=st.RENK_CIDDI)
    ax_a.set_xlim(0, 100)
    ax_a.set_xticks([0, 20, 40, 60, 80, 100])
    ax_a.set_xlabel(E["eksen"]["yuzde_dagilim"])
    ax_a.tick_params(axis="y", length=0)
    ax_a.spines["left"].set_visible(False)
    st.eksen_bicim(ax_a, "x")
    # panel (b): kare eksen; üst kenarı panel (a)'nın ilk çubuğunun üst kenarıyla aynı
    ilk_ust = a_y1 - (a_y1 - a_y0) * ((ypos[0] - bar_yuk / 2) - y_ust) / (y_alt - y_ust)
    b_x0, b_gen = 0.712, 0.272
    b_yuk = b_gen * W / H
    ax_b = fig.add_axes([b_x0, ilk_ust - b_yuk, b_gen, b_yuk])
    ax_b.plot([0, 100], [0, 100], color=st.SOLUK, lw=st.CIZGI_INCE, ls=(0, (2, 2)), zorder=1)
    s = "cig_ciddi"
    d = b[b.sonuc == s]
    ax_b.plot(100 * d.nufus_payi, 100 * d.sonuc_payi, color=st.RENK_ESITLIK[s], ls=st.CIZGI_ESITLIK[s], lw=1.2, zorder=2)
    ax_b.set_xlim(0, 100)
    ax_b.set_ylim(0, 100)
    ax_b.set_xticks([0, 25, 50, 75, 100])
    ax_b.set_yticks([0, 25, 50, 75, 100])
    ax_b.set_xlabel(E["eksen"]["kumulatif_nufus"])
    ax_b.set_ylabel(E["eksen"]["kumulatif_sonuc"])
    st.eksen_bicim(ax_b)
    h = [Line2D([0], [0], color=st.RENK_ESITLIK[s], ls=st.CIZGI_ESITLIK[s], lw=1.2), Line2D([0], [0], color=st.SOLUK, lw=st.CIZGI_INCE, ls=(0, (2, 2)))]
    ax_b.legend(h, [E["esitlik_kisa"][s], E["eksen"]["esitlik_cizgisi"]], loc="lower right", handlelength=2.0, borderaxespad=0.4, frameon=False)
    # panel harfleri: aynı yükseklikte, panel alanlarının sol kenarında
    harf_y = 0.885
    fig.text(0.012, harf_y, r"($\mathbf{a}$)", fontsize=st.YAZI_PANEL, ha="left", va="bottom", color=st.MUREKKEP)
    fig.text(0.640, harf_y, r"($\mathbf{b}$)", fontsize=st.YAZI_PANEL, ha="left", va="bottom", color=st.MUREKKEP)
    lej = [Patch(facecolor=st.RENK_CIG3[k], edgecolor=st.SOLUK if k == "1" else st.RENK_CIG3[k], lw=0.5, label=E["cigneme3"][k]) for k in ["1", "2", "3"]]
    fig.legend(handles=lej, loc="upper center", bbox_to_anchor=(0.5, 0.995), ncol=3, handlelength=1.2, columnspacing=1.4, frameon=False)
    kayit(fig, "Figure2", FIG)
    return "Figure 2 çizildi"


def figur3():
    """v1.1: Model 1 ve Model 2 TMLE risk farkları (ATE), bütün sonuçlar; lojistik karşılaştırıcı yok."""
    d = oku("fig3_model_risk_farki.csv")
    if d is None:
        return "Figure 3: veri yok"
    d["birincil"] = d.birincil.astype(str).str.upper() == "TRUE"
    bloklar = ["care", "services", "diet", "wellbeing"]
    fig, ax = plt.subplots(figsize=(st.GEN_METIN, 11.6 * st.CM), layout="constrained")
    ypos, baslik_y, y = {}, {}, 0.0
    for bl in bloklar:
        alt = d[(d.blok == bl) & (d.model == "Model 2")].sort_values("sira")
        if not len(alt):
            continue
        y += 0.35 if ypos else 0
        baslik_y[bl] = y
        y += 0.8
        for s in alt.sonuc:
            ypos[s] = y
            y += 0.8
    ax.axvline(0, color=st.IKINCIL, lw=st.CIZGI_INCE, zorder=1)
    for _, r in d.iterrows():
        m1 = r.model == "Model 1"
        renk = st.RENK_YOL[r.blok]
        nokta_ciz(ax, r.tahmin, ypos[r.sonuc] + (-0.15 if m1 else 0.15), r.alt, r.ust, renk, isaret="o", dolu=not m1, boyut=4.2,
                  cizgi_renk=st.ton(renk, 0.55) if m1 else renk)
    tik = list(baslik_y.values()) + list(ypos.values())
    etk = [E["bloklar"][b] for b in baslik_y] + [sonuc_kisa(s) for s in ypos]
    birincil = set(d.loc[d.birincil, "sonuc"])
    ax.set_yticks(tik, etk)
    for t, s in zip(ax.get_yticklabels(), list(baslik_y) + list(ypos)):
        if s in baslik_y:
            t.set_fontweight("semibold")
            t.set_fontsize(st.YAZI)
            t.set_color(st.RENK_YOL[s] if s != "care" else st.RENK_YOL[s])
        elif s in birincil:
            t.set_fontweight("bold")
    ax.set_ylim(y - 0.3, -0.6)
    ax.set_xlabel(E["eksen"]["risk_farki"])
    ax.grid(axis="x", color=st.IZGARA, lw=st.CIZGI_INCE)
    ax.set_axisbelow(True)
    ax.tick_params(axis="y", length=0)
    ax.spines["left"].set_visible(False)
    st.eksen_bicim(ax, "x")
    lo, hi = np.nanmin(d.alt), np.nanmax(d.ust)
    pay = 0.06 * (hi - lo)
    ax.set_xlim(min(lo - pay, -1), hi + pay)
    h = [Line2D([0], [0], marker="o", ls="-", lw=st.CIZGI, color=st.ton(st.IKINCIL, 0.55), mfc="white", mec=st.IKINCIL, ms=4.2),
         Line2D([0], [0], marker="o", ls="-", lw=st.CIZGI, color=st.IKINCIL, ms=4.2)]
    fig.legend(h, [E["lejant"]["model1"], E["lejant"]["model2"]], loc="outside upper center", ncol=2, handletextpad=0.4, columnspacing=1.6)
    kayit(fig, "Figure3", FIG)
    return "Figure 3 çizildi"


def figS_pozitiflik():
    """v1.1: (a) Model 1, (b) Model 2 eğilim skoru dağılımı."""
    d1 = oku("figS_pozitiflik_model1.csv")
    d2 = oku("figS_pozitiflik.csv")
    if d1 is None or d2 is None:
        return "Figure S pozitiflik: veri yok"
    fig, axs = plt.subplots(1, 2, figsize=(st.GEN_METIN, 6.4 * st.CM), layout="constrained", sharey=True)
    for ax, d, harf in zip(axs, [d1, d2], "ab"):
        for a_deg, renk, ad, yon in [(0, st.RENK_CIDDI_DEGIL, E["lejant"]["maruz_degil"], 1), (1, st.RENK_CIDDI, E["lejant"]["maruz"], -1)]:
            x = d[d.A == a_deg].sort_values("alt")
            ax.bar(x.alt, yon * x.yogunluk.fillna(0), width=x.ust - x.alt, align="edge", color=renk, edgecolor="white", lw=0.2, label=ad)
        ax.axhline(0, color=st.IKINCIL, lw=st.CIZGI_INCE)
        ax.set_xlim(0, 1)
        ax.set_xlabel(E["eksen"]["egilim"].replace(" for ", "\nfor "))
        st.eksen_bicim(ax, "x")
        ax.yaxis.set_major_formatter(plt.FuncFormatter(lambda v, _: st.sayi(abs(v), 0)))
        st.panel_etiketi(ax, harf, x=-0.02, y=1.01)
    axs[0].set_ylabel(E["eksen"]["yogunluk_ayna"])
    h, l = axs[0].get_legend_handles_labels()
    fig.legend(h, l, loc="outside upper center", ncol=2)
    kayit(fig, ek_dosya("pozitiflik"), FIG_S)
    return f"{EK['pozitiflik']} çizildi"


def figS_tuketim():
    """v1.1: eski Figure 1c, dört çiğneme düzeyinde (Supplementary)."""
    c = oku("figS_tuketim.csv")
    if c is None:
        return "Figure S tüketim: veri yok"
    c["gizli"] = c.gizli.astype(str).str.upper() == "TRUE"
    gosterge = ["meyve_gunluk", "sebze_gunluk", "ms_hicbiri_gunluk", "kirmizi_et_4", "islenmis_et_1", "seker_icecek_4"]
    fig, ax = plt.subplots(figsize=(st.GEN_METIN, 10.0 * st.CM), layout="constrained")
    for i, gv in enumerate(gosterge):
        for j, k in enumerate([1, 2, 3, 4]):
            r = c[(c.gosterge == gv) & (c.cig4 == k)]
            if not len(r) or bool(r.gizli.iloc[0]) or pd.isna(r.tahmin.iloc[0]):
                continue
            r = r.iloc[0]
            yy = i + (j - 1.5) * 0.19
            kenar = st.SOLUK if k == 1 else None
            nokta_ciz(ax, r.tahmin, yy, r.alt, r.ust, st.RENK_CIG[str(k)], kenar=kenar, cizgi_renk=st.SOLUK if k == 1 else None)
    ax.set_yticks(range(len(gosterge)), [sonuc_kisa(g) for g in gosterge])
    ax.set_ylim(len(gosterge) - 0.45, -0.55)
    hi = np.nanmax(c.ust)
    ax.set_xlim(0, 10 * np.ceil(hi / 10))
    ax.set_xlabel(E["eksen"]["yuzde"])
    ax.grid(axis="x", color=st.IZGARA, lw=st.CIZGI_INCE)
    ax.set_axisbelow(True)
    ax.tick_params(axis="y", length=0)
    ax.spines["left"].set_visible(False)
    for i in range(1, len(gosterge)):
        ax.axhline(i - 0.5, color=st.IZGARA, lw=st.CIZGI_INCE)
    st.eksen_bicim(ax, "x")
    lej = [Line2D([0], [0], marker="o", ls="-", lw=st.CIZGI, color=st.SOLUK if k == "1" else st.RENK_CIG[k], mfc=st.RENK_CIG[k],
                  mec=st.SOLUK if k == "1" else st.RENK_CIG[k], ms=3.6, label=E["cigneme4"][k]) for k in ["1", "2", "3", "4"]]
    fig.legend(handles=lej, loc="outside upper center", ncol=4, handlelength=1.6, columnspacing=1.2)
    kayit(fig, ek_dosya("tuketim"), FIG_S)
    return f"{EK['tuketim']} çizildi"


def figS_roc():
    """v1.1: ek ayırt edicilik ROC eğrileri, B0 ve B1 (katlar dışı tahminler, kişi ağırlıklı)."""
    d = oku("figS_roc.csv")
    if d is None:
        return "Figure S ROC: veri yok"
    sonuclar = list(dict.fromkeys(d.sonuc))
    fig, axs = plt.subplots(1, len(sonuclar), figsize=(st.GEN_METIN, 8.4 * st.CM), layout="constrained")
    axs = np.atleast_1d(axs)
    stil = {"B0": dict(color=st.IKINCIL, ls=(0, (4, 1.6)), lw=1.0), "B1": dict(color=st.RENK_BAKIM, ls="-", lw=1.2)}
    for ax, s, harf in zip(axs, sonuclar, "ab"):
        ax.plot([0, 1], [0, 1], color=st.SOLUK, lw=st.CIZGI_INCE, ls=(0, (1, 1.2)), zorder=1)
        for m in ["B0", "B1"]:
            x = d[(d.sonuc == s) & (d.model == m)].sort_values("fpr")
            ax.plot(x.fpr, x.tpr, zorder=2, **stil[m])
        ax.set_xlim(0, 1)
        ax.set_ylim(0, 1)
        ax.set_aspect("equal")
        ax.set_xticks([0, 0.25, 0.5, 0.75, 1])
        ax.set_yticks([0, 0.25, 0.5, 0.75, 1])
        ax.set_xlabel(E["eksen"]["fpr"])
        if harf == "a":
            ax.set_ylabel(E["eksen"]["tpr"])
        st.eksen_bicim(ax)
        st.panel_etiketi(ax, harf, x=-0.02, y=1.05)
    h = [Line2D([0], [0], **stil["B0"]), Line2D([0], [0], **stil["B1"]), Line2D([0], [0], color=st.SOLUK, lw=st.CIZGI_INCE, ls=(0, (1, 1.2)))]
    fig.legend(h, [E["lejant"]["roc_b0"], E["lejant"]["roc_b1"], E["lejant"]["roc_esit"]], loc="outside lower center", ncol=1)
    kayit(fig, ek_dosya("roc"), FIG_S)
    return f"{EK['roc']} çizildi"


def figur3_cf_arsiv():
    """v1.0 Figure 3 (causal forest; v1.1'de çıkarıldı, K100). cf_calistir <- FALSE iken verisi yok; çağrılmaz."""
    t = {s: oku(f"toc_{s}.csv") for s in ["bakim_aile", "dis12"]}
    au = oku("fig3a_autoc.csv")
    g = oku("altgrup_fazla_yuk.csv", dtype={"duzey": str})
    if any(v is None for v in t.values()) or au is None or g is None:
        return "Figure 3: veri yok"
    para_var = "deger_1000_milyon" in g.columns and g.deger_1000_milyon.notna().any()
    fig = plt.figure(figsize=(st.GEN_TAM, 11.5 * st.CM), layout="constrained")
    gs = fig.add_gridspec(1, 3 if para_var else 2, width_ratios=[1.0, 0.95, 0.62] if para_var else [1.0, 1.05])
    ax_a = fig.add_subplot(gs[0, 0])
    renk = {"bakim_aile": st.RENK_BAKIM, "dis12": st.RENK_DIS}
    stil = {"bakim_aile": "-", "dis12": (0, (4, 1.6))}
    for s, d in t.items():
        d = d.sort_values("q")
        q = d.q.values
        est = 100 * d.tahmin.values
        lo = 100 * d.alt.values
        hi = 100 * d.ust.values
        ax_a.fill_between(100 * q, lo, hi, color=renk[s], alpha=0.14, lw=0)
        r = au[au.sonuc == s].iloc[0]
        ax_a.plot(100 * q, est, color=renk[s], ls=stil[s], lw=1.1, label=f"{E['toc_etiket'][s]}\nAUTOC {st.ga(100 * r.tahmin, 100 * r.alt, 100 * r.ust, 1)}")
    ax_a.axhline(0, color=st.IKINCIL, lw=st.CIZGI_INCE)
    ax_a.set_xlim(0, 100)
    ax_a.set_xlabel(E["eksen"]["toc_x"])
    ax_a.set_ylabel(E["eksen"]["toc_y"])
    st.eksen_bicim(ax_a, "x")
    st.eksen_bicim(ax_a, "y", 0)
    ax_a.legend(loc="upper center", bbox_to_anchor=(0.5, -0.17), ncol=1, handlelength=2.0, labelspacing=0.6, borderaxespad=0.0)
    st.panel_etiketi(ax_a, "a", x=-0.2, y=1.0)
    ax_b = fig.add_subplot(gs[0, 1])
    ax_c = fig.add_subplot(gs[0, 2], sharey=ax_b) if para_var else None
    mods = list(E["degistiriciler"].keys())
    ypos, etik, kalin, y = [], [], [], 0.0
    for m in mods:
        ypos.append(y)
        etik.append(E["degistiriciler"][m]["ad"])
        kalin.append(True)
        y += 0.7
        for lv in ["0", "1"]:
            r = g[(g.degistirici == m) & (g.duzey == lv)]
            if not len(r):
                continue
            r = r.iloc[0]
            if r.isaret == "20–50" and pd.notna(r.fazla_1000):
                # 20–50 maruzlu alt grup figürde çizilmez (figür içine yazı konmaz); tahmin v1.0 Table S9'da (Results/_arsiv_R0/), altyazı belirtir
                continue
            ypos.append(y)
            etik.append(E["degistiriciler"][m][lv])
            kalin.append(False)
            az = str(r.get("az_olay", "")).upper() == "TRUE"
            if pd.notna(r.fazla_1000):
                nokta_ciz(ax_b, r.fazla_1000, y, r.fazla_1000_alt, r.fazla_1000_ust, st.RENK_BAKIM, isaret="s", dolu=not az)
                if para_var and pd.notna(r.deger_1000_milyon):
                    nokta_ciz(ax_c, 1000 * r.deger_1000_milyon, y, 1000 * r.deger_1000_milyon_alt, 1000 * r.deger_1000_milyon_ust, st.RENK_BAKIM, isaret="s", dolu=not az)
            else:
                ax_b.text(0.5, y, E["figur"]["n_kucuk"], va="center", fontsize=st.YAZI_KUCUK, color=st.SOLUK)
            y += 0.7
        y += 0.25
    ax_b.set_yticks(ypos, etik)
    for t, k in zip(ax_b.get_yticklabels(), kalin):
        if k:
            t.set_fontweight("semibold")
    ax_b.set_ylim(y - 0.3, -0.5)
    ax_b.axvline(0, color=st.IKINCIL, lw=st.CIZGI_INCE)
    ax_b.set_xlabel(E["eksen"]["fazla_1000"].replace(" per", "\nper"))
    ax_b.grid(axis="x", color=st.IZGARA, lw=st.CIZGI_INCE)
    ax_b.set_axisbelow(True)
    ax_b.tick_params(axis="y", length=0)
    st.eksen_bicim(ax_b, "x")
    st.panel_etiketi(ax_b, "b", x=-0.55, y=1.0)
    if para_var:
        ax_c.axvline(0, color=st.IKINCIL, lw=st.CIZGI_INCE)
        ax_c.set_xlabel(E["eksen"]["deger_1000"])
        ax_c.grid(axis="x", color=st.IZGARA, lw=st.CIZGI_INCE)
        ax_c.set_axisbelow(True)
        ax_c.tick_params(axis="y", length=0, labelleft=False)
        st.eksen_bicim(ax_c, "x")
    kayit(fig, "Figure3", FIG)
    return "Figure 3 çizildi" + ("" if para_var else " (parasal sütun bekliyor)")


def figS_tornado():
    d = oku("tornado.csv")
    if d is None:
        return "Figure S tornado: veri yok (Aşama 4 bekliyor)"
    kalemler = [k for k in ["dis", "dis_sgk", "bakim"] if k in set(d.kalem)]
    oran = [len(d[d.kalem == k]) + 1.2 for k in kalemler]
    fig, axs = plt.subplots(len(kalemler), 1, figsize=(st.GEN_METIN, 4.2 * st.CM + 0.62 * st.CM * sum(oran)), layout="constrained", gridspec_kw={"height_ratios": oran})
    axs = np.atleast_1d(axs)
    for ax, k, harf in zip(axs, kalemler, "abc"):
        x = d[d.kalem == k].copy()
        x["aralik"] = (x.ust_deger - x.alt_deger).abs()
        x = x.sort_values("aralik")
        temel = x.temel_deger.iloc[0] / 1e9
        renk = st.RENK_BAKIM if k == "bakim" else st.RENK_DIS
        for i, (_, r) in enumerate(x.iterrows()):
            ax.barh(i, r.alt_deger / 1e9 - temel, left=temel, color=renk, alpha=0.45, height=0.62, lw=0)
            ax.barh(i, r.ust_deger / 1e9 - temel, left=temel, color=renk, height=0.62, lw=0)
        ax.axvline(temel, color=st.IKINCIL, lw=st.CIZGI_INCE)
        ax.set_yticks(range(len(x)), [textwrap.fill(t, 46) for t in x.parametre_etiket])
        ax.set_xlabel(E["eksen"]["tornado_x"] if k == "bakim" else E["eksen"]["tornado_x_dis"])
        ax.tick_params(axis="y", length=0)
        ax.grid(axis="x", color=st.IZGARA, lw=st.CIZGI_INCE)
        ax.set_axisbelow(True)
        st.eksen_bicim(ax, "x")
        st.panel_etiketi(ax, harf, x=-0.01, y=1.0, ha="right")
    from matplotlib.legend_handler import HandlerTuple
    h_alt = (Patch(facecolor=st.RENK_DIS, alpha=0.45, lw=0), Patch(facecolor=st.RENK_BAKIM, alpha=0.45, lw=0))
    h_ust = (Patch(facecolor=st.RENK_DIS, lw=0), Patch(facecolor=st.RENK_BAKIM, lw=0))
    fig.legend([h_alt, h_ust], [E["lejant"]["parametre_alt"], E["lejant"]["parametre_ust"]], handler_map={tuple: HandlerTuple(ndivide=None, pad=0.15)}, handlelength=2.4, loc="outside lower center", ncol=2)
    kayit(fig, ek_dosya("tornado"), FIG_S)
    return f"{EK['tornado']} çizildi"


def figS_psa():
    d = oku("psa_histogram.csv")
    if d is None:
        return "Figure S PSA: veri yok (Aşama 4 bekliyor)"
    oz = oku("psa_ozet_fig.csv")
    kalemler = [k for k in ["dis_toplam", "dis_sgk", "bakim"] if k in set(d.kalem)]
    fig, axs = plt.subplots(1, len(kalemler), figsize=(st.GEN_TAM, 6.6 * st.CM), layout="constrained")
    axs = np.atleast_1d(axs)
    for ax, k, harf in zip(axs, kalemler, "abc"):
        x = d[d.kalem == k]
        renk = st.RENK_BAKIM if k == "bakim" else st.RENK_DIS
        ax.bar(x.alt / 1e9, x.pay, width=(x.ust - x.alt) / 1e9, align="edge", color=renk, edgecolor="white", lw=0.2)
        if oz is not None and k in set(oz.kalem):
            r = oz[oz.kalem == k].iloc[0]
            ax.axvspan(r.alt / 1e9, r.ust / 1e9, color=st.IZGARA, alpha=0.5, lw=0, zorder=0)
            ax.axvline(r.temel / 1e9, color=st.MUREKKEP, lw=st.CIZGI, ls="-")
            ax.axvline(r.ortalama / 1e9, color=st.MUREKKEP, lw=st.CIZGI, ls=(0, (3, 2)))
        dolu = x[x.pay > 0]
        ax.set_xlim(dolu.alt.min() / 1e9, dolu.ust.max() / 1e9)
        ax.set_xlabel(E["eksen"]["psa_x"] if k == "bakim" else E["eksen"]["psa_x_dis"])
        if harf == "a":
            ax.set_ylabel(E["eksen"]["psa_y"])
        st.eksen_bicim(ax, "x")
        st.eksen_bicim(ax, "y")
        st.panel_etiketi(ax, harf, x=-0.02, y=1.01)
    h = [Line2D([0], [0], color=st.MUREKKEP, lw=st.CIZGI), Line2D([0], [0], color=st.MUREKKEP, lw=st.CIZGI, ls=(0, (3, 2))), Patch(facecolor=st.IZGARA, alpha=0.5, lw=0)]
    fig.legend(h, [E["lejant"]["psa_temel"], E["lejant"]["psa_ortalama"], E["lejant"]["psa_ui"]], loc="outside lower center", ncol=3)
    kayit(fig, ek_dosya("psa"), FIG_S)
    return f"{EK['psa']} çizildi"


def altyazi_sayilari():
    say = json.load(open(KOK / "Results" / "sayilar.json", encoding="utf-8"))
    es = say["esitlik"]
    poz = say["tmle_kurulum"]["pozitiflik"]
    pm = [v for v in poz.values() if v["grup"] == "maruz"][0]
    pdg = [v for v in poz.values() if v["grup"] not in ("maruz", "tümü")][0]
    kucuk = lambda x: "fewer than 20" if x is None or 0 < x < 20 else st.sayi(x)
    e = lambda k: st.ga(es[k]["tahmin"], es[k]["alt"], es[k]["ust"], 3)
    # v1.1: Model 1 pozitifliği (aynı gruplar, aynı n) ve bootstrap tekrar sayısı (iki modelde aynı olmalı)
    poz1 = say["model1"]["kurulum"]["pozitiflik"]
    pm1 = [v for v in poz1.values() if v["grup"] == "maruz"][0]
    pdg1 = [v for v in poz1.values() if v["grup"] not in ("maruz", "tümü")][0]
    if (pm1["n"], pdg1["n"]) != (pm["n"], pdg["n"]):
        raise SystemExit("Altyazı: Model 1 ve Model 2 pozitiflik grup büyüklükleri farklı")
    B = say["tmle_bootstrap"]["bakim_aile"]["B"]
    if say["model1"]["bootstrap_durum"] == "tamam":
        if any(say["model1"]["tmle_bootstrap"][y]["B"] != B for y in say["model1"]["tmle_bootstrap"]):
            raise SystemExit("Altyazı: Model 1 bootstrap tekrar sayısı Model 2'den farklı")
    else:
        print("UYARI: Model 1 bootstrap'ı tamam değil; Figure 3 altyazısındaki tekrar sayısı yalnız Model 2 için geçerli")
    # v1.1: Figure S (tüketim) gizli hücreleri
    tk = pd.read_csv(FV / "figS_tuketim.csv")
    gz = tk[tk.gizli.astype(str).str.upper() == "TRUE"]
    if len(gz):
        ilk_kucuk = lambda t: t[:1].lower() + t[1:]
        parca = [f"{ilk_kucuk(sonuc_kisa(r.gosterge))}, {ilk_kucuk(E['cigneme4'][str(int(r.cig4))])}" for r in gz.itertuples()]
        tk_gizli = " Not shown, fewer than 20 older adults with or without the behavior at that level: " + "; ".join(parca) + "."
    else:
        tk_gizli = ""
    # v1.1: Figure 2 altyazısında yalnız şiddetli güçlüğün Erreygers indeksi; diş ziyareti, açık grup ve HI ek tabloda
    return {"E_ciddi": e("esdeger_gelir.E_cig_ciddi"),
            "n":st.sayi(say["evren"]["n"]), "B": st.sayi(B), "K_psa": st.sayi(say["parasal"]["psa_cekilis"]),
            "poz_maruz": kucuk(pm["alt_sinir_alti"]), "n_maruz": st.sayi(pm["n"]), "poz_degil": kucuk(pdg["alt_sinir_alti"]), "n_degil": st.sayi(pdg["n"]),
            "poz_maruz_m1": kucuk(pm1["alt_sinir_alti"]), "poz_degil_m1": kucuk(pdg1["alt_sinir_alti"]), "tuketim_gizli": tk_gizli}


def altyazi_uret():
    import re
    sablon = (KOK / "Codes" / "figur_altyazilari_sablon.md").read_text(encoding="utf-8")
    ek_desen = r"\{\{([a-z_]+)\}\}"
    # v1.1 (K136): {{no:öğe}} yalnız numarayı verir ("Tables {{no:tmle}} and {{no:duyarlilik}}" → "Tables S4 and S5")
    no_desen = r"\{\{no:([a-z_]+)\}\}"
    s_desen = r"\{\{s:([A-Za-z0-9_]+)\}\}"
    bilinmeyen = sorted(set(re.findall(ek_desen, sablon) + re.findall(no_desen, sablon)) - set(EK))
    if bilinmeyen:
        raise SystemExit(f"Altyazı şablonunda ek_numaralari.csv'de olmayan öğe: {bilinmeyen}")
    sy = altyazi_sayilari()
    bilinmeyen = sorted(set(re.findall(s_desen, sablon)) - set(sy))
    if bilinmeyen:
        raise SystemExit(f"Altyazı şablonunda tanımsız sayı: {bilinmeyen}")
    # v1.1 (K136): ek figürler altyazıda "Fig. Sn" (dosya adları ve ek_numaralari.csv "Figure Sn" olarak kalır)
    metin = re.sub(no_desen, lambda m: EK[m.group(1)].split(" ")[1], sablon)
    metin = re.sub(ek_desen, lambda m: EK[m.group(1)].replace("Figure ", "Fig. "), metin)
    metin = re.sub(s_desen, lambda m: sy[m.group(1)], metin)
    kalan = [p[:40] for p in metin.split("\n") if p.startswith("**Fig") and (re.search(r"\bFigures? S?\d", p) or "(**" in p)]
    if kalan:
        raise SystemExit(f"Altyazıda 'Figure' atfı ya da kalın panel etiketi kaldı: {kalan}")
    (FIG / "figur_altyazilari.md").write_text(metin, encoding="utf-8")


def main():
    st.font_yukle()
    secim = set(sys.argv[1:])
    isler = {"1": figur1, "2": figur2, "3": figur3, "S1": figS_pozitiflik, "S2": figS_tuketim, "S3": figS_roc, "S4": figS_tornado, "S5": figS_psa}
    for k, f in isler.items():
        if secim and k not in secim:
            continue
        print(f())
    if not secim:
        gecerli = {ek_dosya(k) for k, v in EK.items() if v.startswith("Figure S")}
        for eski in FIG_S.glob("FigureS*.*"):
            if eski.stem not in gecerli:
                eski.unlink()
    altyazi_uret()
    from matplotlib.backends.backend_pdf import PdfPages
    rapor = []
    for pdf in sorted(list(FIG.glob("Figure*.pdf")) + list(FIG_S.glob("Figure*.pdf"))):
        import pymupdf
        dd = pymupdf.open(pdf)
        fontlar = sorted({x[3].split("+")[-1] for p in dd for x in p.get_fonts()})
        rapor.append({"dosya": str(pdf.relative_to(KOK)), "gomulu_fontlar": "; ".join(fontlar), "yalniz_secilen_font": all(f.startswith(st.S["font"]) for f in fontlar)})
    pd.DataFrame(rapor).to_csv(KOK / "Results" / "denetim" / "figur_font_denetimi.csv", index=False, encoding="utf-8")
    if DENETIM:
        onceki = KOK / "Results" / "denetim" / "figur_ust_veri.csv"
        pd.DataFrame(DENETIM).to_csv(onceki, index=False, encoding="utf-8")
    # v1.1 (K138): PNG ve TIFF ölçüleri; genişlik 90, 140 ya da 190 mm, 600 dpi, TIFF LZW, en küçük yazı nihai boyutta ≥ 7 pt
    if st.OLCULER:
        ol = pd.DataFrame(st.OLCULER)
        ol["dosya"] = [str(Path(p).relative_to(KOK)).replace("\\", "/") for p in ol.dosya]
        ol.to_csv(KOK / "Results" / "denetim" / "figur_olcu_denetimi.csv", index=False, encoding="utf-8")
        uyar = ~(ol.genislik_mm.round(0).isin(st.HEDEF_GEN_MM) & (ol.dpi.round(0) == st.RASTER_DPI) & (ol.en_kucuk_yazi_nihai_pt >= st.EN_KUCUK_YAZI - 1e-6)
                 & (ol.dosya.str.endswith(".png") | ((ol.sikistirma == "tiff_lzw") & (ol.renk_modu == "RGB"))))
        if uyar.any():
            raise SystemExit("Figür ölçüsü koşullara uymuyor (genişlik, dpi, sıkıştırma, renk modu, yazı boyutu): " + ", ".join(ol.dosya[uyar]))
    if not all(r["yalniz_secilen_font"] for r in rapor):
        raise SystemExit("PDF'e seçilen font dışında bir font gömülmüş: Results/denetim/figur_font_denetimi.csv")


if __name__ == "__main__":
    main()
