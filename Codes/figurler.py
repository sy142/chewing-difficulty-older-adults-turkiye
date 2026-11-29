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


def figur1():
    a = oku("fig1a_cigneme_dagilimi.csv", dtype={"grup": str, "cig3": str})
    b = oku("fig1b_yogunlasma_egrileri.csv")
    c = oku("fig1c_diyet.csv", dtype={"cig4": str, "cig3": str})
    if a is None or b is None or c is None:
        return "Figure 1: veri yok"
    fig = plt.figure(figsize=(st.GEN_TAM, 15.2 * st.CM), layout="constrained")
    gs = fig.add_gridspec(2, 2, height_ratios=[1.0, 1.0], width_ratios=[1.25, 1.0])
    ax_a = fig.add_subplot(gs[0, 0])
    ax_b = fig.add_subplot(gs[0, 1])
    ax_c = fig.add_subplot(gs[1, :])
    satirlar = [("gelir5", g, E["gelir5"][g]) for g in ["1", "2", "3", "4", "5"]] + [("yas_cins", g, E["yas_cins"][g]) for g in ["1_0", "1_1", "2_0", "2_1"]]
    ypos = list(range(5)) + [i + 6.2 for i in range(4)]
    for (gd, g, _), y in zip(satirlar, ypos):
        sol = 0.0
        for k in ["1", "2", "3"]:
            deg = float(a[(a.grup_deg == gd) & (a.grup == g) & (a.cig3 == k)].yuzde.sum())
            ax_a.barh(y, deg, left=sol, color=st.RENK_CIG3[k], height=0.72, edgecolor="white", linewidth=0.4)
            sol += deg
        ciddi = float(a[(a.grup_deg == gd) & (a.grup == g) & (a.cig3 == "3")].yuzde.sum())
        ax_a.text(101.5, y, st.sayi(ciddi, 1), va="center", ha="left", fontsize=st.YAZI_KUCUK, color=st.RENK_CIDDI)
    ax_a.set_yticks(ypos, [s[2] for s in satirlar])
    ax_a.set_ylim(max(ypos) + 0.6, -1.6)
    ax_a.text(-0.01, -1.15, E["eksen"]["gelir_besdebir"], transform=ax_a.get_yaxis_transform(), ha="right", va="center", fontsize=st.YAZI_KUCUK, fontweight="semibold", color=st.MUREKKEP)
    ax_a.text(-0.01, 5.1, E["eksen"]["yas_cinsiyet"], transform=ax_a.get_yaxis_transform(), ha="right", va="center", fontsize=st.YAZI_KUCUK, fontweight="semibold", color=st.MUREKKEP)
    ax_a.text(101.5, -1.15, E["figur"]["ciddi_yuzde"], ha="left", va="center", fontsize=st.YAZI_KUCUK, color=st.RENK_CIDDI)
    ax_a.set_xlim(0, 100)
    ax_a.set_xticks([0, 20, 40, 60, 80, 100])
    ax_a.set_xlabel(E["eksen"]["yuzde_dagilim"])
    ax_a.tick_params(axis="y", length=0)
    ax_a.spines["left"].set_visible(False)
    st.eksen_bicim(ax_a, "x")
    st.panel_etiketi(ax_a, "a", x=-0.47, y=1.0)
    ax_b.plot([0, 100], [0, 100], color=st.SOLUK, lw=st.CIZGI_INCE, ls=(0, (2, 2)), zorder=1)
    egriler = ["cig_ciddi", "dis12"]
    for s in egriler:
        d = b[b.sonuc == s]
        ax_b.plot(100 * d.nufus_payi, 100 * d.sonuc_payi, color=st.RENK_ESITLIK[s], ls=st.CIZGI_ESITLIK[s], lw=1.1, label=E["esitlik"][s], zorder=2)
    ax_b.set_xlim(0, 100)
    ax_b.set_ylim(0, 100)
    ax_b.set_aspect("equal")
    ax_b.set_xticks([0, 25, 50, 75, 100])
    ax_b.set_yticks([0, 25, 50, 75, 100])
    ax_b.set_xlabel(E["eksen"]["kumulatif_nufus"])
    ax_b.set_ylabel(E["eksen"]["kumulatif_sonuc"])
    st.eksen_bicim(ax_b)
    h = [Line2D([0], [0], color=st.RENK_ESITLIK[s], ls=st.CIZGI_ESITLIK[s], lw=1.1) for s in egriler] + [Line2D([0], [0], color=st.SOLUK, lw=st.CIZGI_INCE, ls=(0, (2, 2)))]
    ax_b.legend(h, [E["esitlik_kisa"][s] for s in egriler] + [E["eksen"]["esitlik_cizgisi"]], loc="upper left", bbox_to_anchor=(-0.32, -0.36), handlelength=2.2, borderaxespad=0.0)
    st.panel_etiketi(ax_b, "b", x=-0.30, y=1.0)
    gosterge = ["meyve_gunluk", "sebze_gunluk", "ms_hicbiri_gunluk", "kirmizi_et_4", "islenmis_et_1", "seker_icecek_4"]
    for i, gv in enumerate(gosterge):
        for j, k in enumerate(["1", "2", "3"]):
            r = c[(c.gosterge == gv) & (c.cig3 == k)].iloc[0]
            y = i + (j - 1.0) * 0.22
            kenar = st.SOLUK if k == "1" else None
            nokta_ciz(ax_c, r.tahmin, y, r.alt, r.ust, st.RENK_CIG3[k], kenar=kenar, cizgi_renk=st.SOLUK if k == "1" else None)
    ax_c.set_yticks(range(len(gosterge)), [E["sonuclar"][g]["kisa"] for g in gosterge])
    ax_c.set_ylim(len(gosterge) - 0.45, -0.55)
    ax_c.set_xlim(0, 80)
    ax_c.set_xticks(range(0, 81, 10))
    ax_c.set_xlabel(E["eksen"]["yuzde"])
    ax_c.grid(axis="x", color=st.IZGARA, lw=st.CIZGI_INCE)
    ax_c.set_axisbelow(True)
    ax_c.tick_params(axis="y", length=0)
    ax_c.spines["left"].set_visible(False)
    for i in range(1, len(gosterge)):
        ax_c.axhline(i - 0.5, color=st.IZGARA, lw=st.CIZGI_INCE)
    st.eksen_bicim(ax_c, "x")
    st.panel_etiketi(ax_c, "c", x=-0.215, y=1.0)
    lej = [Patch(facecolor=st.RENK_CIG3[k], edgecolor=st.SOLUK if k == "1" else st.RENK_CIG3[k], lw=0.5, label=E["cigneme3"][k]) for k in ["1", "2", "3"]]
    fig.legend(handles=lej, loc="outside upper center", ncol=3, handlelength=1.2, columnspacing=1.4)
    kayit(fig, "Figure1", FIG)
    return "Figure 1 çizildi"


def figur2():
    d = oku("fig2_risk_farki.csv")
    if d is None:
        return "Figure 2: veri yok"
    bloklar = ["diet", "care", "services", "wellbeing"]
    sira = []
    for bl in bloklar:
        alt = d[(d.blok == bl) & (d.kestirici == "TMLE")].sort_values("sira")
        if len(alt):
            sira.append(("baslik", bl))
            sira += [("sonuc", s) for s in alt.sonuc]
    fig, ax = plt.subplots(figsize=(st.GEN_METIN, 11.0 * st.CM), layout="constrained")
    ypos = {}
    baslik_y = {}
    y = 0.0
    for tur, deg in sira:
        if tur == "baslik":
            y += 0.35 if ypos else 0
            baslik_y[deg] = y
            y += 0.8
        else:
            ypos[deg] = y
            y += 0.8
    ax.axvline(0, color=st.IKINCIL, lw=st.CIZGI_INCE, zorder=1)
    for _, r in d.iterrows():
        yy = ypos[r.sonuc] + (-0.13 if r.kestirici == "TMLE" else 0.13)
        nokta_ciz(ax, r.tahmin, yy, r.alt, r.ust, st.RENK_KESTIRICI, isaret=st.ISARET_BLOK[r.blok], dolu=(r.kestirici == "TMLE"), boyut=4.0)
    tik = list(baslik_y.values()) + list(ypos.values())
    etk = [E["bloklar"][b] for b in baslik_y] + [E["sonuclar"][s]["kisa"] for s in ypos]
    birincil = set(d.loc[d.birincil.astype(str).str.upper() == "TRUE", "sonuc"]) if "birincil" in d.columns else set()
    birincil_etk = {E["sonuclar"][s]["kisa"] for s in birincil}
    ax.set_yticks(tik, etk)
    for t, lab in zip(ax.get_yticklabels(), etk):
        if lab in E["bloklar"].values():
            t.set_fontweight("semibold")
            t.set_fontsize(st.YAZI)
        elif lab in birincil_etk:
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
    h = [Line2D([0], [0], marker="o", ls="none", color=st.RENK_KESTIRICI, ms=4), Line2D([0], [0], marker="o", ls="none", mfc="white", mec=st.RENK_KESTIRICI, ms=4)]
    fig.legend(h, [E["lejant"]["tmle"], E["lejant"]["glm"]], loc="outside upper center", ncol=2, handletextpad=0.3, columnspacing=1.6)
    kayit(fig, "Figure2", FIG)
    return "Figure 2 çizildi"


def figur3():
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
            ypos.append(y)
            etik.append(E["degistiriciler"][m][lv])
            kalin.append(False)
            az = str(r.get("az_olay", "")).upper() == "TRUE"
            if r.isaret == "20–50" and pd.notna(r.fazla_1000):
                ax_b.text(0.0, y, " " + E["figur"]["tabloda"].format(EK["causal_forest"]), va="center", ha="left", fontsize=st.YAZI_KUCUK, color=st.SOLUK)
            elif pd.notna(r.fazla_1000):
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


def figS_pozitiflik():
    d = oku("figS_pozitiflik.csv")
    if d is None:
        return "Figure S pozitiflik: veri yok"
    fig, ax = plt.subplots(figsize=(st.GEN_TEK, 6.0 * st.CM), layout="constrained")
    for a_deg, renk, ad, yon in [(0, st.RENK_CIDDI_DEGIL, E["lejant"]["maruz_degil"], 1), (1, st.RENK_CIDDI, E["lejant"]["maruz"], -1)]:
        x = d[d.A == a_deg].sort_values("alt")
        ax.bar(x.alt, yon * x.yogunluk.fillna(0), width=x.ust - x.alt, align="edge", color=renk, edgecolor="white", lw=0.2, label=ad)
    ax.axhline(0, color=st.IKINCIL, lw=st.CIZGI_INCE)
    ax.set_xlim(0, 1)
    ax.set_xlabel(E["eksen"]["egilim"])
    ax.set_ylabel(E["eksen"]["yogunluk_ayna"])
    st.eksen_bicim(ax, "x")
    ax.yaxis.set_major_formatter(plt.FuncFormatter(lambda v, _: st.sayi(abs(v), 0)))
    ax.legend(loc="upper right")
    kayit(fig, ek_dosya("pozitiflik"), FIG_S)
    return f"{EK['pozitiflik']} çizildi"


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
    return {"E_ciddi": e("esdeger_gelir.E_cig_ciddi"), "E_dis12": e("esdeger_gelir.E_dis12"), "E_acik": e("esdeger_gelir.E_dis_acik"), "HI": e("esdeger_gelir.HI_E_lpm"),
            "n": st.sayi(say["evren"]["n"]), "B": st.sayi(say["tmle_bootstrap"]["bakim_aile"]["B"]), "K_psa": st.sayi(say["parasal"]["psa_cekilis"]),
            "poz_maruz": kucuk(pm["alt_sinir_alti"]), "n_maruz": st.sayi(pm["n"]), "poz_degil": kucuk(pdg["alt_sinir_alti"]), "n_degil": st.sayi(pdg["n"])}


def altyazi_uret():
    import re
    sablon = (KOK / "Codes" / "figur_altyazilari_sablon.md").read_text(encoding="utf-8")
    ek_desen = r"\{\{([a-z_]+)\}\}"
    s_desen = r"\{\{s:([A-Za-z0-9_]+)\}\}"
    bilinmeyen = sorted(set(re.findall(ek_desen, sablon)) - set(EK))
    if bilinmeyen:
        raise SystemExit(f"Altyazı şablonunda ek_numaralari.csv'de olmayan öğe: {bilinmeyen}")
    sy = altyazi_sayilari()
    bilinmeyen = sorted(set(re.findall(s_desen, sablon)) - set(sy))
    if bilinmeyen:
        raise SystemExit(f"Altyazı şablonunda tanımsız sayı: {bilinmeyen}")
    metin = re.sub(ek_desen, lambda m: EK[m.group(1)], sablon)
    metin = re.sub(s_desen, lambda m: sy[m.group(1)], metin)
    (FIG / "figur_altyazilari.md").write_text(metin, encoding="utf-8")


def main():
    st.font_yukle()
    secim = set(sys.argv[1:])
    isler = {"1": figur1, "2": figur2, "3": figur3, "S1": figS_pozitiflik, "S2": figS_tornado, "S3": figS_psa}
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
    if not all(r["yalniz_secilen_font"] for r in rapor):
        raise SystemExit("PDF'e seçilen font dışında bir font gömülmüş: Results/denetim/figur_font_denetimi.csv")


if __name__ == "__main__":
    main()
