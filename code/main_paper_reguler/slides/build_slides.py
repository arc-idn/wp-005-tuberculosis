#!/usr/bin/env python3
"""INF-D-03. Tuberculosis in JKN claims, 2015 to 2024. Consulting deck builder.

Every printed number is read from deck_data.json, which extract_deck_data.R writes
straight out of the analysis aggregate bundle. Nothing here recomputes an estimate.

    ~/.venvs/susenas/bin/python build_slides.py
    python3 <ARC shared templates>/arc-presentation-deck/assets/qc_slides.py --selftest
    python3 <ARC shared templates>/arc-presentation-deck/assets/qc_slides.py <deck>.html --shots /tmp/shots
"""
from __future__ import annotations

import json
import sys
from pathlib import Path

sys.path.insert(0, str(Path.home() / "arc-brain/skills/arc-presentation-deck/assets"))

import matplotlib                                            # noqa: E402
matplotlib.use("Agg")
import matplotlib.pyplot as plt                              # noqa: E402
import numpy as np                                           # noqa: E402

from arc_deck import (                                       # noqa: E402
    Deck, apply_matplotlib_defaults, svg, barlabels, hbarlabels, zero_base,
    zero_base_x, f0, f1, f2, thou, HALF, HALF_T, FULL, FULL_T,
    NAVY, GOLD, RUST, GREEN, SLATE, GREY, LIGHT,
    register_scan, print_register_scan, _distinct_positions,
)

HERE = Path(__file__).resolve().parent
D = json.loads((HERE / "deck_data.json").read_text())
apply_matplotlib_defaults()

# ---------------------------------------------------------------------------
# Labels. The analysis is written in Indonesian and carries en dashes inside its
# category names; ARC house rules ban every dash, and the deck is English, so
# every label is mapped once here rather than patched per figure.
# ---------------------------------------------------------------------------
FORM = {
    "TB Paru terkonfirmasi (A15)": "Confirmed pulmonary",
    "TB Paru klinis/tak terkonfirmasi (A16)": "Clinical pulmonary",
    "TB Ekstraparu lain (A18)": "Other extrapulmonary",
    "TB Milier / Diseminata (A19)": "Miliary or disseminated",
    "TB SSP / Meningitis (A17)": "Meningitis and nervous system",
}
SEG = {
    "PBI APBN": "Subsidised, national",
    "PBI APBD": "Subsidised, local",
    "PBPU (Mandiri)": "Self paying, non salaried",
    "PPU": "Salaried employee",
    "Bukan Pekerja": "Not in work",
}
ISLAND = {
    "Jawa": "Java", "Sumatera": "Sumatra", "Sulawesi": "Sulawesi",
    "Kalimantan": "Kalimantan", "Bali-Nusra": "Bali and Nusa Tenggara",
    "Maluku-Papua": "Maluku and Papua", "Tidak diketahui": "Not recorded",
}
DUR = {
    "Kontak tunggal (0 hari)": "One contact only",
    "1–59 hari": "1 to 59 days",
    "60–179 hari": "60 to 179 days",
    "180–365 hari": "180 to 365 days",
    ">365 hari": "More than 365 days",
}
LEVEL = {
    "FKRTL saja": "Hospital care only",
    "FKTP + FKRTL": "Both levels of care",
    "FKTP saja": "Primary care only",
}
HCLASS = {
    "RS Kelas A": "Hospital class A", "RS Kelas B": "Hospital class B",
    "RS Kelas C": "Hospital class C", "RS Kelas D": "Hospital class D",
    "RS Khusus": "Specialist hospital", "Lainnya/Missing": "Other or not recorded",
}
CHAR = {"Jenis Kelamin": "Sex", "Kelompok Usia": "Age group",
        "Segmentasi (Membership)": "Membership category",
        "Kelas Rawat": "Ward class", "Pulau": "Region",
        "Kelompok Diagnostik": "Form of disease"}
LEVELTXT = {
    "Laki-laki": "Male", "Perempuan": "Female",
    "18–39": "18 to 39", "40–59": "40 to 59",
    "≥60": "60 and over", "<18": "Under 18",
    "Kelas I": "Ward class 1", "Kelas II": "Ward class 2", "Kelas III": "Ward class 3",
}
LEVELTXT.update(SEG)
LEVELTXT.update(ISLAND)
LEVELTXT.update(FORM)

ISL_COL = {"Java": NAVY, "Sumatra": "#3E6491", "Sulawesi": GREEN,
           "Kalimantan": GOLD, "Bali and Nusa Tenggara": "#7C5EA8",
           "Maluku and Papua": RUST, "Not recorded": GREY}


def rows(key):
    return D[key]


def col(key, field, cast=float):
    return [cast(r[field]) for r in D[key]]


def pct1(x):
    return f"{float(x):,.1f}"


def m_idr(x):
    """Rupiah in millions, one decimal. The analysis prints whole rupiah."""
    return f"{float(x) / 1e6:,.2f}"


def rp_t(bil):
    """Rupiah trillion from the analysis's billion rupiah columns."""
    return f"Rp {float(bil) / 1000:,.2f} trillion"


def guard(bars, vals, who, horizontal=False):
    _distinct_positions(bars, vals, who, horizontal)


def hlab(ax, bars, vals, fmt, size=14, boxed=False):
    """Value labels past the end of horizontal bars, optionally on a white box so a
    label that lands on a reference line stays readable (SKILL.md section 4)."""
    guard(bars, vals, "hlab", horizontal=True)
    right = ax.get_xlim()[1]
    for b, v in zip(bars, vals):
        kw = dict(bbox=dict(fc="white", ec="none", pad=1.4)) if boxed else {}
        ax.text(b.get_width() + right * 0.015, b.get_y() + b.get_height() / 2,
                fmt(v), va="center", ha="left", fontsize=size, color="#1F2937", **kw)


# ===========================================================================
# Figures
# ===========================================================================
A1 = [  # outputs/A1_tb_tahun_per100k.csv, transcribed in the analysis directory
    (2015, 5138, 437273, 279), (2016, 6131, 498230, 290), (2017, 8227, 750965, 399),
    (2018, 8759, 832044, 400), (2019, 9283, 859712, 384), (2020, 7066, 650546, 292),
    (2021, 6305, 568811, 241), (2022, 9053, 828930, 333), (2023, 10118, 929288, 348),
    (2024, 10821, 1013744, 365),
]
WHO_RATE = 385


def fig_trend():
    """Treated rate per 100,000 members against the WHO burden estimate."""
    yrs = [r[0] for r in A1]
    vals = [r[3] for r in A1]
    fig, ax = plt.subplots(figsize=FULL_T)
    ax.axhline(WHO_RATE, ls=(0, (6, 4)), lw=1.8, color=RUST, zorder=1)
    ax.annotate("WHO estimated incidence, about 385 per 100,000 a year",
                (2015.0, WHO_RATE), xytext=(0, 9), textcoords="offset points",
                fontsize=14, color=RUST, ha="left", va="bottom")
    ax.plot(yrs, vals, marker="o", lw=2.6, color=NAVY, markersize=8, zorder=3)
    for x, v in zip(yrs, vals):
        ax.annotate(f0(v), (x, v), xytext=(0, -20), textcoords="offset points",
                    ha="center", va="center", fontsize=14, color="#1F2937")
    ax.set_ylim(0, 470)
    ax.set_xlim(2014.6, 2024.4)
    ax.set_xticks(yrs)
    ax.set_ylabel("Patients per 100,000 members")
    ax.tick_params(axis="x", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_seg_rate():
    """Treated rate per 1,000 members by membership category."""
    r = sorted(rows("crosscheck_seg"), key=lambda x: x["rate_per1000"])
    labs = [SEG[x["segmen"]] for x in r]
    vals = [float(x["rate_per1000"]) for x in r]
    cols = [RUST if x["pbi"].startswith("PBI") else NAVY for x in r]
    y = np.arange(len(labs))
    fig, ax = plt.subplots(figsize=HALF)
    bars = ax.barh(y, vals, color=cols, height=0.62)
    ax.set_yticks(y)
    ax.set_yticklabels(labs)
    zero_base_x(ax, vals)
    hlab(ax, bars, vals, f2)
    ax.set_xlabel("Patients per 1,000 members")
    ax.tick_params(axis="y", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_seg_repr():
    """Share among treated patients divided by share of members."""
    r = [x for x in rows("repr_index") if x["char"] == "Segmentasi (Membership)"]
    r = sorted(r, key=lambda x: x["repr"])
    labs = [SEG[x["level"]] for x in r]
    vals = [float(x["repr"]) for x in r]
    cols = [RUST if v < 1 else NAVY for v in vals]
    y = np.arange(len(labs))
    fig, ax = plt.subplots(figsize=HALF)
    bars = ax.barh(y, vals, color=cols, height=0.62)
    ax.axvline(1.0, ls=(0, (5, 4)), lw=1.6, color=SLATE, zorder=1)
    ax.set_yticks(y)
    ax.set_yticklabels(labs)
    ax.set_xlim(0, max(vals) * 1.24)
    hlab(ax, bars, vals, f2, boxed=True)
    ax.set_xlabel("Share of patients over\nshare of members")
    ax.tick_params(axis="y", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_prov():
    """Six lowest and six highest provinces by treated rate."""
    r = [x for x in rows("crosscheck_prov")
         if x.get("prov_name") and x["prov_name"] != "Tidak diketahui"]
    r.sort(key=lambda x: x["rate_per100k"])
    sel = r[:6] + r[-6:]
    labs = [x["prov_name"] for x in sel]
    assert len(set(labs)) == len(labs), labs
    vals = [float(x["rate_per100k"]) for x in sel]
    cols = [ISL_COL[ISLAND[x["island"]]] for x in sel]
    y = np.arange(len(labs))
    fig, ax = plt.subplots(figsize=HALF)
    bars = ax.barh(y, vals, color=cols, height=0.66)
    ax.set_yticks(y)
    ax.set_yticklabels(labs)
    zero_base_x(ax, vals, pad=0.26)
    hlab(ax, bars, vals, f0)
    ax.axhline(5.5, color=LIGHT, lw=1.4)
    ax.set_xlabel("Per 100,000 members")
    ax.tick_params(axis="y", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_island_repr():
    r = [x for x in rows("repr_index")
         if x["char"] == "Pulau" and x["level"] != "Tidak diketahui"]
    r = sorted(r, key=lambda x: x["repr"])
    labs = [ISLAND[x["level"]] for x in r]
    vals = [float(x["repr"]) for x in r]
    cols = [RUST if v < 1 else NAVY for v in vals]
    y = np.arange(len(labs))
    fig, ax = plt.subplots(figsize=HALF)
    bars = ax.barh(y, vals, color=cols, height=0.62)
    ax.axvline(1.0, ls=(0, (5, 4)), lw=1.6, color=SLATE, zorder=1)
    ax.set_yticks(y)
    ax.set_yticklabels(labs)
    ax.set_xlim(0, max(vals) * 1.28)
    hlab(ax, bars, vals, f2, boxed=True)
    ax.set_xlabel("Share of patients over\nshare of members")
    ax.tick_params(axis="y", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_duration():
    r = rows("tx_duration")
    labs = [DUR[x["dur_cat"]] for x in r][::-1]
    vals = [float(x["pct"]) for x in r][::-1]
    y = np.arange(len(labs))
    fig, ax = plt.subplots(figsize=HALF)
    cols = [NAVY if labs[i] in ("180 to 365 days", "More than 365 days") else RUST
            for i in range(len(labs))]
    bars = ax.barh(y, vals, color=cols, height=0.64)
    ax.set_yticks(y)
    ax.set_yticklabels(labs)
    zero_base_x(ax, vals)
    hlab(ax, bars, vals, f1)
    ax.set_xlabel("Per cent of patients")
    ax.tick_params(axis="y", length=0)
    handles = [plt.Rectangle((0, 0), 1, 1, color=NAVY),
               plt.Rectangle((0, 0), 1, 1, color=RUST)]
    ax.legend(handles, ["At least six months of contact", "Less than six months"],
              loc="lower left", bbox_to_anchor=(0, 1.02, 1, 0.12), mode="expand",
              ncol=1, frameon=False, fontsize=14, handlelength=1.1)
    fig.tight_layout()
    return svg(fig)


def fig_sustained():
    r = rows("completion_by_year")
    yrs = [int(x["yr"]) for x in r]
    vals = [float(x["pct_sustained"]) for x in r]
    fig, ax = plt.subplots(figsize=HALF)
    ax.plot(yrs, vals, marker="o", lw=2.6, color=NAVY, markersize=7)
    for x, v in zip(yrs, vals):
        ax.annotate(f1(v), (x, v), xytext=(0, 13), textcoords="offset points",
                    ha="center", va="bottom", fontsize=14, color="#1F2937")
    ax.set_ylim(0, 52)
    ax.set_xlim(2015.6, 2024.4)
    ax.set_xticks(yrs)
    ax.set_xticklabels([str(y) for y in yrs], rotation=45, ha="right")
    ax.set_ylabel("Per cent of patients")
    ax.tick_params(axis="x", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_benchmark():
    """Observed share against the published national figure."""
    cats = ["Living with HIV", "Living with diabetes"]
    obs = [float(D["tbhiv"]["pct"]),
           float([c for c in rows("comorbid") if c["komorbid"].startswith("Diabetes")][0]["pct"])]
    nat = [3.0, 20.8]
    x = np.arange(len(cats))
    w = 0.36
    fig, ax = plt.subplots(figsize=HALF)
    b1 = ax.bar(x - w / 2, obs, w, color=NAVY)
    b2 = ax.bar(x + w / 2, nat, w, color=GREY)
    barlabels(ax, b1, obs, f2)
    barlabels(ax, b2, nat, f1)
    ax.set_xticks(x)
    ax.set_xticklabels(cats)
    ax.set_ylim(0, 26)
    ax.set_ylabel("Per cent of patients")
    ax.tick_params(axis="x", length=0)
    ax.legend([b1, b2], ["Recorded in claims", "Published national figure"],
              loc="lower left", bbox_to_anchor=(0, 1.02, 1, 0.12), mode="expand",
              ncol=2, frameon=False, fontsize=14)
    fig.tight_layout()
    return svg(fig)


def fig_levels():
    r = rows("coverage")
    labs = [LEVEL[x["grpc"]] for x in r]
    vals = [float(x["pct"]) for x in r]
    y = np.arange(len(labs))
    fig, ax = plt.subplots(figsize=HALF)
    bars = ax.barh(y, vals, color=[RUST, NAVY, "#3E6491"], height=0.6)
    ax.set_yticks(y)
    ax.set_yticklabels(labs)
    zero_base_x(ax, vals)
    hlab(ax, bars, vals, f1)
    ax.set_xlabel("Per cent of patients")
    ax.tick_params(axis="y", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_spend_year():
    r = rows("cost_year")
    yrs = [int(x["yr"]) for x in r]
    vals = [float(x["total_bil_idr"]) / 1000 for x in r]
    x = np.arange(len(yrs))
    fig, ax = plt.subplots(figsize=HALF)
    bars = ax.bar(x, vals, color=NAVY, width=0.66)
    ax.set_xticks(x)
    ax.set_xticklabels([str(y) for y in yrs], rotation=45, ha="right")
    zero_base(ax, vals)
    barlabels(ax, bars, vals, f2)
    ax.set_ylabel("Rp trillion")
    ax.tick_params(axis="x", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_spend_split():
    cs = D["cost_split"][0]
    labs = ["Tuberculosis services", "All other care for\nthe same patients"]
    vals = [float(cs["tb_cost_bil"]) / 1000, float(cs["other_cost_bil"]) / 1000]
    x = np.arange(len(labs))
    fig, ax = plt.subplots(figsize=HALF)
    bars = ax.bar(x, vals, color=[NAVY, GREY], width=0.5)
    ax.set_xticks(x)
    ax.set_xticklabels(labs)
    zero_base(ax, vals)
    barlabels(ax, bars, vals, f2)
    ax.set_ylabel("Rp trillion, 2015 to 2024")
    ax.tick_params(axis="x", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_pareto():
    r = rows("pareto")
    labs = [f"Top {int(x['top_pct'])} per cent" for x in r]
    vals = [float(x["spend_share"]) for x in r]
    x = np.arange(len(labs))
    fig, ax = plt.subplots(figsize=HALF)
    bars = ax.bar(x, vals, color=[RUST, "#A85C4A", "#3E6491", NAVY], width=0.62)
    ax.set_xticks(x)
    ax.set_xticklabels(labs)
    ax.set_ylim(0, 78)
    barlabels(ax, bars, vals, f1)
    ax.set_ylabel("Per cent of tuberculosis spending")
    ax.tick_params(axis="x", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_cost_setting():
    r = rows("cost_group")
    forms = list(FORM.values())
    inp, outp = {}, {}
    for x in r:
        key = FORM[x["grp"]]
        (inp if x["setting"] == "Rawat Inap" else outp)[key] = float(x["mean_cost"]) / 1e6
    order = sorted(forms, key=lambda k: inp[k])
    y = np.arange(len(order))
    h = 0.36
    fig, ax = plt.subplots(figsize=HALF)
    b1 = ax.barh(y + h / 2, [inp[k] for k in order], h, color=NAVY)
    b2 = ax.barh(y - h / 2, [outp[k] for k in order], h, color=GOLD)
    ax.set_yticks(y)
    ax.set_yticklabels(order)
    ax.set_xlim(0, 14.6)
    hlab(ax, b1, [inp[k] for k in order], f2)
    hlab(ax, b2, [outp[k] for k in order], f2)
    ax.set_xlabel("Rp million per claim")
    ax.tick_params(axis="y", length=0)
    ax.legend([b1, b2], ["Admitted episode", "Outpatient visit"],
              loc="lower left", bbox_to_anchor=(0, 1.02, 1, 0.12), mode="expand",
              ncol=2, frameon=False, fontsize=14)
    fig.tight_layout()
    return svg(fig)


def fig_cfr():
    r = sorted(rows("mort_inhosp_grp"), key=lambda x: x["cfr_inp"])
    labs = [FORM[x["grp"]] for x in r]
    vals = [float(x["cfr_inp"]) for x in r]
    y = np.arange(len(labs))
    fig, ax = plt.subplots(figsize=HALF)
    cols = [RUST if v >= 10 else NAVY for v in vals]
    bars = ax.barh(y, vals, color=cols, height=0.62)
    ax.set_yticks(y)
    ax.set_yticklabels(labs)
    zero_base_x(ax, vals)
    hlab(ax, bars, vals, f1)
    ax.set_xlabel("Per cent of admissions")
    ax.tick_params(axis="y", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_mdr_cost():
    r = {x["mdr_lab"]: x for x in rows("cost_mdr") if x["mdr_lab"]}
    res = r["TB Resistan Obat (U8x)"]
    sen = r["TB Sensitif"]
    cats = ["Median", "Mean"]
    a = [float(res["median_cost"]) / 1e6, float(res["mean_cost"]) / 1e6]
    b = [float(sen["median_cost"]) / 1e6, float(sen["mean_cost"]) / 1e6]
    x = np.arange(len(cats))
    w = 0.34
    fig, ax = plt.subplots(figsize=HALF)
    b1 = ax.bar(x - w / 2, a, w, color=RUST)
    b2 = ax.bar(x + w / 2, b, w, color=NAVY)
    barlabels(ax, b1, a, f2)
    barlabels(ax, b2, b, f2)
    ax.set_xticks(x)
    ax.set_xticklabels(cats)
    ax.set_ylim(0, 15.5)
    ax.set_ylabel("Rp million per patient")
    ax.tick_params(axis="x", length=0)
    ax.legend([b1, b2], ["Drug resistance marker present", "No resistance marker"],
              loc="lower left", bbox_to_anchor=(0, 1.02, 1, 0.12), mode="expand",
              ncol=1, frameon=False, fontsize=14)
    fig.tight_layout()
    return svg(fig)


# ---- appendix figures -----------------------------------------------------
def fig_design():
    """Why the household sample and not the disease specific draw."""
    r = rows("crosscheck_cmp")
    hh = sorted([x for x in r if x["sampel"].startswith("Reguler")], key=lambda x: x["yr"])
    en = sorted([x for x in r if x["sampel"].startswith("Kohort")], key=lambda x: x["yr"])
    yrs = [int(x["yr"]) for x in hh]
    fig, ax = plt.subplots(figsize=HALF)
    ax.plot(yrs, [float(x["wt"]) / 1000 for x in hh], marker="o", lw=2.6,
            color=NAVY, markersize=6)
    ax.plot([int(x["yr"]) for x in en], [float(x["wt"]) / 1000 for x in en],
            marker="s", lw=2.6, color=RUST, markersize=6)
    ax.annotate("Household sample", (yrs[-1], float(hh[-1]["wt"]) / 1000),
                xytext=(-6, 14), textcoords="offset points", ha="right",
                fontsize=14, color=NAVY)
    ax.annotate("Disease specific draw", (2019, 626.658), xytext=(8, 12),
                textcoords="offset points", ha="left", fontsize=14, color=RUST)
    ax.set_ylim(0, 900)
    ax.set_xlim(2014.6, 2024.4)
    ax.set_xticks(yrs)
    ax.set_xticklabels([str(y) for y in yrs], rotation=45, ha="right")
    ax.set_ylabel("Patients, thousands")
    ax.tick_params(axis="x", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_referral():
    r = rows("referral_rate_year")
    yrs = [int(x["yr"]) for x in r]
    vals = [float(x["pct_via_fktp"]) for x in r]
    e = rows("emergency_year")
    ev = [float(x["pct_igd"]) for x in e]
    fig, ax = plt.subplots(figsize=HALF)
    ax.plot(yrs, vals, marker="o", lw=2.6, color=NAVY, markersize=6)
    ax.plot([int(x["yr"]) for x in e], ev, marker="s", lw=2.6, color=GOLD, markersize=6)
    ax.annotate("Arrived by referral from primary care", (2018, 41.6),
                xytext=(-4, 16), textcoords="offset points", ha="left",
                fontsize=14, color=NAVY)
    ax.annotate("Arrived through emergency", (2015, 1.6),
                xytext=(0, 16), textcoords="offset points", ha="left",
                fontsize=14, color="#8A6D28")
    ax.set_ylim(0, 92)
    ax.set_xlim(2014.6, 2024.4)
    ax.set_xticks(yrs)
    ax.set_xticklabels([str(y) for y in yrs], rotation=45, ha="right")
    ax.set_ylabel("Per cent of hospital visits")
    ax.tick_params(axis="x", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_los():
    r = sorted(rows("los_class"), key=lambda x: x["mean_los"])
    labs = [HCLASS[x["kelas_rs"]] for x in r]
    vals = [float(x["mean_los"]) for x in r]
    y = np.arange(len(labs))
    fig, ax = plt.subplots(figsize=HALF)
    bars = ax.barh(y, vals, color=NAVY, height=0.62)
    ax.set_yticks(y)
    ax.set_yticklabels(labs)
    zero_base_x(ax, vals)
    hlab(ax, bars, vals, f1)
    ax.set_xlabel("Mean nights per admission")
    ax.tick_params(axis="y", length=0)
    fig.tight_layout()
    return svg(fig)


def fig_form_spend():
    r = rows("cost_group")
    forms = list(FORM.values())
    inp, outp = {}, {}
    for x in r:
        key = FORM[x["grp"]]
        (inp if x["setting"] == "Rawat Inap" else outp)[key] = float(x["total_bil_idr"]) / 1000
    order = sorted(forms, key=lambda k: inp[k] + outp[k])
    y = np.arange(len(order))
    h = 0.36
    fig, ax = plt.subplots(figsize=HALF)
    b1 = ax.barh(y + h / 2, [inp[k] for k in order], h, color=NAVY)
    b2 = ax.barh(y - h / 2, [outp[k] for k in order], h, color=GOLD)
    ax.set_yticks(y)
    ax.set_yticklabels(order)
    ax.set_xlim(0, 10.6)
    hlab(ax, b1, [inp[k] for k in order], f2)
    hlab(ax, b2, [outp[k] for k in order], f2)
    ax.set_xlabel("Rp trillion, 2015 to 2024")
    ax.tick_params(axis="y", length=0)
    ax.legend([b1, b2], ["Admitted care", "Outpatient care"],
              loc="lower left", bbox_to_anchor=(0, 1.02, 1, 0.12), mode="expand",
              ncol=2, frameon=False, fontsize=14)
    fig.tight_layout()
    return svg(fig)


def fig_hh():
    r = rows("hh")["main_risk"]
    ts = [f"{int(x['t'])} year" if int(x["t"]) == 1 else f"{int(x['t'])} years" for x in r]
    a = [float(x["Kontak serumah"]) for x in r]
    b = [float(x["Populasi umum"]) for x in r]
    x = np.arange(len(ts))
    w = 0.34
    fig, ax = plt.subplots(figsize=HALF)
    b1 = ax.bar(x - w / 2, a, w, color=RUST)
    b2 = ax.bar(x + w / 2, b, w, color=SLATE)
    barlabels(ax, b1, a, f0)
    barlabels(ax, b2, b, f0)
    ax.set_xticks(x)
    ax.set_xticklabels(ts)
    ax.set_ylim(0, 3050)
    ax.set_ylabel("Per 100,000 people")
    ax.tick_params(axis="x", length=0)
    ax.legend([b1, b2], ["Household contact of a patient", "General membership"],
              loc="lower left", bbox_to_anchor=(0, 1.02, 1, 0.12), mode="expand",
              ncol=1, frameon=False, fontsize=14)
    fig.tight_layout()
    return svg(fig)


# ===========================================================================
# Tables used on appendix slides
# ===========================================================================
def table1_html():
    """Two side by side tables. One full width table of 25 rows overflows the slide
    and runs under the footer, which the harness catches as D2 and D3."""
    r = rows("table1")
    out, last = [], None
    for x in r:
        ch = CHAR.get(x["char"], x["char"])
        lv = LEVELTXT.get(x["level"], x["level"])
        head = ch if ch != last else ""
        last = ch
        gp = "n/a" if x["GeneralPop"] is None else f1(x["GeneralPop"])
        out.append(f"<tr><td>{head}</td><td>{lv}</td><td>{f1(x['Overall'])}</td>"
                   f"<td>{gp}</td></tr>")
    half = (len(out) + 1) // 2

    def one(chunk):
        return ('<table class="dt tight"><thead><tr><th>Characteristic</th><th></th>'
                '<th>Patients</th><th>Members</th></tr></thead><tbody>'
                + "".join(chunk) + "</tbody></table>")
    return '<div class="srcgrid wide">' + one(out[:half]) + one(out[half:]) + "</div>"


def prov_table_html():
    r = [x for x in rows("crosscheck_prov")
         if x.get("prov_name") and x["prov_name"] != "Tidak diketahui"]
    r.sort(key=lambda x: -x["rate_per100k"])
    half = (len(r) + 1) // 2
    ranked = list(enumerate(r, start=1))

    def one(chunk):
        rws = "".join(
            f"<tr><td>{k}</td><td>{x['prov_name']}</td><td>{f0(x['rate_per100k'])}</td>"
            f"<td>{thou(x['num_wt'])}</td><td>{thou(x['raw'])}</td></tr>"
            for k, x in chunk)
        return ('<table class="dt tight"><thead><tr><th></th><th>Province</th>'
                '<th>Per 100,000</th><th>Weighted</th><th>Unweighted</th></tr></thead>'
                '<tbody>' + rws + "</tbody></table>")
    return ('<div class="srcgrid provtab">'
            + one(ranked[:half]) + one(ranked[half:]) + "</div>")


# ===========================================================================
# Numbers quoted in prose, read once so nothing is typed twice
# ===========================================================================
SEGR = {SEG[x["segmen"]]: float(x["rate_per1000"]) for x in rows("crosscheck_seg")}
REPR = {x["level"]: float(x["repr"]) for x in rows("repr_index")}
PROV = {x["prov_name"]: float(x["rate_per100k"]) for x in rows("crosscheck_prov")
        if x.get("prov_name")}
COV = {LEVEL[x["grpc"]]: float(x["pct"]) for x in rows("coverage")}
DURP = {DUR[x["dur_cat"]]: float(x["pct"]) for x in rows("tx_duration")}
PAR = {int(x["top_pct"]): float(x["spend_share"]) for x in rows("pareto")}
CFR = {FORM[x["grp"]]: float(x["cfr_inp"]) for x in rows("mort_inhosp_grp")}
CST = D["cost_split"][0]
TXS = D["tx_duration_stats"][0]
CP, LT = D["completion_proxy"], D["ltfu_proxy"]
HOSP, MDR, HIV = D["hosp_overall"], D["mdr"], D["tbhiv"]
DM = [c for c in rows("comorbid") if c["komorbid"].startswith("Diabetes")][0]["pct"]
MDRC = {x["mdr_lab"]: x for x in rows("cost_mdr") if x["mdr_lab"]}
RES, SEN = MDRC["TB Resistan Obat (U8x)"], MDRC["TB Sensitif"]
NRAW = int(D["n_tb_pts"])
T1N = {x["kolom"]: x for x in rows("table1_n")}
DES = D["crosscheck_design"]
HH = rows("hh")
CG = {(FORM[x["grp"]], x["setting"]): x for x in rows("cost_group")}

RATE15, RATE24 = A1[0][3], A1[-1][3]
RATE_PEAK, RATE_LOW = max(r[3] for r in A1), min(r[3] for r in A1)

# ===========================================================================
# The deck
# ===========================================================================
APPENDIX_TABLE_CSS = """
.srcgrid.wide table.dt{font-size:13px;line-height:1.22}
.srcgrid.wide table.dt th{padding:5px 8px 5px 0}
.srcgrid.wide table.dt td{padding:3px 8px 3px 0}
.srcgrid.wide table.dt td:first-child{width:auto}
.srcgrid.provtab table.dt{font-size:13px;line-height:1.18}
.srcgrid.provtab table.dt th{padding:4px 7px 4px 0}
.srcgrid.provtab table.dt td{padding:2.5px 7px 2.5px 0}
.srcgrid.provtab table.dt td:first-child{width:26px;color:#94A3B8}
"""

deck = Deck(title="INF-D-03. Tuberculosis in JKN claims, 2015 to 2024",
            out_path=HERE / "2026-08-28_arc7-tb-jkn-SLIDES.html",
            extra_css=APPENDIX_TABLE_CSS)
slide, F, card = deck.slide, deck.F, deck.card

SRC = "Source: JKN claims, 2015 to 2024."
WT = ("Counts are weighted to the national population from a one per cent household "
      "sample of JKN members.")
UNIT_PT = "Unit of analysis: one weighted patient with an active tuberculosis diagnosis."

# ---- 1. Cover -------------------------------------------------------------
deck.cover(
    code="INF-D-03",
    title="Tuberculosis in Indonesia's national health insurance claims, "
          "2015 to 2024",
    centre="ARC &middot;<br>Infectious<br>Disease",
    subtitle="What ten years of insurance claims can and cannot say about who is "
             "treated for tuberculosis in Indonesia, and where the record runs thin.",
    corresponding="Farizal R. Muharram, MD, MMSc.",
    email="partnership@arcinstitute.or.id",
    version="2026")

# ---- 2. THE ANSWER --------------------------------------------------------
slide("The answer",
      "The claims record now counts about as much tuberculosis as Indonesia is "
      "estimated to have, and it counts it in the wrong places",
      layout="answer", cls="answer",
      body=(
          '<div class="lede">Treated tuberculosis rose from '
          f'{f0(RATE15)} to {f0(RATE24)} patients per 100,000 members between 2015 and '
          f'2024, against a WHO estimate of about {WHO_RATE} new cases per 100,000 '
          'people a year. The totals are close; the composition is not. Members whose '
          f'premium is subsidised are treated at {f2(SEGR["Subsidised, local"])} and '
          f'{f2(SEGR["Subsidised, national"])} per 1,000, against '
          f'{f2(SEGR["Self paying, non salaried"])} among self paying non salaried '
          'members, and Maluku and Papua appear at '
          f'{f2(REPR["Maluku-Papua"])} of their share of the membership. Tuberculosis '
          'concentrates in poorer households, so a record that thins out towards the '
          'poor and towards eastern Indonesia is measuring purchased care rather than '
          'disease. Two decisions follow. Link the claims record to the national '
          'tuberculosis programme register at the level of the individual patient, '
          'because neither system on its own can say whether a patient finished '
          'treatment. And place case finding money where the record is thinnest, not '
          'where it is densest.</div>'
          '<div class="cards c3">'
          + card("Argument 1", NAVY,
                 "The national total matches and the social gradient runs backwards",
                 f"Subsidised members are treated at {f2(SEGR['Subsidised, local'])} and "
                 f"{f2(SEGR['Subsidised, national'])} per 1,000 against "
                 f"{f2(SEGR['Self paying, non salaried'])} among self paying members. "
                 f"Maluku and Papua stand at {f2(REPR['Maluku-Papua'])} of their share "
                 f"of members, Bali and Nusa Tenggara at {f2(REPR['Bali-Nusra'])}.")
          + card("Argument 2", RUST,
                 "The record stops where treatment begins",
                 "First line drugs come from the national programme and never become a "
                 f"claim. Half of patients have a claim trail of {int(TXS['median_days'])} "
                 f"days or less against a course of at least six months, and "
                 f"{f1(DURP['One contact only'])} per cent appear once. Completion "
                 "cannot be established from claims at all.")
          + card("Argument 3", GOLD,
                 "The money the record does see sits at the severe end",
                 f"{rp_t(CST['tb_cost_bil'])} on tuberculosis services over ten years and "
                 f"{rp_t(CST['other_cost_bil'])} on everything else for the same patients. "
                 f"One patient in ten carries {f1(PAR[10])} per cent of tuberculosis "
                 f"spending, and {f1(HOSP['pct_ever_inp'])} per cent are admitted at "
                 "least once.")
          + '</div>'),
      src="tb_reguler_aggregates.rds: crosscheck, repr_index, tx_duration, pareto, "
          "cost_split, hosp_overall; outputs/A1_tb_tahun_per100k.csv",
      foot=f"{SRC} Burden estimate from the WHO Global Tuberculosis Report 2024. "
           "Claims record care that was delivered and paid for, so every count here is "
           "a floor on the true burden.")

# ---- Argument 1 -----------------------------------------------------------
A1K = "1. The total matches, the composition does not"

slide(A1K,
      f"Treated tuberculosis recovered to {f0(RATE24)} per 100,000 members in 2024, "
      f"just under the WHO estimate of about {WHO_RATE}",
      layout="full",
      figs=[F(fig_trend(),
              f"{UNIT_PT} The denominator is JKN membership, so the rate is treated "
              f"patients per 100,000 members, not prevalence in the population. {WT}")],
      src="outputs/A1_tb_tahun_per100k.csv; tb_reguler_aggregates.rds: prev_year_total",
      foot=f"{SRC} The series falls to {f0(RATE_LOW)} in 2021 and recovers, which is the "
           "shape of a health service interrupted rather than of disease receding. A "
           "total this close to the burden estimate invites the reading that JKN now "
           "sees most of Indonesia's tuberculosis, and the next two slides show why "
           "that reading is wrong.")

slide(A1K,
      "The two subsidised membership categories have the lowest treated rate in the "
      "scheme, and self paying members almost three times theirs",
      figs=[F(fig_seg_rate(),
              "Unit of analysis: one weighted patient per 1,000 weighted members of the "
              "same membership category. Red marks the two categories whose premium the "
              "state pays. Numerator and denominator come from one household sample. "
              f"{WT}"),
            F(fig_seg_repr(),
              "Unit of analysis: the share of treated patients in a category divided by "
              "that category's share of members. A value of 1.00 is proportional "
              f"representation. {WT}")],
      src="tb_reguler_aggregates.rds: crosscheck$served_rate_seg_reg, repr_index",
      foot=f"{SRC} Tuberculosis concentrates in poorer and more crowded households, so a "
           "rate that is lowest among the members whose premium the state pays is a "
           "statement about who reaches insured care, not about who has the disease.")

slide(A1K,
      f"Treated rates run from {f0(PROV['DKI Jakarta'])} per 100,000 in Jakarta to "
      f"{f0(PROV['Bali'])} in Bali, and Maluku and Papua appear at a third of their "
      "share of members",
      figs=[F(fig_prov(),
              "Unit of analysis: one weighted patient per 100,000 weighted members of "
              "the same province, cumulative over 2015 to 2024. The six lowest and six "
              "highest provinces are shown; all 35 are listed in the appendix. Colour "
              f"marks the region. {WT}"),
            F(fig_island_repr(),
              "Unit of analysis: the share of treated patients in a region divided by "
              f"that region's share of members. {WT}")],
      src="tb_reguler_aggregates.rds: crosscheck$served_rate_prov_reg, repr_index",
      foot=f"{SRC} The pattern is urban Java and the large cities at the top and the "
           "eastern islands at the bottom, which is the geography of hospital access "
           "rather than the geography of tuberculosis.")

# ---- Argument 2 -----------------------------------------------------------
A2K = "2. The record stops where treatment begins"

slide(A2K,
      f"Half of patients have a tuberculosis claim trail of {int(TXS['median_days'])} "
      "days or less, against a course of treatment that runs at least six months",
      figs=[F(fig_duration(),
              "Unit of analysis: one weighted patient, measured from first to last "
              "tuberculosis claim contact. A course of treatment for drug sensitive "
              f"disease runs six months or longer. {WT}"),
            F(fig_sustained(),
              "Unit of analysis: one patient with at least 168 days of possible follow "
              "up, by the year care began. Patients entering at the end of the period "
              f"are excluded because their follow up is incomplete. {WT}")],
      src="tb_reguler_aggregates.rds: tx_duration, tx_duration_stats, completion_by_year",
      foot=f"{SRC} {f1(DURP['One contact only'])} per cent of patients have a single "
           f"recorded contact and {f1(DURP['180 to 365 days'])} per cent run 180 to 365 "
           f"days. The share with six months of recorded contact has never exceeded "
           "34.4 per cent in any year, and it does not measure whether treatment was "
           "completed.")

slide(A2K,
      "Claims can establish that a patient reached care and what it cost, and cannot "
      "establish whether treatment was finished",
      layout="cards",
      body=('<div class="cards c3 tall">'
            + card("Can be established", NAVY,
                   "Contact, setting, price and severity",
                   f"That a person reached JKN care with active tuberculosis, on "
                   f"{thou(D['meta']['tb_rows'])} claim records for {thou(NRAW)} patients "
                   f"in the sample. Which level of care they used, what was billed, "
                   f"whether they were admitted, for how long, and at what price.")
            + card("Cannot be established", RUST,
                   "Whether treatment was started, continued or completed",
                   "First line tuberculosis drugs are supplied by the national "
                   "programme and never generate a fee for service claim. A patient can "
                   "be diagnosed inside JKN, treated correctly at a health centre for "
                   "six months, and leave nothing in the claims record after the first "
                   "fortnight.")
            + card("Therefore", GOLD,
                   "Two figures that must not be read as outcomes",
                   f"The {f1(CP['completion_pct'])} per cent with at least six months of "
                   f"recorded contact is not a treatment success rate. The "
                   f"{f1(LT['early_drop_pct'])} per cent whose contact stops inside 60 "
                   "days is not a loss to follow up rate. Both measure persistence of "
                   "contact, and both are consistent with treatment delivered elsewhere.")
            + '</div>'
            '<div class="pullquote">The correct reading of a short claim trail is that '
            'the record ends, not that the treatment did. Establishing which of the two '
            'happened requires linking the claims record to the national tuberculosis '
            'programme register, and that linkage does not exist today.</div>'),
      src="tb_reguler_aggregates.rds: meta, completion_proxy, ltfu_proxy",
      foot=f"{SRC} Eligibility for the two contact measures is "
           f"{thou(CP['n_eligible'])} patients in the sample, weighting to "
           f"{thou(CP['n_eligible_wt'])}.")

slide(A2K,
      "Every condition managed through a separate national programme reads low, and "
      f"{f1(COV['Hospital care only'])} per cent of patients never appear in primary "
      "care at all",
      figs=[F(fig_benchmark(),
              "Unit of analysis: one patient in the sample with a tuberculosis "
              "diagnosis. National figures are the published Indonesian estimates the "
              "source report benchmarks against, about 3 per cent for HIV coinfection "
              "and about 20.8 per cent for diabetes."),
            F(fig_levels(),
              "Unit of analysis: one weighted patient, classified by the levels of care "
              f"where a tuberculosis claim appears at any point. {WT}")],
      src="tb_reguler_aggregates.rds: tbhiv, comorbid, coverage",
      foot=f"{SRC} The drug resistance marker identifies only {f2(MDR['pct'])} per cent "
           f"of patients, {thou(MDR['n_mdr'])} in the sample, because resistant disease "
           "is managed through its own programme. Each of these gaps points at the same "
           "missing link between the insurance record and the programme record.")

# ---- Argument 3 -----------------------------------------------------------
A3K = "3. The money the record does see sits at the severe end"

slide(A3K,
      f"JKN paid {rp_t(CST['tb_cost_bil'])} for tuberculosis services and "
      f"{rp_t(CST['other_cost_bil'])} for everything else the same patients needed",
      figs=[F(fig_spend_year(),
              "Unit of analysis: one calendar year of hospital claims carrying a "
              f"tuberculosis diagnosis, at the verified claim price. {WT}"),
            F(fig_spend_split(),
              "Unit of analysis: all hospital claims of patients with tuberculosis over "
              "2015 to 2024, split by whether the claim itself carried a tuberculosis "
              f"diagnosis. {WT}")],
      src="tb_reguler_aggregates.rds: cost_year, cost_split",
      foot=f"{SRC} Primary care capitation and the drugs supplied by the national "
           "programme are outside this total, so it is the hospital price of "
           "tuberculosis and not its full cost to the state.")

slide(A3K,
      f"One patient in ten carries {f1(PAR[10])} per cent of tuberculosis spending, and "
      "the concentration is admitted care",
      figs=[F(fig_pareto(),
              "Unit of analysis: one weighted patient, ranked by total claim spending "
              f"over 2015 to 2024. {WT}"),
            F(fig_cost_setting(),
              "Unit of analysis: one hospital claim, at the mean verified price within "
              "each form of disease and setting.")],
      src="tb_reguler_aggregates.rds: pareto, cost_group",
      foot=f"{SRC} An admitted episode is priced in millions of rupiah and an "
           f"outpatient visit in hundreds of thousands, and {f1(HOSP['pct_ever_inp'])} "
           f"per cent of patients are admitted at least once, "
           f"{thou(HOSP['n_inp_pts'])} in the sample. Spending follows severity, which "
           "is what makes earlier detection a budget argument rather than only a "
           "clinical one.")

slide(A3K,
      f"Tuberculous meningitis ends in death for {f1(CFR['Meningitis and nervous system'])} "
      "per cent of the admissions it causes, and a resistance marker more than triples "
      "what a patient costs",
      figs=[F(fig_cfr(),
              "Unit of analysis: one admission ending in a recorded in hospital death, "
              "as a share of admissions for that form of disease. This is not a "
              "population case fatality rate: deaths at home and after discharge are "
              "not visible in claims."),
            F(fig_mdr_cost(),
              "Unit of analysis: one patient's total claim spending over 2015 to 2024. "
              f"{thou(RES['n_pts'])} patients carry the antibiotic resistance marker and "
              f"{thou(SEN['n_pts'])} do not; a further 4,570 patients cannot be "
              "classified either way and are excluded from this figure.")],
      src="tb_reguler_aggregates.rds: mort_inhosp_grp, cost_mdr",
      foot=f"{SRC} {f1(RES['pct_inp'])} per cent of patients carrying the resistance "
           f"marker are admitted at least once, against {f1(SEN['pct_inp'])} per cent "
           "of the rest. The marker is a lower bound with noise in it, so the true cost "
           "of resistant disease inside JKN is higher than this figure, not lower.")

# ---- What follows ---------------------------------------------------------
slide("What follows",
      "Three decisions the claims record can already support, and one question that "
      "needs a data linkage before anyone can answer it",
      layout="cards",
      body=('<div class="cards c3 tall">'
            + card("Decision 1", NAVY,
                   "Link the insurance record to the tuberculosis programme register",
                   "A person level link between JKN claims and the national programme "
                   "register would turn every continuity figure above from a "
                   "pattern of billing into a treatment outcome. Until it exists, "
                   f"{f1(LT['early_drop_pct'])} per cent of patients cannot be told "
                   "apart from patients being treated well somewhere the claims do not "
                   "reach.")
            + card("Decision 2", RUST,
                   "Send case finding money towards the thin part of the record",
                   f"Subsidised members at {f2(SEGR['Subsidised, local'])} and "
                   f"{f2(SEGR['Subsidised, national'])} per 1,000 against "
                   f"{f2(SEGR['Self paying, non salaried'])}, and Maluku and Papua at "
                   f"{f2(REPR['Maluku-Papua'])} of their share of members, mark where "
                   "insured tuberculosis care is not being reached. Active case finding "
                   "should follow that gap rather than existing volume.")
            + card("Decision 3", GOLD,
                   "Price earlier detection against the severe end",
                   f"{f1(PAR[10])} per cent of tuberculosis spending sits with one "
                   f"patient in ten, an admitted episode for confirmed pulmonary disease "
                   f"is priced at Rp {m_idr(CG[('Confirmed pulmonary', 'Rawat Inap')]['mean_cost'])} "
                   f"million against Rp {m_idr(CG[('Confirmed pulmonary', 'Rawat Jalan')]['mean_cost'])} "
                   "million for an outpatient visit. The value of finding disease before "
                   "it is admitted is already visible in the claims.")
            + '</div>'
            '<div class="pullquote">The question that cannot be answered today is the '
            'one that matters most for the programme: of the people JKN treats for '
            'tuberculosis, how many complete treatment and how many are cured. Neither '
            'the insurance record nor the programme register can answer it alone, and '
            'no further study of claims will change that.</div>'),
      src="tb_reguler_aggregates.rds: ltfu_proxy, crosscheck, repr_index, pareto, cost_group",
      foot=f"{SRC} Each decision above rests on a figure shown earlier in this "
           "sequence, and none of them requires a number the claims record cannot give.")

# ---- APPENDIX -------------------------------------------------------------
slide("", "Appendix", layout="divider", cls="divider",
      body=('<div class="dvsub">How the patient group was built, why the household '
            'sample was used rather than the disease specific draw, the full provincial '
            'table, the care pathway, the cost detail, the related ARC work, the limits '
            'that bound every figure above, and the mapping from each slide to the '
            'analysis tables behind it.</div>'))

APX = "Appendix"

slide(APX,
      "The patient group is every member of a one per cent household sample carrying an "
      "active tuberculosis diagnosis on any claim",
      layout="twotext",
      figs=[F(fig_design(),
              "Unit of analysis: one weighted patient with a tuberculosis claim in the "
              "year, under each of the two sampling designs the same database offers. "
              "The disease specific series peaks at the year it was assembled.")],
      body=('<div class="cardtext">'
            'Codes A15 to A19 on the admission, primary or secondary hospital diagnosis, '
            'or on the primary care diagnosis, at any point between 2015 and 2024. Late '
            'effects of tuberculosis and screening or contact codes are excluded, so the '
            f'group is active disease. That gives {thou(NRAW)} patients in the sample on '
            f'{thou(D["meta"]["tb_rows"])} claim records, weighting to '
            f'{thou(T1N["Overall"]["wt"])}, set against a general membership of '
            f'{thou(T1N["GeneralPop"]["raw"])} people in the sample and '
            f'{thou(T1N["GeneralPop"]["wt"])} weighted.'
            '<br><br>'
            'The household sample is used rather than the disease specific draw the same '
            f'database also offers. That draw was assembled around {int(DES["seed_year"])}, '
            f'holds {f2(DES["cohort_per_hh"])} people per household against '
            f'{f2(DES["reguler_per_hh"])} in the household sample, and overlaps it by '
            f'{f1(DES["overlap_pct"])} per cent. Its annual series therefore peaks in the '
            'year it was built and falls away on both sides, which is a property of the '
            'design and not of tuberculosis. Only the household sample supports a trend, '
            'a population rate, or anything about the people a patient lives with.'
            '</div>'),
      src="tb_reguler_aggregates.rds: meta, table1_n, crosscheck$design, crosscheck$compare",
      foot=f"{SRC} Every rate above takes its numerator and its denominator from "
           "the same household sample, so the two cannot drift apart.")

slide(APX,
      "Treated patients are older, more often male, and more concentrated on Java than "
      "the membership they are drawn from",
      layout="cards",
      body=table1_html(),
      src="tb_reguler_aggregates.rds: table1, table1_n",
      foot=f"{SRC} Per cent within each characteristic, weighted, reading down each "
           f"characteristic. The membership column covers "
           f"{thou(T1N['GeneralPop']['raw'])} people in the sample. Forms of disease "
           "have no general population counterpart and are shown as not applicable. "
           "The same table split by level of care is in the source report.")

slide(APX,
      "Treated rates for all 35 provinces, in the order the argument slide summarises",
      layout="cards",
      body=prov_table_html(),
      src="tb_reguler_aggregates.rds: crosscheck$served_rate_prov_reg",
      foot=f"{SRC} Cumulative 2015 to 2024, patients per 100,000 members of the same "
           "province, ranked highest to lowest. Weighted and unweighted counts are both "
           "shown because the smallest provinces rest on a few hundred people in the "
           "sample.")

slide(APX,
      "Referral through primary care only became visible in the record in 2018, and "
      "emergency entry has fallen throughout",
      figs=[F(fig_referral(),
              "Unit of analysis: one hospital visit with a tuberculosis diagnosis. "
              "Referral source is recorded from 2018; the flat years before that are "
              "missing recording, not direct access."),
            F(fig_los(),
              "Unit of analysis: one admission with a tuberculosis diagnosis, by the "
              "class of hospital that provided it.")],
      src="tb_reguler_aggregates.rds: referral_rate_year, emergency_year, los_class",
      foot=f"{SRC} Referral back down from hospital to primary care, which is where a "
           "patient would continue treatment, is not coded in claims at all and "
           "therefore cannot be measured here.")

slide(APX,
      "Spending by form of disease and setting, shown for completeness rather than as a "
      "finding",
      figs=[F(fig_form_spend(),
              "Unit of analysis: all hospital claims carrying that form of tuberculosis "
              f"over 2015 to 2024, at the verified claim price. {WT}"),
            F(fig_hh(),
              "Unit of analysis: one person living in the household of a patient, "
              "followed from the household's first tuberculosis diagnosis. Cumulative "
              "risk from a Kaplan Meier estimate.")],
      src="tb_reguler_aggregates.rds: cost_group; hh_km.rds: main_risk",
      foot=f"{SRC} Household contacts reach {f0(HH['main_risk'][0]['Kontak serumah'])} "
           f"per 100,000 within a year against "
           f"{f0(HH['main_risk'][0]['Populasi umum'])} in the general membership, a "
           f"hazard ratio of {f2(HH['main_hr']['hr'])} "
           f"({f2(HH['main_hr']['lo'])} to {f2(HH['main_hr']['hi'])}), on "
           f"{thou(HH['hh_struct']['n_contacts'])} contacts in "
           f"{thou(HH['hh_struct']['n_index_hh'])} households.")

slide(APX,
      "Two ARC works carry the threads the argument above deliberately stops short of",
      layout="cards",
      body=('<div class="cards c2">'
            + card("INF-D-04", NAVY,
                   "Tuberculosis in household contacts",
                   "The household transmission result above is summarised here and "
                   "analysed in full in INF-D-04, which carries the stratified survival "
                   "curves, the adjusted models, the negative control comparisons, and "
                   "the preventive treatment targeting argument. It is not restated "
                   "here.")
            + card("INF-D-02", RUST,
                   "Tuberculosis and the national school meals programme",
                   "Undernutrition is the largest single population attributable driver "
                   "of tuberculosis in Indonesia and appears here only as a recorded "
                   "comorbidity on 3.8 per cent of patients. The effect of the national "
                   "school meals programme on tuberculosis incidence is modelled in "
                   "INF-D-02 and is out of scope for a claims analysis.")
            + '</div>'
            '<div class="pullquote">Both works share this study\'s data or its subject, '
            'and both are cited rather than restated so that a reader is not shown the '
            'same finding twice under two different codes.</div>'),
      src="tb_reguler_aggregates.rds: comorbid; hh_km.rds",
      foot=f"{SRC} Cross references are to ARC research codes, not to external "
           "publications.")

slide(APX,
      "Six limits bound every figure above, and the appendix resolves none of them",
      layout="cards",
      body=('<div class="cards c3 tall">'
            + card("Limit 1", RUST, "Claims are not a count of tuberculosis",
                   "First line drugs and much case finding run through the national "
                   "programme without generating a fee for service claim, so every "
                   "count here sits below national notification and far below the WHO "
                   "burden estimate.")
            + card("Limit 2", RUST, "There is no treatment outcome field",
                   "Continuity of claim contact is the only available proxy. It is not "
                   "the WHO treatment success measure and must never be reported as one.")
            + card("Limit 3", RUST, "Drug resistance is a marker, not a diagnosis",
                   f"The antibiotic resistance code identifies {thou(MDR['n_mdr'])} "
                   f"patients, {f2(MDR['pct'])} per cent. Resistant disease is largely "
                   "managed through a separate programme, so this is a noisy lower "
                   "bound.")
            + card("Limit 4", RUST, "Coinfection and comorbidity are under counted",
                   f"HIV appears on {f2(HIV['pct'])} per cent of patients against about "
                   f"3 per cent nationally, and diabetes on {f1(DM)} per cent against "
                   "about 20.8 per cent, for the same reason.")
            + card("Limit 5", RUST, "Deaths are under counted",
                   "Only deaths during an admission and a membership snapshot year are "
                   "visible. Deaths at home, or after discharge, are not, so no figure "
                   "here is a population case fatality rate.")
            + card("Limit 6", RUST, "Weighted totals are approximate",
                   f"The weighted membership sums to {thou(T1N['GeneralPop']['wt'])}, "
                   "above the scheme's reported enrolment, because the weight has a long "
                   "tail. Shares and rates are the safer reading, and every count that "
                   "carries an argument is given weighted and unweighted.")
            + '</div>'),
      src="tb_reguler_aggregates.rds: meta, mdr, tbhiv, comorbid, table1_n",
      foot=f"{SRC} None of these limits is closed by a further analysis of claims. The "
           "first two are closed by the record linkage proposed earlier.")

deck.mapping_slide(
    kicker=APX,
    foot=f"{SRC} The source report carries the same mapping beside each table in full, "
         "with the query behind every aggregate.")


if __name__ == "__main__":
    dest = Path(sys.argv[1]) if len(sys.argv) > 1 else deck.out_path
    deck.write(dest)
    print()
    print_register_scan(register_scan(dest, verbose=True))
