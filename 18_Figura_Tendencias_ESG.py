# ============================================================================
# 18_Figura_Tendencias_ESG.py
#
# Propósito
#   Dibujar la figura de tendencias del Material Suplementario: media anual de
#   los puntajes de pilares de LSEG, 2011-2023.
#     (a) Environmental Pillar Score.
#     (b) Pilares ambiental, social y de gobernanza.
#     (c) Environmental Pillar Score por grupo de industria
#         (Retail y Food and hospitality).
#   Cada línea es la media anual entre las empresas con puntaje ese año.
#
# Entrada: 01_inputs_congelados/ceo/04_BasePanelESG_SentEmoc.csv
# Salida: fig_tendencia_esg_panel.pdf
# ============================================================================

from pathlib import Path
import pandas as pd
import matplotlib.pyplot as plt

BASE = Path(__file__).resolve().parent
d = pd.read_csv(
    BASE / "01_inputs_congelados" / "ceo" / "04_BasePanelESG_SentEmoc.csv",
    usecols=["RIC", "Year.x", "Industry_Group", "Environmental Pillar Score",
             "Social Pillar Score", "Governance Pillar Score"],
).rename(columns={"Year.x": "Year"})

m = d.groupby("Year")[["Environmental Pillar Score", "Social Pillar Score",
                       "Governance Pillar Score"]].mean()
g = d.groupby(["Year", "Industry_Group"])["Environmental Pillar Score"].mean().unstack()
yrs = m.index
GREEN, ORANGE, BLUE = "#1b6b5a", "#d98e04", "#2b5c9e"

plt.rcParams.update({"font.size": 9, "axes.titlesize": 9, "axes.labelsize": 9,
                     "legend.fontsize": 8, "xtick.labelsize": 7, "ytick.labelsize": 7,
                     "axes.spines.top": False, "axes.spines.right": False,
                     "legend.frameon": False, "pdf.fonttype": 42,
                     # Misma fuente que el Material Suplementario (Latin Modern)
                     "font.family": "serif", "font.serif": ["Latin Modern Roman"],
                     "mathtext.fontset": "cm", "axes.unicode_minus": False})
fig, axs = plt.subplots(1, 3, figsize=(6.86, 2.6), sharey=True, layout="constrained")
axs[0].plot(yrs, m["Environmental Pillar Score"], color=GREEN, marker="o", ms=3, lw=1.5)
axs[0].set_title("Environmental", loc="left")
axs[1].plot(yrs, m["Governance Pillar Score"], color="#a6a6a6", marker="^", ms=3, lw=1.5, label="Governance")
axs[1].plot(yrs, m["Social Pillar Score"], color="#6b6b6b", marker="s", ms=3, lw=1.5, label="Social")
axs[1].plot(yrs, m["Environmental Pillar Score"], color=GREEN, marker="o", ms=3, lw=1.5, label="Environmental")
axs[1].set_title("E, S, and G pillars", loc="left")
axs[1].legend(loc="upper left", handlelength=1.6, borderaxespad=0.2)
axs[2].plot(yrs, g["Food Services"], color=BLUE, marker="D", ms=3, lw=1.5, label="Food and hospitality")
axs[2].plot(yrs, g["Retail"], color=ORANGE, marker="s", ms=3, lw=1.5, label="Retail")
axs[2].set_title("Environmental, by industry group", loc="left")
axs[2].legend(loc="upper left", handlelength=1.6, borderaxespad=0.2)
axs[0].set_ylabel("Mean pillar score (0–100)")
for a, letter in zip(axs, "abc"):
    a.set_xlabel("Year")
    a.set_xticks([2011, 2014, 2017, 2020, 2023])
    a.set_ylim(28, 76)
    a.set_yticks(range(30, 76, 5))
    a.yaxis.grid(True, color="#dddddd", lw=0.6)
    a.set_axisbelow(True)
    a.margins(x=0.05)
    a.text(-0.18, 1.02, letter, transform=a.transAxes, fontweight="bold", fontsize=10)
fig.savefig(BASE / "fig_tendencia_esg_panel.pdf", bbox_inches="tight")
