"""Refresh the LaTeX tables and print figures from the R analysis outputs."""
import argparse
import os
from pathlib import Path
import shutil
import subprocess
from tempfile import TemporaryDirectory
from urllib.parse import urlsplit

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
from matplotlib.ticker import MaxNLocator, FormatStrFormatter
import numpy as np
import pandas as pd

HERE = Path(__file__).resolve().parent
RESULTS = HERE.parent / "results"
ART = HERE / "assets"
ART.mkdir(exist_ok=True)
METHODS = ["Ridge", "GAM", "Random forest"]
plt.rcParams.update({
    "font.family": "STIXGeneral", "font.size": 9, "mathtext.fontset": "stix",
    "axes.spines.top": False, "axes.spines.right": False, "axes.linewidth": .65,
    "xtick.direction": "out", "ytick.direction": "out", "xtick.major.size": 3,
    "ytick.major.size": 3, "legend.frameon": False, "pdf.fonttype": 42,
    "figure.facecolor": "white", "axes.facecolor": "white",
})


def read(name):
    return pd.read_csv(RESULTS / f"{name}.csv")


def save(fig, name):
    fig.savefig(ART / name, metadata={"CreationDate": None, "ModDate": None})
    plt.close(fig)


def latex_text(value):
    replacements = {"\\": r"\textbackslash{}", "&": r"\&", "%": r"\%", "$": r"\$",
                    "#": r"\#", "_": r"\_", "{": r"\{", "}": r"\}", "~": r"\textasciitilde{}",
                    "^": r"\textasciicircum{}"}
    return "".join(replacements.get(c, c) for c in value)


def write_table(name, command, rows):
    lines = [" & ".join(row) + r" \\" for row in rows]
    content = "\\newcommand{\\" + command + "}{%\n" + "\n".join(lines) + "%\n}\n"
    (ART / name).write_text(content, encoding="utf-8")


def build_tables():
    ranks = read("test_ranking").set_index(["method", "features"])
    chosen = read("tuning_choices").set_index(["method", "features"])
    valid = read("validation")
    rows = []
    for method in ("Persistence", "Interpolation"):
        v = valid[valid.method == method]
        score = np.average(v.mae, weights=v.n_dates)
        t = ranks.loc[(method, "Benchmark"), "mean_daily_mae"]
        rows.append([method, "Fixed rule", "---", f"{score:.5f}", f"{t:.5f}"])
    settings = {"Ridge": r"$\lambda$", "GAM": r"$k$", "Random forest": "Depth"}
    for method in METHODS:
        for features, label in [("Own", "Own"), ("Neighbors", "Own + neighbors")]:
            choice = chosen.loc[(method, features)]
            t = ranks.loc[(method, features), "mean_daily_mae"]
            rows.append([method, label, f"{settings[method]} = {int(choice.value)}",
                         f"{choice.mae:.5f}", f"{t:.5f}"])
    for column in (3, 4):
        best = min(range(len(rows)), key=lambda i: float(rows[i][column]))
        rows[best][column] = r"\textbf{" + rows[best][column] + "}"
    rows[2][0] = r"\midrule " + rows[2][0]
    write_table("scores.tex", "scorerows", rows)
    trip = read("triplet_scores").query("band == 'All'").set_index(["method", "outcome"])
    rows = []
    for method, label in [("Persistence", "Carry forward"), ("Interpolation", "Close the gap"),
                          ("Global shrinkage", "One retention fraction"),
                          ("Spread shrinkage", "Spread-specific retention")]:
        rows.append([label, f"{trip.loc[(method, 'Local gap'), 'mae']:.6f}",
                     f"{trip.loc[(method, 'Contract IV'), 'mae']:.6f}"])
    write_table("triplets.tex", "tripletrows", rows)
    gains = read("neighbor_contrasts").set_index("method")
    contrasts = read("paper_fit_contrasts").set_index(["reference", "candidate"])
    coef = read("ridge_standardized").set_index("variable")
    effects = read("gam_smooth_summary").set_index("variable")
    importance = read("forest_importance").set_index("variable")
    numerals = {}
    for name, model in [("persistMAE", ("Persistence", "Benchmark")),
                        ("interpMAE", ("Interpolation", "Benchmark")),
                        ("forestMAE", ("Random forest", "Own"))]:
        numerals[name] = f"{ranks.loc[model, 'mean_daily_mae']:.5f}"
    for key, model in [("ridgeGain","Ridge"), ("gamGain","GAM"), ("forestGain","Random forest")]:
        row = gains.loc[model]
        numerals[key] = f"{row.mean_gain:+.5f}"
        numerals[key+"CI"] = f"[{row.lower_95:.5f}, {row.upper_95:.5f}]"
        numerals[key+"Wins"] = str(int(row.days_improved))
    for key, ref in [("forestVsPersist", "Persistence"), ("forestVsRidge", "Ridge + neighbors")]:
        row = contrasts.loc[(ref, "Random forest, own")]
        numerals[key] = f"{row.gain:+.5f}"
        numerals[key+"CI"] = f"[{row.lower_95:.5f}, {row.upper_95:.5f}]"
    numerals.update({
        "ridgeCorrection": f"{coef.loc['interp_gap','neighbors']:+.5f}",
        "ridgeSlope": f"{coef.loc['neighbor_slope','neighbors']:+.5f}",
        "gamLow": f"{effects.loc['interp_gap','effect_p05']:+.4f}",
        "gamHigh": f"{effects.loc['interp_gap','effect_p95']:+.4f}",
        "forestExpiry": f"{importance.loc['T','own']:.4f}",
        "forestWidth": f"{importance.loc['bracket_width','neighbors']:.4f}",
        "forestCorrection": f"{importance.loc['interp_gap','neighbors']:.5f}",
    })
    (ART / "numbers.tex").write_text("".join(
        "\\newcommand{\\" + name + "}{" + value + "}\n" for name, value in numerals.items()
    ), encoding="utf-8")


def gain_figure():
    data = read("neighbor_contrasts").set_index("method").loc[METHODS]
    fig, ax = plt.subplots(figsize=(6.4, 1.72))
    fig.subplots_adjust(left=.16, right=.97, top=.94, bottom=.31)
    ax.axvline(0, color=".38", lw=.8, ls="--")
    y = np.arange(len(data))[::-1]
    ax.errorbar(data.mean_gain, y, xerr=[data.mean_gain-data.lower_95, data.upper_95-data.mean_gain],
                fmt="o", color="black", lw=1.15, markersize=4.3, capsize=3)
    ax.set(yticks=y, yticklabels=METHODS, ylim=(-.5,2.5), xlim=(-.012,.0102),
           xlabel="Own-only MAE minus augmented MAE (IV points)")
    ax.set_xticks([-.010,-.005,0,.005,.010], ["−0.010","−0.005","0","0.005","0.010"])
    ax.spines["left"].set_visible(False)
    ax.tick_params(axis="y", length=0, pad=5)
    save(fig, "neighbor-gains.pdf")


def fitted_curves():
    ridge = read("ridge_validation")
    gam = read("gam_smooth_grid").query("variable == 'interp_gap'").sort_values("x_display")
    fig, (a, b) = plt.subplots(1, 2, figsize=(6.45, 2.16))
    fig.subplots_adjust(left=.095, right=.976, bottom=.245, top=.84, wspace=.48)
    for key, label, ls, marker in [("Own","Own","-","o"), ("Neighbors","Own + neighbors","--","s")]:
        r = ridge[ridge.features == key].sort_values("value")
        a.plot(r.value, r.mae, ls=ls, marker=marker, lw=.95, ms=3.2, mfc="white", color="black", label=label)
    a.set(xscale="log", xlabel="Penalty (log scale)", ylabel="Validation MAE (IV points)")
    a.set_xticks([.001,.1,1,10,100],[".001",".1","1","10","100"])
    a.set_yticks([.446,.448,.450])
    a.legend(fontsize=7.5, loc="upper right", borderaxespad=.12, labelspacing=.12)
    b.fill_between(gam.x_display, gam.lower, gam.upper, color=".85", linewidth=0)
    b.axhline(0,color=".4",lw=.65,ls="--")
    b.plot(gam.x_display, gam.effect, color="black", lw=1.2)
    b.set(xlabel="Neighbor correction (IV points)", ylabel="Fitted effect (IV points)")
    b.xaxis.set_major_locator(MaxNLocator(4)); b.yaxis.set_major_locator(MaxNLocator(4))
    b.xaxis.set_major_formatter(FormatStrFormatter("%.2f"))
    for ax, label in [(a,"(a) Ridge"),(b,"(b) Additive model")]:
        ax.set_title(label, loc="left", fontsize=10)
    save(fig,"fitted-curves.pdf")


def importance_figure():
    data = read("forest_importance").set_index("variable")
    order = ["T", "log_moneyness", "iv_pp", "rel_spread", "is_put", "bracket_width", "neighbor_slope", "interp_gap"]
    data = data.loc[order]
    labels = ["Time to expiry","Log moneyness","Current IV","Relative spread","Put indicator",
              "Bracket width","Neighbor slope","Neighbor correction"]
    fig, ax = plt.subplots(figsize=(6.4, 1.95))
    fig.subplots_adjust(left=.23, right=.96, top=.98, bottom=.24)
    y = np.arange(len(data))[::-1]
    ax.plot(data.own,y+.15,"o",mfc="white",mec="black",ms=4,lw=0,label="Own only")
    ax.plot(data.neighbors,y-.15,"s",color="black",ms=3.4,lw=0,label="Own + neighbors")
    ax.set(yticks=y,yticklabels=labels,xlim=(-.0006,.036), ylim=(-.6,len(y)-.4),
           xlabel="Increase in out-of-bag MSE after permutation (squared IV points)")
    ax.set_xticks([0,.01,.02,.03],["0","0.01","0.02","0.03"])
    ax.spines["left"].set_visible(False)
    ax.tick_params(axis="y", length=0, labelsize=8.6)
    ax.legend(fontsize=8,loc="lower right",borderaxespad=.25)
    save(fig,"forest-importance.pdf")


def compile_pdf():
    compiler = shutil.which("pdflatex")
    if compiler is None:
        raise SystemExit("Install pdfLaTeX, or open main.tex and assets/ in Overleaf.")
    with TemporaryDirectory(prefix="paper-build-", dir=HERE) as tmp:
        options = [compiler, "-interaction=nonstopmode", "-halt-on-error", "-file-line-error",
                   "-jobname=SPXW_Report", f"-output-directory={tmp}", "main.tex"]
        for _ in range(2):
            built = subprocess.run(options, cwd=HERE, stdout=subprocess.PIPE,
                                   stderr=subprocess.STDOUT, text=True, errors="replace")
            if built.returncode:
                raise SystemExit("\n".join(built.stdout.splitlines()[-28:]))
        (Path(tmp) / "SPXW_Report.pdf").replace(HERE / "SPXW_Report.pdf")
    print("Built report/SPXW_Report.pdf")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--compile", action="store_true", help="Also build the report PDF.")
    args = parser.parse_args()
    build_tables()
    gain_figure()
    fitted_curves()
    importance_figure()
    authors = os.environ.get("SPXW_AUTHORS") or "Xuanrui Zhang, Shiyu Kang, Davis Scheskie, David Kim"
    author_tex = r"\quad ".join(latex_text(x.strip()) for x in authors.split(","))
    repo = os.environ.get("SPXW_REPO_URL") or "https://github.com/zhan9719-byte/stat4052-spxw-volatility"
    url = urlsplit(repo)
    if url.scheme != "https" or not url.netloc or any(c in repo for c in "{}\\%#\n\r "):
        raise ValueError("SPXW_REPO_URL must be an HTTPS repository URL.")
    (ART / "project.tex").write_text(
        r"\newcommand{\projectauthors}{" + author_tex + "}\n" +
        r"\newcommand{\projecturl}{" + repo + "}\n", encoding="utf-8")
    if args.compile:
        compile_pdf()
