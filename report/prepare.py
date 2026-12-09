"""Refresh the LaTeX tables and include the original color figures from the R analysis."""
import argparse
import os
from pathlib import Path
import shutil
import subprocess
from tempfile import TemporaryDirectory
from urllib.parse import urlsplit

import numpy as np
import pandas as pd

HERE = Path(__file__).resolve().parent
RESULTS = HERE.parent / "results"
ART = HERE / "assets"
ART.mkdir(exist_ok=True)
METHODS = ["Ridge", "GAM", "Random forest"]
FIGURE_FILES = (
    "test_mae.png",
    "daily_neighbor_gain.png",
    "ridge_validation.png",
    "gam_partial_effects.png",
    "forest_importance.png",
    "spread_shrinkage_gain.png",
)


def read(name):
    return pd.read_csv(RESULTS / f"{name}.csv")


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
    for filename in FIGURE_FILES:
        shutil.copyfile(HERE.parent / "figures" / filename, ART / filename)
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
