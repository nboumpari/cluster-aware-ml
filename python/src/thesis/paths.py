"""Project paths, all anchored at the repository root.

Import these instead of hard-coding paths, so R and Python read/write the same
locations:

    from thesis import paths
    df = pd.read_csv(paths.RAW / "diabetic_data.csv")
    fig.savefig(paths.FIGURES / "my_plot.png")
"""

from __future__ import annotations

from pathlib import Path


def _find_root() -> Path:
    """Walk up from this file until the repo root is found."""
    for parent in Path(__file__).resolve().parents:
        if (parent / "pyproject.toml").exists() or (parent / ".git").exists():
            return parent
    # in case neither marker is found, this file sits 3 levels below the root
    return Path(__file__).resolve().parents[3]


ROOT = _find_root()

DATA = ROOT / "data"
RAW = DATA / "raw"
INTERIM = DATA / "interim"
PROCESSED = DATA / "processed"
EXTERNAL = DATA / "external"

OUTPUTS = ROOT / "outputs"
FIGURES = OUTPUTS / "figures" / "python"
TABLES = OUTPUTS / "tables" / "python"
MODELS = OUTPUTS / "models" / "python"

REPORT = ROOT / "report"

# create the output folders up front so saving never fails on a missing folder
for _p in (INTERIM, PROCESSED, FIGURES, TABLES, MODELS):
    _p.mkdir(parents=True, exist_ok=True)
