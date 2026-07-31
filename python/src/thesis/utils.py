"""Shared utilities for the Python analysis (kept in sync with R/functions/utils.R)."""

from __future__ import annotations

from pathlib import Path

import pandas as pd

from . import paths

# One project-wide seed (matches the R side).
SEED = 42

# Missing-value markers in the raw data ("?" is the dataset's NA marker).
NA_VALUES = ["", "NA", "?"]


def load_raw_encounters() -> pd.DataFrame:
    """Load the raw encounter table, mapping '?' to NaN."""
    return pd.read_csv(paths.RAW / "diabetic_data.csv", na_values=NA_VALUES)


def add_target(df: pd.DataFrame) -> pd.DataFrame:
    """Add ``readmit_30d`` = 1 if ``readmitted == '<30'`` else 0.

    Mirrors ``add_target()`` in R/functions/utils.R so both stacks use the
    identical target definition.
    """
    df = df.copy()
    df["readmit_30d"] = (df["readmitted"] == "<30").astype(int)
    return df


def save_fig(fig, filename: str, dpi: int = 300) -> Path:
    """Save a matplotlib figure under outputs/figures/python/."""
    out = paths.FIGURES / filename
    fig.savefig(out, dpi=dpi, bbox_inches="tight")
    return out
