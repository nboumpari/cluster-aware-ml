"""Shared utilities for the Python analysis."""

from __future__ import annotations

from pathlib import Path

import pandas as pd

from . import paths

SEED = 42

# the raw file writes missing values as "?"
NA_VALUES = ["", "NA", "?"]


def load_raw_encounters() -> pd.DataFrame:
    """Load the raw encounter table, mapping '?' to NaN."""
    return pd.read_csv(paths.RAW / "diabetic_data.csv", na_values=NA_VALUES)


def add_target(df: pd.DataFrame) -> pd.DataFrame:
    """Add ``readmit_30d`` = 1 if ``readmitted == '<30'`` else 0."""
    df = df.copy()
    df["readmit_30d"] = (df["readmitted"] == "<30").astype(int)
    return df


def save_fig(fig, filename: str, dpi: int = 300) -> Path:
    """Save a matplotlib figure under outputs/figures/python/."""
    out = paths.FIGURES / filename
    fig.savefig(out, dpi=dpi, bbox_inches="tight")
    return out
