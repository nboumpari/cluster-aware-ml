"""Shared helpers for the MSc thesis Python analysis.

Importable from any notebook once the project is installed with ``uv sync``:

    import thesis
    from thesis import paths, utils, SEED
"""

from . import paths, utils
from .utils import SEED, add_target, load_raw_encounters, save_fig

__all__ = [
    "paths",
    "utils",
    "SEED",
    "load_raw_encounters",
    "add_target",
    "save_fig",
]
