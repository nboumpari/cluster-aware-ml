# Python implementation

The environment is created with `uv sync` (from the repo root) and lives in `.venv/`.

Reusable code lives in the importable **`thesis`** package (`src/thesis/`):

- `thesis.paths`: repo-root-anchored paths (`RAW`, `INTERIM`, `PROCESSED`, `FIGURES`, ...).
- `thesis.utils`: `load_raw_encounters()`, `add_target()`, `save_fig()`, `SEED`.

After adding a dependency use `uv add <pkg>` (updates `pyproject.toml` and `uv.lock`).
