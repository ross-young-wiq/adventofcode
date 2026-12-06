# /// script
# requires-python = ">=3.10"
# dependencies = ["pandas"]
# ///

# INTRO -------------------------------------------------------------------

# Title:  01 Dusty Shed
# Author: Ross Young
# Link:   https://adventofcode.com/2026/day/1
# Run:    uv run py_scripts/2026/01_dusty_shed.py



# SETUP -------------------------------------------------------------------

from pathlib import Path

import pandas as pd

# repo root, resolved from this file (py_scripts/<year>/<script>.py)
ROOT = Path(__file__).resolve().parents[2]

# choose input: True = example from the puzzle instructions, False = real puzzle input
use_test = False

# load data
puzzle = (ROOT / "data" / f"202601{'_test' if use_test else ''}.txt").read_text().splitlines()



# DATA PREP ---------------------------------------------------------------

df = pd.DataFrame({"id": pd.to_numeric(puzzle)})

# count per id, keeping first-appearance order so ties break as in the R version
counts = df.groupby("id", sort=False).size().rename("N").reset_index()



# PART ONE ----------------------------------------------------------------

print(counts.sort_values("N", ascending=False, kind="stable").head(3)["id"].prod())
# 59343240


# PART TWO  ---------------------------------------------------------------

print(counts.sort_values("N", ascending=True, kind="stable").head(3)["id"].prod())
# 305154080
