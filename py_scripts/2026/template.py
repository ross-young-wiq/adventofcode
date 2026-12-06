# /// script
# requires-python = ">=3.10"
# dependencies = ["pandas"]
# ///

# INTRO -------------------------------------------------------------------

# Title:  00 xxxxxxxxxxxxxxxx
# Author: Ross Young
# Link:   https://adventofcode.com/2026/day/X
# Run:    uv run py_scripts/2026/template.py



# SETUP -------------------------------------------------------------------

from pathlib import Path

import pandas as pd

# repo root, resolved from this file (py_scripts/<year>/<script>.py)
ROOT = Path(__file__).resolve().parents[2]

# choose input: True = example from the puzzle instructions, False = real puzzle input
use_test = True

# load data
puzzle = (ROOT / "data" / f"202600{'_test' if use_test else ''}.txt").read_text().splitlines()



# DATA PREP ---------------------------------------------------------------



# PART ONE ----------------------------------------------------------------



# PART TWO  ---------------------------------------------------------------


