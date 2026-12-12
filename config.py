"""Paths used by all notebooks.

The data are not part of the repository. Create a file config_local.py in this
folder (it is ignored by git) with one line pointing to the folder that holds
data/ and output/, e.g.
    PATH_PROJECT = r"C:/projects/thankyou"
"""
import os

try:
    from config_local import PATH_PROJECT
except ImportError:
    raise RuntimeError(
        'Create config_local.py with: PATH_PROJECT = r"<folder that holds data/ and output/>"'
    )

PATH_DATA = os.path.join(PATH_PROJECT, "data")
PATH_OUTPUT = os.path.join(PATH_PROJECT, "output")
