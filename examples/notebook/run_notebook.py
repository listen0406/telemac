#!/usr/bin/env python3

# Wee need nbformat to run validation of the notebooks
import sys
try:
    import nbformat
    from nbconvert.preprocessors import ExecutePreprocessor
except ImportError:
    print("    Doing nothing nbformat is not avaialable")
    sys.exit(0)
from argparse import ArgumentParser


def run_notebook(filename, timeout):
    """
    Run a notebook

    @param filename (string) Name of the notebook to run
    """

    print(' ~> Running notebook '+filename)
    # Reading the file
    with open(filename) as f:
        nb = nbformat.read(f, as_version=4)

    # Configuring execution noe
    ep = ExecutePreprocessor(timeout=timeout, kernel_name="python3")

    # Running it

    ep.preprocess(nb, {'metadata': {'path': './'}})

    # Saving ouput
    with open('test.ipynb', 'wt') as f:
        nbformat.write(nb, f)

def main():
    """ Main function """
    parser = ArgumentParser()
    parser.add_argument(
        "filename", default="",
        help="name of the notebook to run")
    # time out for the execution
    parser.add_argument(
        "-t", "--timeout",
        dest="timeout", type=int, default=600,
        help="name of the output file also defines the output format")

    args = parser.parse_args()
    run_notebook(args.filename, args.timeout)

if __name__ == "__main__":
    main()
