"""
Takes in the name of a directory in $WORKING/target that contains the generated output of various approaches
"""
import sys
import os

if __name__ == "__main__":
    if len(sys.argv) <= 1:
        print("Usage: ci_test.py <dir>")
        exit(-1)

    dir = sys.argv[1]

    # Move into the directory, which will contain multiple top-level directories, each of which is a
    # different AIP
    os.chdir("target")
    os.chdir(dir)

    print("HERE")


