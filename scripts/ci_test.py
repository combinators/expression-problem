"""
Takes in the name of a directory in $WORKING/target that contains the generated output of various approaches,
and compiles all generated files. It then processes the results and creates a STATISTICS file
"""
import sys
import os
import subprocess
from pathlib import Path

if __name__ == "__main__":
    if len(sys.argv) <= 1:
        print("Usage: ci_test.py <dir>")
        exit(-1)

    dir = sys.argv[1]

    # Move into the directory, which will contain multiple top-level directories, each of which is a
    # different AIP
    os.chdir("target")
    os.chdir(dir)

    compile_script = Path("..") / ".." / "scripts" / "compile.py"

    print("Compiling all generated files", compile_script)
    result = subprocess.run(
        [sys.executable, compile_script],
        check=True,
        text=True
    )

    process_script = Path("..") / ".." / "scripts" / "process.py"

    print("Computing Statistics on compiled files", process_script)
    with open("STATISTICS", "w") as f:
        subprocess.run([sys.executable, process_script], stdout=f)

    with open("STATISTICS", "r") as f:
        lines = f.readlines()
    for line in lines:
        print(line[:-1])
