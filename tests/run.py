#!/usr/bin/env python3
"""Runs the language tests.

    tests/run.py [--compiler COMMAND] [PATH ...]

COMMAND gets a .tre file as its last argument and must print C to stdout, or
an error to stderr with exit code 1. The default is build/trec. PATH is a test
file or a folder; the default is every test.

Each test is a .tre file that says what should happen in comments:

    // expect-exit: 42            exit code, 0 if left out
    // expect-stdout: hello       one line of output, repeat for more
    // expect-panic: 3:14 text    exits with 101 and reports this place
    // expect-error: 3:14 text    does not compile, reports this place
    // expect-marked: a + b       what the ^ under an expect-error mark

The column and the text are optional. The text must appear in the message.
"""

import argparse
import os
import re
import shlex
import subprocess
import sys
import tempfile
from concurrent.futures import ThreadPoolExecutor
from pathlib import Path

ROOT = Path(__file__).resolve().parent.parent
RUNTIME = ROOT / "runtime"
TIMEOUT = 30
DIRECTIVE = re.compile(r"//\s*expect-([a-z]+):\s?(.*)$")
PLACE = re.compile(r"(\d+)(?::(\d+))?(?:\s+(.*))?$")


class Failure(Exception):
    pass


def parse_expectations(path):
    expect = {"exit": 0, "stdout": "", "panic": None, "error": None, "marked": None}
    seen = set()
    for line in path.read_text(encoding="utf-8").splitlines():
        found = DIRECTIVE.search(line)
        if not found:
            continue
        kind, value = found.groups()
        if kind not in expect:
            raise Failure(f"unknown directive expect-{kind}")
        if kind in seen and kind != "stdout":
            raise Failure(f"expect-{kind} is given twice")
        seen.add(kind)
        if kind == "stdout":
            expect["stdout"] += value + "\n"
        elif kind == "exit":
            expect["exit"] = int(value)
        elif kind == "marked":
            expect["marked"] = value
        else:
            place = PLACE.match(value.strip())
            if not place:
                raise Failure(f"expect-{kind} needs a line number")
            expect[kind] = place.groups()
    if not seen:
        raise Failure("the test has no expect- comment")
    if "marked" in seen and "error" not in seen:
        raise Failure("expect-marked needs an expect-error")
    if "error" in seen and len(seen - {"marked"}) > 1:
        raise Failure("expect-error cannot be combined with the others")
    if "panic" in seen and "exit" in seen:
        raise Failure("expect-panic already means exit code 101")
    return expect


def run(command):
    try:
        return subprocess.run(command, capture_output=True, timeout=TIMEOUT)
    except subprocess.TimeoutExpired:
        raise Failure(f"timed out after {TIMEOUT} seconds: {command[0]}")


def text(data):
    return data.decode("utf-8", "replace")


def check_place(kind, place, path, stderr):
    line, column, message = place
    where = re.escape(f"{path}:{line}:") + (column or r"\d+")
    for output in stderr.splitlines():
        found = re.match(where + rf": {kind}: (.*)", output)
        if found and (message or "") in found.group(1):
            return
    wanted = f"{line}:{column or '*'} {message or ''}".strip()
    raise Failure(f"expected {kind} at {wanted}, got:\n{stderr}")


def check_marked(wanted, path, line, stderr):
    lines = stderr.splitlines()
    source = path.read_text(encoding="utf-8").splitlines()[int(line) - 1]
    if len(lines) != 3 or lines[1] != source or not re.fullmatch(r"\s*\^+", lines[2]):
        raise Failure(f"expected line {line} and a line of ^, got:\n{stderr}")
    start = lines[2].index("^")
    padding = re.sub(r"[^\t]", " ", source[:start])
    if not source.startswith(wanted, start) or lines[2] != padding + "^" * len(wanted):
        raise Failure(f"expected ^ under {wanted!r}, got:\n{stderr}")


def run_test(path, compiler, work):
    expect = parse_expectations(path)

    compiled = run(compiler + [str(path)])
    stderr = text(compiled.stderr)
    if expect["error"]:
        if compiled.returncode != 1:
            raise Failure(
                "expected a compile error, but the compiler exited with "
                f"{compiled.returncode}\n{stderr}"
            )
        check_place("error", expect["error"], path, stderr)
        if expect["marked"] is not None:
            check_marked(expect["marked"], path, expect["error"][0], stderr)
        return
    if compiled.returncode != 0:
        raise Failure(f"did not compile:\n{stderr}")

    source, program = work / "program.c", work / "program"
    source.write_bytes(compiled.stdout)
    clang = run(
        ["clang", f"@{RUNTIME / 'cflags'}", "-I", str(RUNTIME), str(source),
         str(RUNTIME / "tre_runtime.c"), "-o", str(program)]
    )
    if clang.returncode != 0:
        raise Failure(f"clang rejected the generated C:\n{text(clang.stderr)}")
    if clang.stderr:
        raise Failure(f"clang warned about the generated C:\n{text(clang.stderr)}")

    result = run([str(program)])
    stderr = text(result.stderr)
    code = 101 if expect["panic"] else expect["exit"]
    if result.returncode != code:
        raise Failure(
            f"expected exit code {code}, got {result.returncode}\n{stderr}"
        )
    if expect["panic"]:
        check_place("panic", expect["panic"], path, stderr)
    if text(result.stdout) != expect["stdout"]:
        raise Failure(
            f"expected output:\n{expect['stdout']}got:\n{text(result.stdout)}"
        )


def outcome(path, compiler):
    """Returns None if the test passes, otherwise what went wrong."""
    try:
        with tempfile.TemporaryDirectory() as work:
            run_test(path, compiler, Path(work))
        return None
    except Failure as failure:
        return str(failure)


def find_tests(paths):
    tests = []
    for path in paths:
        found = sorted(path.rglob("*.tre")) if path.is_dir() else [path]
        if not found or not found[0].is_file():
            sys.exit(f"no tests found at {path}")
        tests += found
    return tests


def main():
    parser = argparse.ArgumentParser(description="Runs the language tests.")
    parser.add_argument("--compiler", default=str(ROOT / "build" / "trec"))
    parser.add_argument("paths", nargs="*", type=Path, default=[ROOT / "tests"])
    options = parser.parse_args()

    tests = find_tests(options.paths)
    compiler = shlex.split(options.compiler)
    failed = 0
    with ThreadPoolExecutor(max_workers=os.cpu_count()) as pool:
        results = pool.map(lambda path: outcome(path, compiler), tests)
        for path, failure in zip(tests, results):
            if failure is None:
                print(f"ok    {path.stem}")
            else:
                failed += 1
                print(f"FAIL  {path.stem}")
                print("      " + failure.strip().replace("\n", "\n      "))
    print(f"\n{len(tests) - failed} passed, {failed} failed")
    sys.exit(1 if failed else 0)


if __name__ == "__main__":
    main()
