"""Print total pytest time per class from a JUnit XML report."""

from __future__ import annotations

import argparse
from collections import defaultdict
from pathlib import Path
from xml.etree import ElementTree


def main() -> int:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("report", type=Path, help="Path to pytest's JUnit XML report")
    args = parser.parse_args()

    totals: dict[str, float] = defaultdict(float)
    try:
        for test in ElementTree.parse(args.report).iter("testcase"):
            name = test.get("classname")
            if name:
                totals[name] += float(test.get("time", "0"))
    except (OSError, ElementTree.ParseError, ValueError) as error:
        parser.exit(1, f"Could not read timing report {args.report}: {error}\n")

    if not totals:
        print("No test class timings recorded.")
        return 0

    print(
        "\n"
        "Integration test timings by class"
    )
    for name, seconds in sorted(
        totals.items(), key=lambda entry: (-entry[1], entry[0])
    ):
        print(f"{seconds:8.3f}s  {name}")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
