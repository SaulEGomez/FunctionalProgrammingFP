#!/usr/bin/env python3
"""Builds Final_Project.ipynb from the .hs sources and the docs/*.md texts.

Run from the repository root:   python3 tools/build_notebook.py
Add --check to also write build/Combined.hs, a single module with all the
notebook code, so it can be compiled with GHC to check the notebook.

Each .hs file goes into ONE code cell (IHaskell does not allow a cell to
use names defined in a later cell, and inside one file the order of the
definitions does not matter). The `module` and `import` lines are removed
because in the notebook everything is in the same scope.
"""
import json
import os
import re
import sys

ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def read(path):
    with open(os.path.join(ROOT, path), encoding="utf-8") as f:
        return f.read()


def sections(md):
    """Splits a markdown text into {heading: body} by its '## ' headings."""
    out = {}
    for part in re.split(r"^## ", md, flags=re.M)[1:]:
        title, _, body = part.partition("\n")
        out[title.strip()] = body.strip()
    return out


def code_of(path):
    """Source of a .hs file without its module and import lines."""
    lines = read(path).splitlines()
    keep = [l for l in lines
            if not re.match(r"^(module\s+\w+\s+where|import\s+\w+)", l)]
    return "\n".join(keep).strip() + "\n"


def md_cell(text):
    return {"cell_type": "markdown", "metadata": {}, "source": text.strip() + "\n"}


def code_cell(text):
    return {"cell_type": "code", "execution_count": None, "metadata": {},
            "outputs": [], "source": text.rstrip() + "\n"}


def main():
    a = sections(read("docs/personA.md"))
    b = sections(read("docs/personB.md"))
    s = sections(read("docs/shared.md"))
    split = read("docs/WORK_SPLIT.md").replace("# Work split", "## Work split", 1)
    split = re.sub(r"^## ", "### ", split, flags=re.M).replace("### Work split", "## Work split", 1)

    cells = [
        md_cell("# Final Project — Functional Programming: Agenda manager\n\n"
                "**Person A:** *(name)* — dates, times and their schedulers  \n"
                "**Person B:** *(name)* — events, agendas and user interaction"),
        md_cell("## Summary\n\n" + s["Summary"]),
        md_cell(split),
        md_cell("## Description of the types\n\n### Person A — time types\n\n" + a["Types"]
                + "\n\n### Person B — event types\n\n" + b["Types"]),
        md_cell("## General description of the functions\n\n### Person A\n\n" + a["Functions"]
                + "\n\n### Person B\n\n" + b["Functions"]),
        md_cell("## Code\n\nThe code is in three cells, which must be run in order. "
                "Each one was a module of its own (`Tiempo.hs`, `Agenda.hs`, `Scheduling.hs`)."),
        md_cell("### Tiempo — Person A (phase 1)\n\nTypes `Month`, `WeekDay`, `Date`, `Time`, `Repetition`, "
                "their instances, the calendar functions, task 3 and the helpers used by the schedulers."),
        code_cell(code_of("Tiempo.hs")),
        md_cell("### Agenda — Person B (phase 1)\n\nTypes `EventType`, `Descriptor`, `Event`, `Agenda`, "
                "their instances (task 2), accessors, tasks 5, 6, 7 and 14, the descriptor parser and `conflicts`."),
        code_cell(code_of("Agenda.hs")),
        md_cell("### Scheduling — phase 2 of Person A and Person B\n\nPerson A: tasks 4, 8, 11 and 12. "
                "Person B: tasks 9, 10 and 13. Every function is labelled with its owner."),
        code_cell(code_of("Scheduling.hs")),
        md_cell("## Tests\n\nExample agendas and one check per task. Every line should print `PASS`."),
        code_cell(code_of("tests/AgendaTests.hs")),
        code_cell("main"),
        md_cell("## Interactive functions\n\nRun these cells to try tasks 13 and 14 "
                "(they ask for input)."),
        code_cell("myAgenda <- createAgendaIO\nprint myAgenda"),
        code_cell("searchEventsIO agenda"),
        md_cell("## Work performed\n\n" + s["Work performed"]
                + "\n\n### Person A\n\n" + a["Work performed"]
                + "\n\n### Person B\n\n" + b["Work performed"]),
        md_cell("## Conclusions\n\n### Final summary\n\n" + s["Final summary"]
                + "\n\n### Main problems found\n\n" + s["Main problems found"]
                + "\n\n### Personal comments and feedback\n\n**Person A.** " + a["Personal comments"]
                + "\n\n**Person B.** " + b["Personal comments"]),
    ]
    for i, c in enumerate(cells):
        c["id"] = "cell-%02d" % i

    old = json.loads(read("Final_Project.ipynb"))
    nb = {"cells": cells, "metadata": old["metadata"], "nbformat": 4, "nbformat_minor": 5}
    with open(os.path.join(ROOT, "Final_Project.ipynb"), "w", encoding="utf-8") as f:
        json.dump(nb, f, indent=1, ensure_ascii=False)
        f.write("\n")

    if "--check" in sys.argv:
        os.makedirs(os.path.join(ROOT, "build"), exist_ok=True)
        code = [c["source"] for c in cells if c["cell_type"] == "code"
                and c["source"].strip() not in ("main",) and "<-" not in c["source"].split("\n")[0]
                and not c["source"].startswith("searchEventsIO")]
        with open(os.path.join(ROOT, "build", "Combined.hs"), "w", encoding="utf-8") as f:
            f.write("module Main where\n\n" + "\n".join(code))
    print("Final_Project.ipynb written with %d cells" % len(cells))


if __name__ == "__main__":
    main()
