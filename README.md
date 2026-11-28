# Functional Programming — Final Project (Agenda manager)

Haskell program that manages the agendas of several people
(brief: `project-c2627.pdf`).

| File | Owner | Contents |
|---|---|---|
| `Tiempo.hs` | Person A | Dates, times, repetitions, task 3 and scheduling helpers |
| `Agenda.hs` | Person B | Events and agendas, tasks 2, 5, 6, 7, 14, parser, `conflicts` |
| `Scheduling.hs` | A and B | Phase 2: A tasks 4, 8, 11, 12; B tasks 9, 10, 13 |
| `tests/AgendaTests.hs` | A and B | One check per task |
| `docs/` | A and B | Work split and each person's text for the notebook |
| `Final_Project.ipynb` | generated | The deliverable (code + documentation) |

Full split, task by task: [docs/WORK_SPLIT.md](docs/WORK_SPLIT.md).

## Running

```
ghci Scheduling.hs                 # loads the three modules
runghc -i. tests/AgendaTests.hs    # every line should print PASS
```

## Rebuilding the notebook

Edit the `.hs` files or `docs/*.md`, then run

```
python3 tools/build_notebook.py --check
ghc build/Combined.hs              # checks that the notebook code compiles
```

Before uploading, rename the notebook with both students' initials, for
example `lpg-jgj.ipynb`, as the delivery rules require.
