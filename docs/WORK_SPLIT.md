# Work split between Person A and Person B

Person A is responsible for **time** (dates, times, repetitions and the
schedulers that depend on them). Person B is responsible for **events and
agendas** (descriptors, printing, searching, listing and user input).

| File | Owner | Contents |
|---|---|---|
| `Tiempo.hs` | Person A | Phase 1 of A: time types, instances, calendar, task 3 and the scheduling helpers |
| `Agenda.hs` | Person B | Phase 1 of B: event types, instances, accessors, tasks 2, 5, 6, 7, 14, parser, `conflicts` |
| `Scheduling.hs` | A and B | Phase 2 of both; every function is labelled with its owner |
| `tests/AgendaTests.hs` | A and B | Checks for every task, grouped by person and phase |
| `docs/personA.md` | Person A | A's text for the notebook |
| `docs/personB.md` | Person B | B's text for the notebook |
| `Final_Project.ipynb` | generated | Built from the files above with `python3 tools/build_notebook.py` |

## Task by task

| Task in the brief | Function / item | Owner | Where |
|---|---|---|---|
| 1 Types (time part) | `Month`, `WeekDay`, `Date`, `Time`, `Repetition` (+ `Day`, `Year`, `Hours`, `Minutes`, `Duration`) | **A** | `Tiempo.hs` |
| 1 Types (event part) | `EventType`, `Person`, `Descriptor`, `Event`, `Agenda` | **B** | `Agenda.hs` |
| Instances (time) | `Eq`, `Ord`, `Show` of Month, WeekDay, Date, Time, Repetition | **A** | `Tiempo.hs` |
| 2 Pretty printing | `Eq` and `Show` of EventType, Descriptor, Event, Agenda | **B** | `Agenda.hs` |
| Calendar | `daysInMonth`, `mkDate`, `nextDate`, `dayOfWeek`, `dateRange`, `holidays`, `jan1` | **A** | `Tiempo.hs` |
| 3 | `isWorkingDate` | **A** | `Tiempo.hs` |
| Helpers for 4, 8–12 | `fillTime`, `occurrences`, `slotOverlap`, `candidates` | **A** | `Tiempo.hs` |
| Accessors | `getDesc`, `getType`, `getDate`, `getTime`, `getParticipants`, `getRep` | **B** | `Agenda.hs` |
| 4 | `completeTime` | **A** | `Scheduling.hs` |
| 5 | `listAgenda` | **B** | `Agenda.hs` |
| 6 | `matches`, `searchEvents` | **B** | `Agenda.hs` |
| 7 | `deleteEvents` | **B** | `Agenda.hs` |
| 8 | `insert` | **A** | `Scheduling.hs` |
| 9 | `scheduleEvent` | **B** | `Scheduling.hs` |
| 10 | `allPossibleSchedules` | **B** | `Scheduling.hs` |
| 11 | `scheduleRepeatedEvent` | **A** | `Scheduling.hs` |
| 12 | `scheduleSharedEvent` | **A** | `Scheduling.hs` |
| 13 | `createAgendaIO` | **B** | `Scheduling.hs` |
| 14 | `parseDescriptors`, `searchEventsIO` | **B** | `Agenda.hs` |
| Overlaps | `conflicts` (used by A in 8, 11, 12) | **B** | `Agenda.hs` |

## Changes to the first version of the types

The notebook had a first draft of the types (commits "main types for
calendar" and "all types completed"). It was replaced by the code above
because:

- `type Day = Int deriving (Show, Eq)` does not compile: a `type` synonym
  cannot derive instances.
- `data Time = Time (Hours, Minutes) Time (Hours, Minutes) Duration` had an
  extra `Time` and forced the three parts to exist; the brief says a time
  may be partially specified, so each part is now a `Maybe`.
- The brief describes a date as `(day, month, year)`; the draft used
  `(Year, Month, Day)`.
- The evaluation values "reimplementation of functions in the derived
  types", so every instance is now written by hand instead of `deriving`.
- `EventCharacteristic`, `Participants Person [Person]` and `type Event =
  [EventCharacteristic]` became `Descriptor`, a plain `[Person]` list and
  `newtype Event` (Person B's part), so that events can have their own
  `Eq` and `Show`.

The constructor names `ValidDate`, `InvalidDate`, `Punctual`, `Daily`,
`Weekly`, `WorkingDays`, `Private`, `Doctors`, `Work`, `Type` and `When`
were kept from the draft.
