## Types

Person B's types (`Agenda.hs`) represent events and agendas.

- `data EventType = Private | Doctors | Work`: the three kinds of event.
- `type Person = String`: a participant is identified by their name.
- `data Descriptor = Description String | Type EventType | When Date | Timing Time | Participants [Person] | Repetitions Repetition`:
  one constructor per descriptor of the brief. Using a single sum type lets
  an event be a list of descriptors in any order, with some of them
  missing.
- `newtype Event = Event [Descriptor]`: an event is a list of descriptors.
  `newtype` because it only wraps the list but allows events to have their
  own `Eq` (same descriptors in any order) and `Show` (descriptors always in
  the brief's order).
- `data Agenda = Agenda Person [Event]`: the owner's name and their events.

All instances (`Eq` and `Show` of `EventType`, `Descriptor`, `Event` and
`Agenda`) are written by hand.

## Functions

Phase 1 (`Agenda.hs`):

| Function | Description |
|---|---|
| `show` of `Event` | **Task 2.** One line per descriptor in the brief's order (Description, Type, Date, Time, Participants, Repetitions), with `-` for missing ones; the time is shown completed. |
| `getDesc`, `getType`, `getDate`, `getTime`, `getParticipants`, `getRep` | Accessors; they return `Maybe` because any descriptor can be missing. |
| `matches :: Descriptor -> Event -> Bool` | Whether an event satisfies one query descriptor. Partial queries are allowed: only the given parts of a time are compared (after completing the event's time), every person asked for must take part, and a repetition without end date matches by frequency. |
| `searchEvents :: [Descriptor] -> Agenda -> [Event]` | **Task 6.** Events that match every descriptor of the list. |
| `deleteEvents :: [Descriptor] -> Agenda -> Agenda` | **Task 7.** Removes the events that match every descriptor (an empty list removes nothing). |
| `listAgenda :: Agenda -> [Event]` | **Task 5.** Scheduled events by date and start time, then the unscheduled ones in alphabetical order. Uses a hand-written merge sort, `sortWith`. |
| `conflicts :: Event -> Agenda -> Bool` | Whether any occurrence of the event overlaps any occurrence of another event of the agenda (uses A's `occurrences` and `slotOverlap`). |
| `parseDescriptors :: String -> Either String [Descriptor]` | Reads descriptors typed as `key: value; key: value` and explains the first error found. |
| `searchEventsIO :: Agenda -> IO ()` | **Task 14.** Asks for descriptors, repeats the question if they cannot be read, and prints the matching events. |

Phase 2 (`Scheduling.hs`):

| Function | Description |
|---|---|
| `allPossibleSchedules :: Event -> Agenda -> Date -> Date -> [Agenda]` | **Task 10.** One agenda for every free slot between the two dates, without repetitions. |
| `scheduleEvent :: Event -> Agenda -> Date -> Date -> Agenda` | **Task 9.** The first of `allPossibleSchedules` (lazy evaluation only computes that one), or the original agenda. |
| `buildEvent :: Person -> [Descriptor] -> Either String Event` | Validates what the user typed: required descriptors, no repeated ones, a consistent time and a coherent repetition. |
| `createAgendaIO :: IO Agenda` | **Task 13.** Asks for the owner and for as many events as wanted; invalid or overlapping events are explained and not added. |

## Work performed

All of Person B's tasks are done: tasks 2, 5, 6, 7 and 14, the parser and
`conflicts` in phase 1, and tasks 9, 10 and 13 in phase 2. They are checked
in `tests/AgendaTests.hs`.

Decisions taken where the brief leaves room: in `createAgendaIO` the owner
is added automatically as first participant and the repetition is
punctual when it is not typed; `deleteEvents []` deletes nothing.

## Personal comments

*(Person B: replace this paragraph with your own comments and feedback on
the project.)*
