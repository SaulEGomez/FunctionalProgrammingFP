## Summary

This notebook contains a Haskell program that manages the agendas of
several people. Each agenda has an owner and a list of events; each event
is a list of descriptors (description, type, date, time, participants and
repetitions) that can appear in any order and can be partly missing.

The program defines the types for all these concepts and implements the
fourteen tasks of the brief: printing events, checking working days,
completing times, listing, searching and deleting events, inserting and
scheduling events (simple, repeated and shared between several agendas),
and two interactive functions to create an agenda and to search it.

The code is organised in three parts, one per original file: **Tiempo**
(Person A: dates and times), **Agenda** (Person B: events and agendas) and
**Scheduling** (phase 2 of both). Every section and function says who is
responsible for it. The mandatory constraints are respected: there is no
`error` and no `let ... in`, leap years are ignored, every function has its
type signature and comments, and all instances are written by hand.

## Work performed

| Task | Status | Owner |
|---|---|---|
| 1 Types | Done | A (time) and B (events) |
| 2 Show of events | Done | B |
| 3 isWorkingDate | Done | A |
| 4 completeTime | Done | A |
| 5 listAgenda | Done | B |
| 6 searchEvents | Done | B |
| 7 deleteEvents | Done | B |
| 8 insert | Done | A |
| 9 scheduleEvent | Done | B |
| 10 allPossibleSchedules | Done | B |
| 11 scheduleRepeatedEvent | Done | A |
| 12 scheduleSharedEvent | Done | A |
| 13 createAgendaIO | Done | B |
| 14 searchEventsIO | Done | B |

Every task is implemented. Not included, as simplifications: leap years
(forbidden by the brief), holidays with a moving date such as Easter, and
events that last past midnight (the brief says to assume they do not
happen). When only the duration of an event is known, the schedulers try
start times every 15 minutes.

## Final summary

The project implements the full agenda manager asked for in the brief. The
time logic (Person A) and the event logic (Person B) are kept in separate
parts that meet through a few agreed functions: A's `occurrences`,
`slotOverlap` and `candidates`, and B's accessors and `conflicts`. The test
cell checks every task with small example agendas.

## Main problems found

- **Partial times.** A time may have any subset of start, end and duration,
  so every function that uses times has to complete them first
  (`fillTime`) and handle the incomplete cases.
- **No `error`.** `insert` must "raise an error" for events that are not
  fully specified, so it returns `Either String Agenda` instead.
- **No `let ... in`.** Intermediate values are written with `where`
  clauses and small helper functions.
- **Working days without a real calendar.** With no leap years every year
  has 365 days, so the weekday of January 1st of any year can be computed
  from the one of 2026.
- **Repetitions.** Checking overlaps of repeated events means comparing
  every occurrence of one event with every occurrence of the other.
- **Coordination.** The first draft of the types did not compile and did
  not follow the brief (see the work split section); agreeing on the types
  early was essential because both parts depend on them.
