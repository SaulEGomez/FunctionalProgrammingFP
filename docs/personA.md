## Types

Person A's types (`Tiempo.hs`) represent everything related to time.

- `type Day = Int`, `type Year = Int`, `type Hours = Int`, `type Minutes = Int`,
  `type Duration = Int`: synonyms, because they are plain numbers that need
  no behaviour of their own but make the signatures easier to read.
- `data Month = January | ... | December`: the dedicated month type the
  brief asks for. Hand-written `Eq`, `Ord` (by position in the year) and
  `Show`.
- `data WeekDay = Monday | ... | Sunday`: needed to know if a date is a
  working day. Hand-written `Eq`, `Ord` and `Show`.
- `data Date = ValidDate (Day, Month, Year) Bool | InvalidDate`: a date is
  either a valid tuple (day, month, year) with a working-day indicator, or
  an invalid date, exactly as the brief describes. `Eq` compares day, month
  and year (the indicator is derived from them); `Ord` is chronological
  with invalid dates last; `Show` prints for example
  `3 March 2026 (working day)`.
- `data Time = Time (Maybe (Hours, Minutes)) (Maybe (Hours, Minutes)) (Maybe Duration)`:
  start, end and duration. Each part is a `Maybe` because the brief allows
  a time with only some of them. `Show` prints `09:00 - 09:30 (30 min)`
  and `?` for unknown parts.
- `data Repetition = Punctual | Daily Date | Weekly Date | WorkingDays Date`:
  the four kinds of repetition. The non-punctual ones carry the date of the
  last occurrence, the "required parameter" of the brief; the first
  occurrence is the date of the event.

## Functions

Phase 1 (`Tiempo.hs`):

| Function | Description |
|---|---|
| `daysInMonth :: Month -> Int` | Days of a month; February always has 28 (no leap years). |
| `jan1 :: WeekDay`, `jan1Of :: Year -> WeekDay` | January 1st of 2026 is a Thursday; every year starts one weekday later because 365 = 52·7 + 1. |
| `holidays :: [Date]`, `holidaysOf :: Year -> [Date]` | Fixed-date national holidays of Spain. |
| `dayOfYear :: Date -> Int`, `dayOfWeek :: Date -> WeekDay -> WeekDay` | Position in the year and weekday of a date, given the weekday of January 1st. |
| `isWorkingDate :: Date -> [Date] -> WeekDay -> Bool` | **Task 3.** Monday to Friday and not a holiday. |
| `mkDate :: Day -> Month -> Year -> Date` | Builds a date, checking it exists, and computes its working-day indicator. |
| `nextDate :: Date -> Date`, `dateRange :: Date -> Date -> [Date]` | Next day, and every date between two dates. |
| `fillTime :: Time -> Time`, `isFullTime :: Time -> Bool` | Completes a time from two of its parts; checks that a time is complete and consistent. |
| `occurrences :: Date -> Repetition -> [Date]` | Every date on which a repeated event happens. |
| `slotOverlap :: (Date, Time) -> (Date, Time) -> Bool` | Whether two slots share some minute on the same date. |
| `candidates :: Time -> Date -> Date -> [(Date, Time)]` | Every possible slot between two dates, earliest first (every 15 minutes when only the duration is known). |

Phase 2 (`Scheduling.hs`):

| Function | Description |
|---|---|
| `completeTime :: Event -> Event` | **Task 4.** Applies `fillTime` to the event's time; an event with only a duration stays unchanged. |
| `insert :: Event -> Agenda -> Either String Agenda` | **Task 8.** Adds a fully specified event if it does not overlap; otherwise returns the original agenda. Because `error` is prohibited, the "error" for an event that is not fully specified is `Left message`. |
| `scheduleRepeatedEvent :: Event -> Agenda -> Date -> Date -> Agenda` | **Task 11.** Earliest slot whose first instance is inside the interval and whose instances do not overlap the agenda. |
| `scheduleSharedEvent :: Event -> [Agenda] -> Date -> Date -> [Agenda]` | **Task 12.** Earliest slot free in every agenda; the event is added to all of them with each owner as the first participant. |
| `addEvent`, `setSlot`, `asPunctual`, `isFullySpecified`, `validRepetition`, `forOwner` | Small helpers shared by the schedulers. |

## Work performed

All of Person A's tasks are done: the time types with their instances,
task 3 and the calendar functions in phase 1, and tasks 4, 8, 11 and 12 in
phase 2. They are checked in `tests/AgendaTests.hs`.

Simplifications, all allowed or required by the brief: no leap years;
holidays are only the fixed-date national ones (Easter is not included);
when only a duration is known, start times are tried every 15 minutes.

## Personal comments

*(Person A: replace this paragraph with your own comments and feedback on
the project.)*
