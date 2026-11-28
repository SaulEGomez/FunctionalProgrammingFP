-- =====================================================================
-- Tiempo.hs  (PERSON A, phase 1)
-- ---------------------------------------------------------------------
-- Everything about dates and times:
--   * types Month, WeekDay, Date, Time, Repetition (task 1, time part)
--   * hand-written Eq, Ord and Show instances for them
--   * calendar helpers: daysInMonth, mkDate, nextDate, dayOfWeek, dateRange
--   * constants holidays and jan1
--   * task 3: isWorkingDate
--   * fillTime, occurrences, slotOverlap and candidates, used by the
--     scheduling functions of both persons
--
-- Rules of the brief: no `error`, no `let ... in`, leap years are
-- ignored (February always has 28 days).
-- =====================================================================
module Tiempo where

-- =====================================================================
-- 1. TYPES
-- =====================================================================

-- | Day of the month (1..31) and year. `type` because they are plain
--   numbers that need no special behaviour.
type Day  = Int
type Year = Int

-- | Hours (0..23), minutes (0..59) and a duration in minutes.
type Hours    = Int
type Minutes  = Int
type Duration = Int

-- | The twelve months of the year (dedicated type, as the brief asks).
data Month = January | February | March | April | May | June
           | July | August | September | October | November | December

-- | The days of the week, needed to know whether a date is a working day.
data WeekDay = Monday | Tuesday | Wednesday | Thursday | Friday
             | Saturday | Sunday

-- | A date is either a valid (day, month, year) with a working-day
--   indicator (True = working day), or an invalid date.
data Date = ValidDate (Day, Month, Year) Bool
          | InvalidDate

-- | Timing of an event: start (hours, minutes), end (hours, minutes) and
--   duration in minutes. Any of the three may be missing, so each one is
--   a Maybe.
data Time = Time (Maybe (Hours, Minutes)) (Maybe (Hours, Minutes)) (Maybe Duration)

-- | How an event repeats. All but Punctual carry the date of the LAST
--   occurrence (the first one is the Date of the event).
data Repetition = Punctual          -- ^ not repeated
                | Daily Date        -- ^ every day, until the given date
                | Weekly Date       -- ^ every week, same day, until the given date
                | WorkingDays Date  -- ^ every working day, until the given date

-- =====================================================================
-- 2. HAND-WRITTEN INSTANCES
-- =====================================================================

-- | Position of a month in the year (1..12).
monthNum :: Month -> Int
monthNum January   = 1
monthNum February  = 2
monthNum March     = 3
monthNum April     = 4
monthNum May       = 5
monthNum June      = 6
monthNum July      = 7
monthNum August    = 8
monthNum September = 9
monthNum October   = 10
monthNum November  = 11
monthNum December  = 12

-- | Month from its number; numbers outside 1..12 give Nothing.
monthFromNum :: Int -> Maybe Month
monthFromNum n = lookup n (zip [1 ..] allMonths)

-- | The twelve months in order.
allMonths :: [Month]
allMonths = [ January, February, March, April, May, June
            , July, August, September, October, November, December ]

instance Eq Month where
  m1 == m2 = monthNum m1 == monthNum m2

instance Ord Month where
  m1 <= m2 = monthNum m1 <= monthNum m2

instance Show Month where
  show January   = "January"
  show February  = "February"
  show March     = "March"
  show April     = "April"
  show May       = "May"
  show June      = "June"
  show July      = "July"
  show August    = "August"
  show September = "September"
  show October   = "October"
  show November  = "November"
  show December  = "December"

-- | Position of a weekday, Monday = 0 .. Sunday = 6.
weekDayNum :: WeekDay -> Int
weekDayNum Monday    = 0
weekDayNum Tuesday   = 1
weekDayNum Wednesday = 2
weekDayNum Thursday  = 3
weekDayNum Friday    = 4
weekDayNum Saturday  = 5
weekDayNum Sunday    = 6

-- | Weekday from its position (taken modulo 7).
weekDayFromNum :: Int -> WeekDay
weekDayFromNum n = [Monday, Tuesday, Wednesday, Thursday, Friday, Saturday, Sunday] !! (n `mod` 7)

instance Eq WeekDay where
  a == b = weekDayNum a == weekDayNum b

instance Ord WeekDay where
  a <= b = weekDayNum a <= weekDayNum b

instance Show WeekDay where
  show Monday    = "Monday"
  show Tuesday   = "Tuesday"
  show Wednesday = "Wednesday"
  show Thursday  = "Thursday"
  show Friday    = "Friday"
  show Saturday  = "Saturday"
  show Sunday    = "Sunday"

-- | Two dates are equal when day, month and year are equal. The
--   working-day flag is derived from them, so it is not compared.
instance Eq Date where
  ValidDate (d1, m1, y1) _ == ValidDate (d2, m2, y2) _ = d1 == d2 && m1 == m2 && y1 == y2
  InvalidDate == InvalidDate = True
  _ == _ = False

-- | Chronological order (year, then month, then day). Invalid dates go
--   after every valid one.
instance Ord Date where
  ValidDate (d1, m1, y1) _ <= ValidDate (d2, m2, y2) _ = (y1, m1, d1) <= (y2, m2, d2)
  ValidDate _ _ <= InvalidDate = True
  InvalidDate <= ValidDate _ _ = False
  InvalidDate <= InvalidDate = True

-- | Example: "3 March 2026 (working day)".
instance Show Date where
  show (ValidDate (d, m, y) w) = show d ++ " " ++ show m ++ " " ++ show y
                                 ++ (if w then " (working day)" else " (non-working day)")
  show InvalidDate = "invalid date"

-- | Two times are equal when the three components are equal.
instance Eq Time where
  Time s1 e1 d1 == Time s2 e2 d2 = s1 == s2 && e1 == e2 && d1 == d2

-- | Example: "09:00 - 09:30 (30 min)"; unknown parts are shown as "?".
instance Show Time where
  show (Time s e d) = showHM s ++ " - " ++ showHM e ++ " (" ++ showDur d ++ ")"
    where
      showHM Nothing       = "?"
      showHM (Just (h, m)) = twoDigits h ++ ":" ++ twoDigits m
      showDur Nothing  = "? min"
      showDur (Just x) = show x ++ " min"

-- | Number with at least two digits ("9" -> "09").
twoDigits :: Int -> String
twoDigits n = if n < 10 then '0' : show n else show n

-- | Two repetitions are equal when they have the same frequency and the
--   same last date.
instance Eq Repetition where
  Punctual      == Punctual      = True
  Daily a       == Daily b       = a == b
  Weekly a      == Weekly b      = a == b
  WorkingDays a == WorkingDays b = a == b
  _             == _             = False

instance Show Repetition where
  show Punctual        = "punctual"
  show (Daily d)       = "daily until " ++ show d
  show (Weekly d)      = "weekly until " ++ show d
  show (WorkingDays d) = "every working day until " ++ show d

-- =====================================================================
-- 3. CALENDAR
-- =====================================================================

-- | Days of each month (February always 28: leap years are ignored).
daysInMonth :: Month -> Int
daysInMonth February = 28
daysInMonth April     = 30
daysInMonth June      = 30
daysInMonth September = 30
daysInMonth November  = 30
daysInMonth _         = 31

-- | Weekday of January 1st of 2026, the reference year of the project.
jan1 :: WeekDay
jan1 = Thursday

-- | Weekday of January 1st of any year. Every year has 365 days
--   (= 52 weeks + 1 day), so each year starts one weekday later.
jan1Of :: Year -> WeekDay
jan1Of y = weekDayFromNum (weekDayNum jan1 + (y - 2026))

-- | National holidays of Spain with a fixed date, for a given year.
holidaysOf :: Year -> [Date]
holidaysOf y = [ ValidDate (d, m, y) False
               | (d, m) <- [ (1, January), (6, January), (1, May), (15, August)
                           , (12, October), (1, November), (6, December)
                           , (8, December), (25, December) ] ]

-- | Holidays of the reference year 2026.
holidays :: [Date]
holidays = holidaysOf 2026

-- | Position of a date inside its year (1 January = 1). 0 if invalid.
dayOfYear :: Date -> Int
dayOfYear (ValidDate (d, m, _) _) = sum (map daysInMonth (takeWhile (< m) allMonths)) + d
dayOfYear InvalidDate = 0

-- | Weekday of a date, given the weekday of January 1st of its year.
dayOfWeek :: Date -> WeekDay -> WeekDay
dayOfWeek date first = weekDayFromNum (weekDayNum first + dayOfYear date - 1)

-- | Task 3. True when the date is Monday to Friday and is not in the list
--   of holidays. Invalid dates are never working dates.
isWorkingDate :: Date -> [Date] -> WeekDay -> Bool
isWorkingDate InvalidDate _ _ = False
isWorkingDate date hols first = dayOfWeek date first <= Friday && not (date `elem` hols)

-- | Builds a date checking that it exists and computing its working-day
--   indicator. Non-existing dates (e.g. 30 February) give InvalidDate.
mkDate :: Day -> Month -> Year -> Date
mkDate d m y
  | d >= 1 && d <= daysInMonth m = ValidDate (d, m, y) (isWorkingDate candidate (holidaysOf y) (jan1Of y))
  | otherwise                    = InvalidDate
  where
    candidate = ValidDate (d, m, y) False

-- | The day after a date (31 December goes to 1 January of next year).
nextDate :: Date -> Date
nextDate InvalidDate = InvalidDate
nextDate (ValidDate (d, m, y) _)
  | d < daysInMonth m = mkDate (d + 1) m y
  | m == December     = mkDate 1 January (y + 1)
  | otherwise         = mkDate 1 (nextMonth m) y
  where
    nextMonth mo = head (drop (monthNum mo) allMonths)

-- | All the dates from the first to the last, both included. Empty if
--   the first is after the last or one of them is invalid.
dateRange :: Date -> Date -> [Date]
dateRange InvalidDate _ = []
dateRange _ InvalidDate = []
dateRange from to = takeWhile (<= to) (iterate nextDate from)

-- =====================================================================
-- 4. TIME
-- =====================================================================

-- | (hours, minutes) as minutes since midnight.
toMinutes :: (Hours, Minutes) -> Int
toMinutes (h, m) = h * 60 + m

-- | Minutes since midnight as (hours, minutes).
fromMinutes :: Int -> (Hours, Minutes)
fromMinutes x = (x `div` 60, x `mod` 60)

-- | Completes a Time when two of its three parts are known:
--     start + end      -> duration
--     start + duration -> end
--     end + duration   -> start
--   Any other case (only one part, or all three) is left as it is.
fillTime :: Time -> Time
fillTime (Time (Just s) (Just e) Nothing) = Time (Just s) (Just e) (Just (toMinutes e - toMinutes s))
fillTime (Time (Just s) Nothing (Just d)) = Time (Just s) (Just (fromMinutes (toMinutes s + d))) (Just d)
fillTime (Time Nothing (Just e) (Just d)) = Time (Just (fromMinutes (toMinutes e - d))) (Just e) (Just d)
fillTime t = t

-- | True when the time, once completed, has start, end and duration and
--   is a real interval inside one day.
isFullTime :: Time -> Bool
isFullTime t = check (fillTime t)
  where
    check (Time (Just s) (Just e) (Just d)) =
      toMinutes s >= 0 && toMinutes e <= 24 * 60 && d > 0 && toMinutes e - toMinutes s == d
    check _ = False

-- =====================================================================
-- 5. FUNCTIONS USED BY THE SCHEDULERS
-- =====================================================================

-- | All the dates on which an event starting on `d` takes place.
occurrences :: Date -> Repetition -> [Date]
occurrences d Punctual          = [d]
occurrences d (Daily lastD)       = dateRange d lastD
occurrences d (Weekly lastD)      = everySeventh (dateRange d lastD)
  where
    everySeventh [] = []
    everySeventh (x:xs) = x : everySeventh (drop 6 xs)
occurrences d (WorkingDays lastD) = filter isWorking (dateRange d lastD)
  where
    isWorking (ValidDate _ w) = w
    isWorking InvalidDate     = False

-- | Two slots overlap when they are on the same date and their intervals
--   [start, end) share some minute. Back-to-back events do not overlap.
--   Slots with an incomplete time never overlap.
slotOverlap :: (Date, Time) -> (Date, Time) -> Bool
slotOverlap (d1, t1) (d2, t2) = d1 == d2 && d1 /= InvalidDate && intervals (fillTime t1) (fillTime t2)
  where
    intervals (Time (Just s1) (Just e1) _) (Time (Just s2) (Just e2) _) =
      toMinutes s1 < toMinutes e2 && toMinutes s2 < toMinutes e1
    intervals _ _ = False

-- | Minutes between two possible starts when only the duration is known.
slotStep :: Int
slotStep = 15

-- | All the possible (date, time) slots, from earliest to latest, for an
--   event with the given time between two dates (both included):
--     * if the time fixes the start (start, or end + duration), the slot
--       is that time on every date;
--     * if only the duration is known, every start every 15 minutes such
--       that the event ends before midnight;
--     * otherwise (no duration can be known) there are no slots.
candidates :: Time -> Date -> Date -> [(Date, Time)]
candidates t from to = [ (d, slot) | d <- dateRange from to, slot <- timesOf (fillTime t) ]
  where
    timesOf full@(Time (Just _) (Just _) (Just _)) = [full | isFullTime full]
    timesOf (Time Nothing Nothing (Just dur)) =
      [ fillTime (Time (Just (fromMinutes s)) Nothing (Just dur))
      | dur > 0, s <- [0, slotStep .. 24 * 60 - dur] ]
    timesOf _ = []
