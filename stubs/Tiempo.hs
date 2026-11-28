-- =====================================================================
-- STUB of Person A's Tiempo.hs
-- ---------------------------------------------------------------------
-- This file only exists so that Agenda.hs (Person B) can compile and be
-- tested before Person A uploads the real Tiempo.hs. It is NOT part of
-- the delivery. When the real Tiempo.hs is in the repository root,
-- compile Agenda.hs from the root WITHOUT `-istubs` and this file is
-- ignored.
--
-- Agenda.hs relies on exactly these names from Tiempo:
--   types:      Month(..), WeekDay(..), Date(..), Time(..), Repetition(..)
--   instances:  Eq, Ord and Show for Date and Time; Eq for Month
--   functions:  fillTime, occurrences, slotOverlap, isWorkingDate
--   constants:  holidays, jan1
-- If A's real definitions use different constructors, the few places in
-- Agenda.hs that pattern-match on them are marked "uses A's constructors".
-- =====================================================================
module Tiempo where

-- | The twelve months of the year.
data Month = January | February | March | April | May | June
           | July | August | September | October | November | December

-- | Days of the week.
data WeekDay = Monday | Tuesday | Wednesday | Thursday | Friday
             | Saturday | Sunday

-- | A valid date (day, month, year) plus a working-day flag, or an
--   invalid date.
data Date = Date (Int, Month, Int) Bool
          | InvalidDate

-- | Partial timing: start (h, m), end (h, m) and duration in minutes,
--   any of which may be missing.
data Time = Time (Maybe (Int, Int)) (Maybe (Int, Int)) (Maybe Int)

-- | Repetition of an event. Non-punctual ones carry the date of the last
--   occurrence.
data Repetition = Punctual
                | Daily Date
                | Weekly Date
                | WorkingDay Date

-- ---------------------------------------------------------------------
-- Minimal hand-written instances (A writes the real ones)
-- ---------------------------------------------------------------------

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

-- | Two dates are equal when day, month and year are equal (the
--   working-day flag is derived information).
instance Eq Date where
  Date (d1, m1, y1) _ == Date (d2, m2, y2) _ = d1 == d2 && m1 == m2 && y1 == y2
  InvalidDate == InvalidDate = True
  _ == _ = False

-- | Chronological order; invalid dates go last.
instance Ord Date where
  Date (d1, m1, y1) _ <= Date (d2, m2, y2) _ = (y1, m1, d1) <= (y2, m2, d2)
  Date _ _ <= InvalidDate = True
  InvalidDate <= Date _ _ = False
  InvalidDate <= InvalidDate = True

instance Show Date where
  show (Date (d, m, y) w) = show d ++ " " ++ show m ++ " " ++ show y
                            ++ (if w then " (working day)" else " (non-working day)")
  show InvalidDate = "invalid date"

instance Eq Time where
  Time s1 e1 d1 == Time s2 e2 d2 = s1 == s2 && e1 == e2 && d1 == d2

instance Show Time where
  show (Time s e d) = showHM s ++ " - " ++ showHM e ++ " (" ++ showDur d ++ ")"
    where
      showHM Nothing = "?"
      showHM (Just (h, m)) = pad h ++ ":" ++ pad m
      pad n = if n < 10 then '0' : show n else show n
      showDur Nothing = "? min"
      showDur (Just x) = show x ++ " min"

instance Show Repetition where
  show Punctual = "punctual"
  show (Daily d) = "daily until " ++ show d
  show (Weekly d) = "weekly until " ++ show d
  show (WorkingDay d) = "every working day until " ++ show d

-- ---------------------------------------------------------------------
-- Function stubs (simplified versions of A's functions)
-- ---------------------------------------------------------------------

-- | Holidays of the year (stub: empty).
holidays :: [Date]
holidays = []

-- | Weekday of January 1st (stub value).
jan1 :: WeekDay
jan1 = Thursday

-- | Stub: everything is a working day.
isWorkingDate :: Date -> [Date] -> WeekDay -> Bool
isWorkingDate (Date _ _) _ _ = True
isWorkingDate InvalidDate _ _ = False

-- | Completes a Time when two of its three components are known.
fillTime :: Time -> Time
fillTime (Time (Just s) (Just e) Nothing) = Time (Just s) (Just e) (Just (toMin e - toMin s))
fillTime (Time (Just s) Nothing (Just d)) = Time (Just s) (Just (fromMin (toMin s + d))) (Just d)
fillTime (Time Nothing (Just e) (Just d)) = Time (Just (fromMin (toMin e - d))) (Just e) (Just d)
fillTime t = t

toMin :: (Int, Int) -> Int
toMin (h, m) = h * 60 + m

fromMin :: Int -> (Int, Int)
fromMin x = (x `div` 60, x `mod` 60)

-- | Stub: every repetition only happens on its first date.
occurrences :: Date -> Repetition -> [Date]
occurrences d _ = [d]

-- | Two (date, time) slots overlap when they are on the same date and
--   their [start, end) intervals intersect.
slotOverlap :: (Date, Time) -> (Date, Time) -> Bool
slotOverlap (d1, t1) (d2, t2) = d1 == d2 && overl (fillTime t1) (fillTime t2)
  where
    overl (Time (Just s1) (Just e1) _) (Time (Just s2) (Just e2) _) =
      toMin s1 < toMin e2 && toMin s2 < toMin e1
    overl _ _ = False
