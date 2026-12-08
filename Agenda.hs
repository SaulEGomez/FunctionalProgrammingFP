-- Final Project: Agenda manager (Functional Programming)
-- Saul Gomez and Pedro Gabriel Mantese Masegosa
--
-- Same code as the notebook, in one file so it can be loaded in ghci.
-- The input/output functions (tasks 13 and 14) need a terminal, because getLine
-- does not work in Jupyter.
--
-- How to use it:
--   ghci Agenda.hs
--   ghci> createAgendaIO              -- task 13
--   ghci> searchEventsIO agenda       -- task 14, on the test agenda
--   ghci> listAgenda agenda           -- any other function can be called too
--   ghci> and checks                  -- the full example at the end (two agendas), True if all works
--
-- The lines marked "-- Test:" are the tests of the notebook; copy one after
-- "ghci>" to run it.


-- Description*: a String describing the event.
-- chose newtype because we want to differentiate it from normal strings
newtype Description = Description String

-- Type*: with three possible values: private, doctors and work.
data CalendarType = Private | Doctors | Work
type Day = Int -- type for readability
type Year = Int -- type for readability

-- we derive Enum only to be able to use succ in nextDate
data Month = January | February | March | April | May | June | July | August | September | October | November | December deriving (Enum)

-- Date: a tuple (day, month, year) with a Bool that says if it is a working day, or an invalid date
data Date = ValidDate (Day, Month, Year) Bool | InvalidDate
-- For isWorkingDate function, we need to know which day of the week a date is
data Weekday = Monday | Tuesday | Wednesday | Thursday | Friday | Saturday | Sunday
type Hours = Int -- type for readability
type Minutes = Int
type Duration = Int -- in minutes

-- Time*: start time, end time and duration.
-- Each one is a Maybe because the event can have only some of them (for example only the duration)
data Time = Time (Maybe (Hours, Minutes)) (Maybe (Hours, Minutes)) (Maybe Duration)
-- chose newtype because we want to differentiate Person from a normal String
newtype Person = Person String

-- Participants*: owner first, participants later, so the owner is always the first one
data Participants = Participants Person [Person]
-- Repetitions*: punctual, or repeated until a date.
-- The When of the event is the first day, and this Date is the last occurrence
data Repetitions = Punctual | Daily Date | Weekly Date | WorkingDays Date
-- Now we need to be able to create an event with all the types we have declared
data EventCharacteristic = Descript Description | Type CalendarType | When Date | At Time | With Participants | Repeat Repetitions

-- The set of characteristics conform an event. newtype so we can write our own Show for it
newtype Event = Event [EventCharacteristic]

data Agenda = Agenda Person [Event] -- owner and his events
-- equal when texts are equal
instance Eq Description where
  Description a == Description b = a == b

-- equal when both are the same value (Private, Doctors or Work)
instance Eq CalendarType where
  Private == Private = True
  Doctors == Doctors = True
  Work    == Work    = True
  _       == _       = False -- anything else

-- equal when names are equal
instance Eq Person where
  Person a == Person b = a == b

-- equal when the owner is the same and the rest of the participants too
instance Eq Participants where
  Participants owner1 persons1 == Participants owner2 persons2 = owner1 == owner2 && persons1 == persons2
-- 2 months are equal when they are the same month
instance Eq Month where
  January   == January   = True
  February  == February  = True
  March     == March     = True
  April     == April     = True
  May       == May       = True
  June      == June      = True
  July      == July      = True
  August    == August    = True
  September == September = True
  October   == October   = True
  November  == November  = True
  December  == December  = True
  _         == _         = False

-- 2 weekdays are equal when they are the same day
instance Eq Weekday where
  Monday    == Monday    = True
  Tuesday   == Tuesday   = True
  Wednesday == Wednesday = True
  Thursday  == Thursday  = True
  Friday    == Friday    = True
  Saturday  == Saturday  = True
  Sunday    == Sunday    = True
  _         == _         = False
-- 2 dates are equal when day, month and year are equal.
-- We don't compare the working day Bool because it only depends on the date itself
instance Eq Date where
  ValidDate (d1, m1, y1) _ == ValidDate (d2, m2, y2) _ = d1 == d2 && m1 == m2 && y1 == y2
  InvalidDate              == InvalidDate              = True
  _                        == _                        = False

-- equal when start, end and duration are equal (Nothing is only equal to Nothing)
instance Eq Time where
  Time start1 end1 duration1 == Time start2 end2 duration2 = start1 == start2 && end1 == end2 && duration1 == duration2

-- equal when they have the same frequency and the same last date
instance Eq Repetitions where
  Punctual      == Punctual      = True
  Daily a       == Daily b       = a == b
  Weekly a      == Weekly b      = a == b
  WorkingDays a == WorkingDays b = a == b
  _             == _             = False
-- 2 descriptors are equal when they are the same kind (both When, both At...) and their contents are equal
instance Eq EventCharacteristic where
  Descript a == Descript b = a == b
  Type a     == Type b     = a == b
  When a     == When b     = a == b
  At a       == At b       = a == b
  With a     == With b     = a == b
  Repeat a   == Repeat b   = a == b
  _          == _          = False

-- 2 events are equal when they have the same descriptors in any order.
-- descriptors cannot repeat, so it is enough to check the length and that every descriptor of the first is in the second
instance Eq Event where
  Event descriptors1 == Event descriptors2 = length descriptors1 == length descriptors2 && and [elem d descriptors2 | d <- descriptors1]

-- equal when both the owner and the events are the same
instance Eq Agenda where
  Agenda owner1 events1 == Agenda owner2 events2 = owner1 == owner2 && events1 == events2
-- First element of a list, or Nothing if the list is empty
-- firstOf is generic on purpose because it works the same for every kind of list
firstOf :: [a] -> Maybe a
firstOf []      = Nothing -- empty list, nothing to return
firstOf (x : _) = Just x -- x is the first element, _ ignores the rest
-- Description of an event
getDesc :: Event -> Maybe Description
getDesc (Event ds) = firstOf [d | Descript d <- ds] -- for each descriptor in ds that is a Descript d, keep d

-- Type of an event (private, doctors or work)
getType :: Event -> Maybe CalendarType
getType (Event ds) = firstOf [t | Type t <- ds]

-- Date of an event (the first occurrence if it repeats)
getDate :: Event -> Maybe Date
getDate (Event ds) = firstOf [d | When d <- ds]

-- Time of an event (start, end and/or duration)
getTime :: Event -> Maybe Time
getTime (Event ds) = firstOf [t | At t <- ds]

-- Participants of an event (owner first)
getParticipants :: Event -> Maybe Participants
getParticipants (Event ds) = firstOf [p | With p <- ds]

-- Repetitions of an event
getRep :: Event -> Maybe Repetitions
getRep (Event ds) = firstOf [r | Repeat r <- ds]

-- Owner of an agenda
getOwner :: Agenda -> Person
getOwner (Agenda o _) = o

-- Events of an agenda
getEvents :: Agenda -> [Event]
getEvents (Agenda _ es) = es
-- Months by their name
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

-- Weekdays by their name
instance Show Weekday where
  show Monday    = "Monday"
  show Tuesday   = "Tuesday"
  show Wednesday = "Wednesday"
  show Thursday  = "Thursday"
  show Friday    = "Friday"
  show Saturday  = "Saturday"
  show Sunday    = "Sunday"

-- A valid date as "6 November 2026 (working day)", or "invalid date"
instance Show Date where
  show (ValidDate (d, m, y) True)  = show d ++ " " ++ show m ++ " " ++ show y ++ " (working day)"
  show (ValidDate (d, m, y) False) = show d ++ " " ++ show m ++ " " ++ show y ++ " (non-working day)"
  show InvalidDate                 = "invalid date"
-- A number with at least two digits, 8 is "08" and 40 is "40"
twoDigits :: Int -> String
twoDigits n
  | n < 10    = "0" ++ show n
  | otherwise = show n

-- An hour of the day as "hh:mm", for example (11, 6) is "11:06"
showHM :: (Hours, Minutes) -> String
showHM (h, m) = twoDigits h ++ ":" ++ twoDigits m

-- A time as "start 11:00, end 11:30, duration 30 min". A missing part is shown as "-"
instance Show Time where
  show (Time s e d) = "start " ++ showStart s ++ ", end " ++ showStart e ++ ", duration " ++ showDur d
    where
      -- we use Nothing and Just because they are Maybe values
      showStart Nothing   = "-"
      showStart (Just hm) = showHM hm
      showDur Nothing  = "-"
      showDur (Just n) = show n ++ " min"

-- Repetitions in words, the date is the last occurrence
instance Show Repetitions where
  show Punctual        = "punctual"
  show (Daily d)       = "daily until " ++ show d
  show (Weekly d)      = "weekly until " ++ show d
  show (WorkingDays d) = "every working day until " ++ show d
-- Joins a list of texts, putting a separator between them
-- joinWith ", " ["Pablo", "Damian"] is "Pablo, Damian"
joinWith :: String -> [String] -> String
joinWith _ []         = ""
joinWith _ [x]        = x -- only one element, so no separator at the end
joinWith sep (x : xs) = x ++ sep ++ joinWith sep xs -- sep is the separator, what you want to put between elements

-- A description is shown as its text
instance Show Description where
  show (Description s) = s

-- Event types in lower case
instance Show CalendarType where
  show Private = "private"
  show Doctors = "doctors"
  show Work    = "work"

-- A person is shown by their name
instance Show Person where
  show (Person name) = name

-- The owner first, marked as owner, then the other people
instance Show Participants where
  show (Participants owner others) = joinWith ", " ((show owner ++ " (owner)") : map show others) -- we use map to change each Person to a String

-- One descriptor with its label
instance Show EventCharacteristic where
  show (Descript d) = "Description:  " ++ show d
  show (Type t)     = "Type:         " ++ show t
  show (When d)     = "Date:         " ++ show d
  show (At t)       = "Time:         " ++ show t
  show (With p)     = "Participants: " ++ show p
  show (Repeat r)   = "Repetitions:  " ++ show r
-- made for dealing with Maybe values: applies f to what is inside the Just
applyMaybe :: (a -> b) -> Maybe a -> Maybe b
applyMaybe _ Nothing  = Nothing
applyMaybe f (Just x) = Just (f x)

-- task 2: an event is shown one descriptor per line, always in the order of the Final Project Document
-- (description, type, date, time, participants, repetitions), whatever order they are stored in.
-- The accessors find each descriptor and we put it back in its constructor to use its Show with the label
instance Show Event where
  show e = joinWith "\n" [show d | Just d <- inOrder] -- we only keep the Just, so missing descriptors are left out
    where
      inOrder = [ applyMaybe Descript (getDesc e)
                , applyMaybe Type     (getType e)
                , applyMaybe When     (getDate e)
                , applyMaybe At       (getTime e)
                , applyMaybe With     (getParticipants e)
                , applyMaybe Repeat   (getRep e) ]

-- An agenda: the owner, then each event separated by a blank line
instance Show Agenda where
  show (Agenda owner es) = joinWith "\n\n" (("Agenda of " ++ show owner) : map show es)
-- The number of a month, January is 1 and December is 12
monthNumber :: Month -> Int
monthNumber January   = 1
monthNumber February  = 2
monthNumber March     = 3
monthNumber April     = 4
monthNumber May       = 5
monthNumber June      = 6
monthNumber July      = 7
monthNumber August    = 8
monthNumber September = 9
monthNumber October   = 10
monthNumber November  = 11
monthNumber December  = 12

-- Months in calendar order, we compare their numbers
instance Ord Month where
  m1 <= m2 = monthNumber m1 <= monthNumber m2

-- Dates in calendar order: first by year, then by month, then by day.
-- We don't compare the working day Bool (same as in Eq Date). An invalid date goes after every valid one
instance Ord Date where
  ValidDate (d1, m1, y1) _ <= ValidDate (d2, m2, y2) _ = (y1, monthNumber m1, d1) <= (y2, monthNumber m2, d2) -- we compare each element in the tuple
  ValidDate _ _            <= InvalidDate              = True
  InvalidDate              <= ValidDate _ _            = False
  InvalidDate              <= InvalidDate              = True
-- A part of a time turned into something easy to order, a given hour goes before a missing one
hourKey :: Maybe (Hours, Minutes) -> (Int, Hours, Minutes)
hourKey (Just (h, m)) = (0, h, m)
hourKey Nothing       = (1, 0, 0)

-- same idea for the duration
durationKey :: Maybe Duration -> (Int, Duration)
durationKey (Just n) = (0, n)
durationKey Nothing  = (1, 0)

-- Times ordered by start first, then end, then duration. Missing parts go last
instance Ord Time where
  Time s1 e1 d1 <= Time s2 e2 d2 = (hourKey s1, hourKey e1, durationKey d1) <= (hourKey s2, hourKey e2, durationKey d2)
-- The twelve months in calendar order in a list, will come in handy later
months :: [Month]
months = [January, February, March, April, May, June, July, August, September, October, November, December]

-- Number of days of a month (no leap years, February always has 28)
daysInMonth :: Month -> Int
daysInMonth m
  | m == February                               = 28
  | m `elem` [April, June, September, November] = 30
  | otherwise                                   = 31

-- Test: daysInMonth February   -- 28
-- Test: daysInMonth April      -- 30
-- Turn a day into a number, Monday is 0
weekdayNumber :: Weekday -> Int
weekdayNumber Monday    = 0
weekdayNumber Tuesday   = 1
weekdayNumber Wednesday = 2
weekdayNumber Thursday  = 3
weekdayNumber Friday    = 4
weekdayNumber Saturday  = 5
weekdayNumber Sunday    = 6

-- Turn a number into a day, we use mod 7 so any number works
numberToWeekday :: Int -> Weekday
numberToWeekday n
  | n `mod` 7 == 0 = Monday
  | n `mod` 7 == 1 = Tuesday
  | n `mod` 7 == 2 = Wednesday
  | n `mod` 7 == 3 = Thursday
  | n `mod` 7 == 4 = Friday
  | n `mod` 7 == 5 = Saturday
  | otherwise      = Sunday

-- Test: numberToWeekday (weekdayNumber Friday + 3)   -- Monday
-- Calculate the amount of days since Jan 1st to the given date.
-- For each month before m we add all the days in the month, and then we add the days of m
dayOfYear :: Day -> Month -> Int
dayOfYear d m = sum [daysInMonth x | x <- months, x < m] + d - 1 -- subtract 1 because the first day is day 0

-- Test: dayOfYear 1 January   -- 0
-- Test: dayOfYear 1 March     -- 59
-- which weekday January 1st falls on for a given year.
-- Thursday's number + (year - 2026), and back to Weekday
jan1 :: Year -> Weekday
jan1 y = numberToWeekday (weekdayNumber Thursday + (y - 2026))

-- Test: jan1 2026   -- Thursday
-- Test: jan1 2027   -- Friday
-- The weekday of a date, knowing which weekday January 1st of its year is.
-- An invalid date has no weekday, that is why we return a Maybe
dayOfWeek :: Weekday -> Date -> Maybe Weekday
dayOfWeek weekday (ValidDate (d, m, _) _) = Just (numberToWeekday (weekdayNumber weekday + dayOfYear d m))
dayOfWeek _ InvalidDate                   = Nothing

-- Test: dayOfWeek Thursday (ValidDate (30, November, 2026) False)   -- Just Monday
-- National holidays that are on the same day every year
holidayDays :: [(Day, Month)]
holidayDays = [ (1, January), (6, January), (1, May), (15, August), (12, October)
              , (1, November), (6, December), (8, December), (25, December) ]

-- Holidays of 2026 and 2027 as dates. We put the Bool to False because they are not working days,
-- and as Eq Date ignores it, elem still finds them
holidays :: [Date]
holidays = [ValidDate (d, m, y) False | y <- [2026, 2027], (d, m) <- holidayDays]
-- task 3: a date is a working day when it is valid, it is not in the list of holidays
-- and it falls from Monday to Friday ('first' is the weekday of January 1st of its year)
isWorkingDate :: Date -> [Date] -> Weekday -> Bool
isWorkingDate InvalidDate _ _ = False
isWorkingDate date hols first = not (date `elem` hols) && dayOfWeek first date `elem` workdays
  where workdays = [Just Monday, Just Tuesday, Just Wednesday, Just Thursday, Just Friday] -- Just because dayOfWeek gives a Maybe

-- Test: isWorkingDate (ValidDate (30, November, 2026) False) holidays (jan1 2026)   -- True (Monday)
-- Test: isWorkingDate (ValidDate (28, November, 2026) False) holidays (jan1 2026)   -- False (Saturday)
-- Test: isWorkingDate (ValidDate (8, December, 2026) False) holidays (jan1 2026)    -- False (holiday)
-- we build a correct date: InvalidDate if the day does not exist in that month,
-- otherwise a ValidDate with the working day Bool calculated with isWorkingDate
mkDate :: Day -> Month -> Year -> Date
mkDate d m y
  | d < 1 || d > daysInMonth m = InvalidDate
  | otherwise                  = ValidDate (d, m, y) (isWorkingDate (ValidDate (d, m, y) False) holidays (jan1 y))

-- Test: mkDate 31 February 2026   -- invalid date
-- Test: mkDate 30 November 2026   -- 30 November 2026, working day
-- we go to the next date, using mkDate we created previously to simplify the process
nextDate :: Date -> Date
nextDate InvalidDate = InvalidDate
nextDate (ValidDate (d, m, y) _)
  | d == 31 && m == December = mkDate 1 January (y + 1) -- last day of the year
  | d == daysInMonth m       = mkDate 1 (succ m) y -- last day of the month
  | otherwise                = mkDate (d + 1) m y

-- Test: nextDate (mkDate 31 December 2026)   -- 1 January 2027 (non-working day)
-- Test: nextDate (mkDate 28 February 2026)   -- 1 March 2026 (non-working day: it's a Sunday)
-- All the dates from dateStart to dateEnd, both included, in order.
-- Empty if one of them is invalid or if dateStart is after dateEnd
dateRange :: Date -> Date -> [Date]
dateRange dateStart dateEnd
  | dateStart == InvalidDate || dateEnd == InvalidDate = []
  | dateStart > dateEnd                                = []
  | otherwise = dateStart : dateRange (nextDate dateStart) dateEnd -- recursive

-- Test: dateRange (mkDate 30 December 2026) (mkDate 2 January 2027)   -- 4 dates
-- (hours, minutes) to minutes since 00:00, (10, 30) is 630
toMinutes :: (Hours, Minutes) -> Int
toMinutes (h, m) = h * 60 + m

-- minutes since 00:00 back to (hours, minutes), with div and mod
fromMinutes :: Int -> (Hours, Minutes)
fromMinutes m = (m `div` 60, m `mod` 60)

-- Test: fromMinutes (toMinutes (10, 30) + 45)   -- (11,15)
-- Completes a Time that has two of its three parts:
-- with start and end we calculate the duration, with start and duration the end, and with end and duration the start.
-- Otherwise (all three, or fewer than two) it is returned unchanged
fillTime :: Time -> Time
fillTime (Time (Just s) (Just e) Nothing) = Time (Just s) (Just e) (Just (toMinutes e - toMinutes s))
fillTime (Time (Just s) Nothing (Just d)) = Time (Just s) (Just (fromMinutes (toMinutes s + d))) (Just d)
fillTime (Time Nothing (Just e) (Just d)) = Time (Just (fromMinutes (toMinutes e - d))) (Just e) (Just d)
fillTime t = t

-- Test: fillTime (Time (Just (9, 45)) Nothing (Just 30))   -- start 09:45, end 10:15, duration 30 min
-- Start and end of a time in minutes since midnight, after completing it with fillTime.
-- Nothing if the start or the end cannot be known (for example when there is only a duration).
-- We use it later to detect overlaps
startEnd :: Time -> Maybe (Int, Int)
startEnd t = fromFilled (fillTime t)
  where
    fromFilled (Time (Just s) (Just e) _) = Just (toMinutes s, toMinutes e) -- the duration is not needed here
    fromFilled _                          = Nothing

-- Test: startEnd (Time (Just (10, 0)) Nothing (Just 45))   -- Just (600,645)
-- Test: startEnd (Time Nothing Nothing (Just 45))          -- Nothing
-- is this time possible? we compare in minutes, and 24 * 60 is midnight
-- (the Final Project Document says events start and end on the same day)
validTime :: Time -> Bool
validTime (Time Nothing  Nothing  Nothing)  = False -- the time is required
validTime (Time Nothing  Nothing  (Just d)) = d > 0 && d <= 24 * 60
validTime (Time (Just _) Nothing  Nothing)  = True
validTime (Time Nothing  (Just _) Nothing)  = True
validTime (Time (Just s) (Just e) Nothing)  = toMinutes s < toMinutes e -- the end must be after the start
validTime (Time (Just s) Nothing  (Just d)) = d > 0 && toMinutes s + d <= 24 * 60
validTime (Time Nothing  (Just e) (Just d)) = d > 0 && toMinutes e - d >= 0
validTime (Time (Just s) (Just e) (Just d)) = d > 0 && toMinutes s + d == toMinutes e -- the three must agree
-- when there is a When descriptor, it returns True
isWhen :: EventCharacteristic -> Bool
isWhen (When _) = True
isWhen _        = False

-- same for the At descriptor (the time)
isAt :: EventCharacteristic -> Bool
isAt (At _) = True
isAt _      = False

-- The event with its date replaced by the given one (or added, if it had none).
-- We remove the old When so the event never has two dates
setDate :: Date -> Event -> Event
setDate date (Event descriptors) = Event (When date : [d | d <- descriptors, not (isWhen d)])

-- same as setDate but with the time
setTime :: Time -> Event -> Event
setTime time (Event descriptors) = Event (At time : [d | d <- descriptors, not (isAt d)])
-- task 4: completes the Time of an event. If it has two of start, end and duration,
-- the third one is calculated with fillTime and the old At descriptor is replaced.
-- An event without a Time is returned unchanged
completeTime :: Event -> Event
completeTime (Event descriptors) = fill (getTime (Event descriptors)) -- getTime gives a Maybe
  where
    fill Nothing  = Event descriptors
    fill (Just t) = Event (At (fillTime t) : [d | d <- descriptors, not (isAt d)])
-- Owner of the test agenda
pedro :: Person
pedro = Person "Pedro"

-- participant of the shared events
saul :: Person
saul = Person "Saul"

-- Punctual work event with a valid date, start and end times given, without duration
meeting :: Event
meeting = Event [ Descript (Description "Important meeting"), Type Work, When (mkDate 21 July 2027)
                , At (Time (Just (10, 0)) (Just (13, 0)) Nothing), With (Participants pedro [saul]), Repeat Punctual ]

-- event not scheduled yet: no date and only a duration
gym :: Event
gym = Event [Descript (Description "Gym"), Type Private, At (Time Nothing Nothing (Just 60)), With (Participants pedro[]), Repeat Punctual]

-- same day as the meeting from 12:00 to 13:00, so it overlaps
lunch :: Event
lunch = Event [ Descript (Description "Lunch"), Type Private, When (mkDate 21 July 2027)
              , At (Time (Just (12, 0)) Nothing (Just 60)), With (Participants pedro []) , Repeat Punctual ]

-- starts at 13:00, just when the meeting ends, so it does not overlap
after :: Event
after = Event [ Descript (Description "After"), Type Work, When (mkDate 21 July 2027)
              , At (Time (Just (13, 0)) Nothing (Just 60)), With (Participants pedro[]), Repeat Punctual ]

-- every week from 7 to 31 July 2027, 9:00 to 11:00. The one on 21 July overlaps the meeting
weekly :: Event
weekly = Event [ Descript (Description "Weekly"), Type Work, When (mkDate 7 July 2027)
               , At (Time (Just (9, 0)) (Just (11, 0)) Nothing), With (Participants pedro [])
               , Repeat (Weekly (mkDate 31 July 2027)) ]

-- test agenda
agenda :: Agenda
agenda = Agenda pedro [meeting]
-- Test: meeting                          -- task 2
-- Test: getTime (completeTime meeting)   -- task 4, duration 180 min
-- Test: completeTime gym == gym          -- True, only a duration so it stays the same
-- an event is scheduled when it has a valid date and a start time
isScheduled :: Event -> Bool
isScheduled e = hasValidDate (getDate e) && hasStart (getTime e)
  where
    hasValidDate (Just (ValidDate _ _)) = True -- any day and any Bool
    hasValidDate _                      = False -- no date, or InvalidDate
    hasStart (Just (Time (Just _) _ _)) = True -- the first part of the time is the start
    hasStart _                          = False
-- the text of the description of an event, "" if it has none
descText :: Event -> String
descText e = textOf (getDesc e)
  where
    textOf (Just (Description s)) = s
    textOf Nothing                = ""

-- does scheduled event a go before (or with) b? first by date, then by time, and if both are equal by name
byDateTime :: Event -> Event -> Bool
byDateTime a b = (getDate a, getTime a, descText a) <= (getDate b, getTime b, descText b)


-- does event a go before (or with) b in alphabetical order? Strings are compared letter by letter
byName :: Event -> Event -> Bool
byName a b = descText a <= descText b
-- 'before' is the function that says if x goes before y (byDateTime or byName),
-- so it is generic on purpose to use the same sort for both
sortWith :: (a -> a -> Bool) -> [a] -> [a]
sortWith _ []            = []
sortWith before (x : xs) = insertWith before x (sortWith before xs) -- we sort the rest and then put x in its place

-- puts x in its place inside a list that is already sorted
insertWith :: (a -> a -> Bool) -> a -> [a] -> [a]
insertWith _ x [] = [x]
insertWith before x (y : ys)
  | before x y = x : y : ys
  | otherwise  = y : insertWith before x ys
-- task 5: first the scheduled events sorted by date and time,
-- and then the ones not scheduled yet sorted by name
listAgenda :: Agenda -> [Event]
listAgenda (Agenda _ es) =
  sortWith byDateTime [e | e <- es, isScheduled e]
    ++ sortWith byName [e | e <- es, not (isScheduled e)]

-- Test: listAgenda (Agenda pedro [gym, meeting])   -- meeting first, then gym
-- compares one part of a time. If the search doesn't give that part (Nothing) anything is fine,
-- if it gives it, it must be equal. It is generic (Eq a) because we use it for the hours and for the duration
partMatches :: Eq a => Maybe a -> Maybe a -> Bool
partMatches Nothing  _ = True
partMatches (Just x) y = Just x == y

-- an event matches a searched time when every part given in the search is equal in the event,
-- so "start 11:00" finds every event that starts at 11:00
timeMatches :: Time -> Maybe Time -> Bool
timeMatches _ Nothing = False
timeMatches (Time qs qe qd) (Just (Time s e d)) = partMatches qs s && partMatches qe e && partMatches qd d
-- all the persons of an event, owner first
personsOf :: Participants -> [Person]
personsOf (Participants owner others) = owner : others

-- every searched person is in the event (the event can have more people)
participantsMatch :: Participants -> Maybe Participants -> Bool
participantsMatch _ Nothing  = False
participantsMatch q (Just p) = all (\x -> elem x (personsOf p)) (personsOf q)

-- same frequency (punctual, daily, weekly or working days), we don't compare the last date
repMatches :: Repetitions -> Maybe Repetitions -> Bool
repMatches Punctual        (Just Punctual)        = True
repMatches (Daily _)       (Just (Daily _))       = True
repMatches (Weekly _)      (Just (Weekly _))      = True
repMatches (WorkingDays _) (Just (WorkingDays _)) = True
repMatches _               _                      = False
-- does the event have this descriptor? description, type and date must be equal,
-- time, participants and repetitions can be searched partially (see above)
matches :: EventCharacteristic -> Event -> Bool
matches (Descript d) e = getDesc e == Just d
matches (Type t)     e = getType e == Just t
matches (When d)     e = getDate e == Just d
matches (At t)       e = timeMatches t (getTime e)
matches (With p)     e = participantsMatch p (getParticipants e)
matches (Repeat r)   e = repMatches r (getRep e)
-- task 6: the events of the agenda that have every descriptor of the list but an empty list finds nothing 
searchEvents :: [EventCharacteristic] -> Agenda -> [Event]
searchEvents [] _  = [] -- an empty query is an error, so it finds nothing
searchEvents qs (Agenda _ es) = [e | e <- es, all (\q -> matches q e) qs]

-- Test: searchEvents [Type Work, With (Participants saul [])] agenda   -- [meeting]
-- Test: searchEvents [] agenda -- [], an empty query finds nothing 
-- task 7: the agenda without the events that have every descriptor of the list.
-- With an empty list we give back the same agenda, if not every event would match and we would delete everything
deleteEvents :: [EventCharacteristic] -> Agenda -> Agenda
deleteEvents [] agenda        = agenda
deleteEvents qs (Agenda o es) = Agenda o [e | e <- es, not (all (\q -> matches q e) qs)] -- we keep the ones that don't match

-- Test: deleteEvents [Type Work] agenda   -- agenda with no events
-- all the dates on which an event happens, from its first date and following its repetition
occurrences :: Date -> Repetitions -> [Date]
occurrences InvalidDate _           = []
occurrences start Punctual          = [start]
occurrences start (Daily end)       = dateRange start end
-- we number the days with zip and keep one of every 7, so it is always the same weekday
occurrences start (Weekly end)      = [y | (x, y) <- zip [0..] (dateRange start end), x `mod` 7 == 0]
-- Filter using the flag that we already have calculated in mkDate
occurrences start (WorkingDays end) = [x | x@(ValidDate _ True) <- dateRange start end]

-- Test: occurrences (mkDate 1 December 2026) (Weekly (mkDate 31 December 2026))       -- 1, 8, 15, 22 and 29 December
-- Test: occurrences (mkDate 4 December 2026) (WorkingDays (mkDate 9 December 2026))   -- 4, 7 and 9 December
-- the busy slots of an event: for each day it happens, (date, (start, end)) in minutes.
-- If it has no date, no time, or we can't know the start and end, it has no slots.
-- If it has no Repeat descriptor we take it as punctual
eventSlots :: Event -> [(Date, (Int, Int))]
eventSlots e = build (getDate e) (getTime e) (getRep e)
  where
    build (Just d) (Just t) r = withTimes (occurrences d (orPunctual r)) (startEnd t)
    build _ _ _               = []
    withTimes dates (Just se) = [(o, se) | o <- dates] -- every date with the same start and end
    withTimes _     Nothing   = []
    orPunctual Nothing  = Punctual
    orPunctual (Just r) = r

-- Test: eventSlots meeting   -- one slot, 21 July 2027 from 600 to 780
-- do the two events ever happen at the same time? we compare every slot of e1 with every slot of e2
overlap :: Event -> Event -> Bool
overlap e1 e2 = or [ d1 == d2 && s1 < f2 && s2 < f1
                   | (d1, (s1, f1)) <- eventSlots e1
                   , (d2, (s2, f2)) <- eventSlots e2 ]

-- does the event overlap any event of the agenda?
conflicts :: Event -> Agenda -> Bool
conflicts e (Agenda _ es) = any (overlap e) es

-- Test: overlap lunch meeting     -- True
-- Test: overlap after meeting     -- False
-- Test: conflicts weekly agenda   -- True, the one on 21 July
-- an event is well formed when it has every required descriptor exactly once
-- (description, type, time, participants and repetitions) and at most one date,
-- its time is possible (validTime) and the last repetition is a valid date that is not before the first one
wellFormed :: Event -> Bool
wellFormed (Event ds) =
  once [d | Descript d <- ds] && once [t | Type t <- ds] && once [t | At t <- ds]
  && once [p | With p <- ds] && once [r | Repeat r <- ds] && length [d | When d <- ds] <= 1
  && and [validTime t | At t <- ds] && and [lastOk d r | When d <- ds, Repeat r <- ds]
  where
    once xs = length xs == 1
    lastOk _ Punctual        = True
    lastOk d (Daily l)       = l /= InvalidDate && d <= l
    lastOk d (Weekly l)      = l /= InvalidDate && d <= l
    lastOk d (WorkingDays l) = l /= InvalidDate && d <= l

-- an event is fully specified when it has a valid date and we can know its start and end
fullySpecified :: Event -> Bool
fullySpecified e = validDate (getDate e) && knownTimes (getTime e)
  where
    validDate (Just (ValidDate _ _)) = True
    validDate _                      = False
    knownTimes (Just t) = startEnd t /= Nothing
    knownTimes Nothing  = False

-- task 8: inserts the event (with its time completed) if it does not overlap with any other.
-- The Final Project Document says to raise an error if it is not fully specified, but error is forbidden,
-- so we return a Maybe: Nothing is the error, Just the same agenda if it overlaps, and Just the new agenda if it was added
insert :: Event -> Agenda -> Maybe Agenda
insert e (Agenda o es)
  | not (wellFormed full)        = Nothing -- missing or wrong descriptors
  | not (fullySpecified full)    = Nothing
  | not (ownerFirst (getParticipants full)) = Nothing -- the owner of the agenda must be the first participant
  | conflicts full (Agenda o es) = Just (Agenda o es)
  | otherwise                    = Just (Agenda o (es ++ [full]))
  where
    full = completeTime e -- so an event with start and duration is stored with its end too
    ownerFirst (Just (Participants p _)) = p == o
    ownerFirst Nothing                   = False

-- Test: insert gym agenda == Nothing         -- True, it is not scheduled
-- Test: insert (Event [Descript (Description "No type"), When (mkDate 22 July 2027), At (Time (Just (9, 0)) Nothing (Just 30))]) agenda   -- Nothing, descriptors are missing
-- Test: insert lunch agenda == Just agenda   -- True, it overlaps so the agenda doesn't change
-- Test: insert after agenda                  -- the agenda with the meeting and After
-- how many minutes between one possible start and the next, like in google calendar
slotStep :: Int
slotStep = 15

-- every (date, time) between two dates where the event could go.
-- If the time already has start and end we only try different days,
-- if it only has a duration we also try a start every slotStep minutes
candidates :: Time -> Date -> Date -> [(Date, Time)]
candidates t date1 date2
  | not (validTime t) = []
  | otherwise         = [(d, slot) | d <- dateRange date1 date2, slot <- slotsOf (fillTime t)]
  where
    -- fixed hour: only that one
    slotsOf (Time (Just s) (Just e) dur) = [Time (Just s) (Just e) dur]
    -- only a duration: a possible start every slotStep minutes, ending before midnight
    slotsOf (Time Nothing Nothing (Just d)) =
      [Time (Just (fromMinutes s)) (Just (fromMinutes (s + d))) (Just d) | s <- [0, slotStep .. 24 * 60 - d]]
    -- only a start or only an end: we don't know how long it is
    slotsOf _ = []

-- Test: take 3 (candidates (Time Nothing Nothing (Just 60)) (mkDate 1 March 2026) (mkDate 2 March 2026))          -- 00:00, 00:15, 00:30 on 1 March
-- Test: candidates (Time (Just (10, 0)) (Just (11, 0)) Nothing) (mkDate 1 March 2026) (mkDate 2 March 2026)       -- 10:00-11:00 on 1 and 2 March
-- Test: candidates (Time (Just (10, 0)) Nothing Nothing) (mkDate 1 March 2026) (mkDate 2 March 2026)              -- []

-- the event moved to that day and time
placeEvent :: (Date, Time) -> Event -> Event
placeEvent (d, t) e = setDate d (setTime t e)

-- Test: placeEvent (mkDate 22 July 2027, Time (Just (9, 0)) (Just (10, 0)) (Just 60)) gym   -- gym on 22 July from 9:00 to 10:00
-- like isWhen and isAt, but for the Repeat descriptor
isRepeat :: EventCharacteristic -> Bool
isRepeat (Repeat _) = True
isRepeat _          = False

-- the event without repetitions, because tasks 9 and 10 only place it once
-- we take out its Repeat and put Punctual instead
asPunctual :: Event -> Event
asPunctual (Event descriptors) = Event (Repeat Punctual : [d | d <- descriptors, not (isRepeat d)])

-- Test: asPunctual weekly   -- same as weekly but only on 7 July
-- the candidates where the event fits without overlapping anything of the agenda.
-- for events that have repetition, we not only check the first occurrence, we also check the rest of the occurrences and see if they fit in the agenda.
-- If the event has no time we can't know how long it is, so there are none
freeSlots :: Event -> Agenda -> Date -> Date -> [(Date, Time)]
freeSlots e agenda date1 date2 = [slot | slot <- options (getTime e), wellFormed (placeEvent slot e), not (conflicts (placeEvent slot e) agenda)]
  where
    options (Just t) = candidates t date1 date2
    options Nothing  = []

-- Test: freeSlots lunch agenda (mkDate 21 July 2027) (mkDate 22 July 2027)          -- only 22 July, on the 21st there is the meeting
-- Test: length (freeSlots gym agenda (mkDate 21 July 2027) (mkDate 21 July 2027))   -- 78: 93 starts minus the 15 that touch the meeting
-- one agenda for each free slot, keeping the repetitions of the event
allPossibleSchedulesRepeated :: Event -> Agenda -> Date -> Date -> [Agenda]
allPossibleSchedulesRepeated e agenda@(Agenda owner events) date1 date2 
  | not (wellFormed e) = [] -- we never put a wrong event in agenda
  | otherwise = [Agenda owner (placeEvent slot e : events) | slot <- freeSlots e agenda date1 date2]

-- the same but placing the event only once (task 10)
allPossibleSchedules :: Event -> Agenda -> Date -> Date -> [Agenda]
allPossibleSchedules e agenda date1 date2 = allPossibleSchedulesRepeated (asPunctual e) agenda date1 date2

-- Test: length (allPossibleSchedules gym agenda (mkDate 21 July 2027) (mkDate 21 July 2027))            -- 78
-- Test: length (allPossibleSchedulesRepeated weekly agenda (mkDate 7 July 2027) (mkDate 7 July 2027))   -- 0, the 21st clashes with the meeting
-- The first agenda of allPossibleSchedules, or the original one if there is none
scheduleEvent :: Event -> Agenda -> Date -> Date -> Agenda
scheduleEvent e agenda date1 date2
    | allPossibleSchedules e agenda date1 date2 == [] = agenda
    | otherwise = head (allPossibleSchedules e agenda date1 date2)
-- scheduleEvent for events that repeat: all the repetitions have to fit.
-- If there are no possible agendas we keep the original, if there are we take the first one
scheduleRepeatedEvent :: Event -> Agenda -> Date -> Date -> Agenda
scheduleRepeatedEvent e agenda date1 date2 = case allPossibleSchedulesRepeated e agenda date1 date2 of
    []      -> agenda
    (x : _) -> x

-- weekly is a trial event created in section 5
-- Test: scheduleRepeatedEvent weekly agenda (mkDate 7 July 2027) (mkDate 7 July 2027) == agenda   -- True, the 21st clashes with the meeting
-- task 12: the first slot that is free in the agenda of every participant, and the event goes there in all of them.
-- If there is no common slot, the agendas stay the same
scheduleSharedEvent :: Event -> [Agenda] -> Date -> Date -> [Agenda]
scheduleSharedEvent _ [] _ _ = [] -- no agendas, nothing to do
scheduleSharedEvent e (first : rest) date1 date2
  | not (wellFormed e) = first : rest -- we never put a wrong event in the agendas
  | otherwise = case common of
    []         -> first : rest
    (slot : _) -> [Agenda owner (placeEvent slot e : events) | Agenda owner events <- first : rest] -- if there is any available slot in all agendas, we place the event in all of them and return the new agendas
  where
    -- free in the first agenda (freeSlots) and also in all the others
    common = [slot | slot <- freeSlots e first date1 date2, all (\agenda -> not (conflicts (placeEvent slot e) agenda)) rest] -- apply the function to "rest" agendas

-- Test: scheduleSharedEvent lunch [Agenda saul [], agenda] (mkDate 21 July 2027) (mkDate 22 July 2027)   -- lunch on 22 July in both, the 21st Pedro has the meeting
-- Test: length (scheduleSharedEvent lunch [] (mkDate 21 July 2027) (mkDate 22 July 2027))                 -- 0, no agendas
-- a whole number from a text of digits, "52" gives Just 52 and "5x" gives Nothing.
-- we only use read when we know every character is a digit, so it can't fail
parseNumber :: String -> Maybe Int
parseNumber "" = Nothing
parseNumber s
  | all (\c -> elem c "0123456789") s = Just (read s)
  | otherwise                         = Nothing

-- "private", "doctors" or "work"
parseType :: String -> Maybe CalendarType
parseType "private" = Just Private
parseType "doctors" = Just Doctors
parseType "work"    = Just Work
parseType _         = Nothing

-- a month from its number, 1 is January and 12 is December
parseMonth :: Int -> Maybe Month
parseMonth n
  | n >= 1 && n <= 12 = Just (months !! (n - 1)) -- !! starts counting at 0
  | otherwise         = Nothing
-- a date to search, from the day, the month (as a number) and the year.
-- The Bool doesn't matter here because Eq Date ignores it
buildDate :: String -> String -> String -> Maybe Date
buildDate d m y = dateFrom (parseNumber d) (maybeMonth (parseNumber m)) (parseNumber y)
  where
    maybeMonth Nothing  = Nothing
    maybeMonth (Just n) = parseMonth n
    dateFrom (Just dd) (Just mm) (Just yy)
      | dd >= 1 && dd <= 31 = Just (ValidDate (dd, mm, yy) True)
    dateFrom _ _ _ = Nothing

-- an hour of the day "hh:mm", "10:30" gives Just (10, 30)
parseHM :: String -> Maybe (Hours, Minutes)
parseHM s = hmFrom (break (== ':') s) -- break splits the text where the ':' is
  where
    hmFrom (h, ':' : m) = checkHM (parseNumber h) (parseNumber m)
    hmFrom _            = Nothing
    checkHM (Just h) (Just m)
      | h < 24 && m < 60 = Just (h, m)
    checkHM _ _ = Nothing

-- the kind of repetition to search. We don't ask for the last date because searching only compares the frequency
parseRep :: String -> Maybe Repetitions
parseRep "punctual"     = Just Punctual
parseRep "daily"        = Just (Daily InvalidDate)
parseRep "weekly"       = Just (Weekly InvalidDate)
parseRep "working days" = Just (WorkingDays InvalidDate)
parseRep _              = Nothing
-- shows a question and reads the answer
ask :: String -> IO String
ask question = do
  putStrLn question
  getLine

-- asks for the value of the chosen descriptor and builds it, Nothing if it is not valid
askDescriptor :: String -> IO (Maybe EventCharacteristic)
askDescriptor "1" = do
  s <- ask "Description:"
  return (if s == "" then Nothing else Just (Descript (Description s)))
askDescriptor "2" = do
  s <- ask "Type (private, doctors or work):"
  return (applyMaybe Type (parseType s))
askDescriptor "3" = do
  d <- ask "Day (1-31):"
  m <- ask "Month (1-12):"
  y <- ask "Year:"
  return (applyMaybe When (buildDate d m y))
askDescriptor "4" = do
  s <- ask "Start time (hh:mm):"
  return (applyMaybe (\hm -> At (Time (Just hm) Nothing Nothing)) (parseHM s))
askDescriptor "5" = do
  s <- ask "End time (hh:mm):"
  return (applyMaybe (\hm -> At (Time Nothing (Just hm) Nothing)) (parseHM s))
askDescriptor "6" = do
  s <- ask "Duration in minutes:"
  return (applyMaybe (\n -> At (Time Nothing Nothing (Just n))) (parseNumber s))
askDescriptor "7" = do
  s <- ask "Name of a participant:"
  return (if s == "" then Nothing else Just (With (Participants (Person s) [])))
askDescriptor "8" = do
  s <- ask "Repetitions (punctual, daily, weekly or working days):"
  return (applyMaybe Repeat (parseRep s))
askDescriptor _ = return Nothing
-- reads descriptors one by one until the user chooses 0.
-- If one is not valid we say it and ask again
readDescriptors :: IO [EventCharacteristic]
readDescriptors = do
  option <- ask "Add a descriptor: 1 description, 2 type, 3 date, 4 start time, 5 end time, 6 duration, 7 participant, 8 repetitions, 0 search"
  if option == "0"
    then return []
    else do
      answer <- askDescriptor option
      keep answer
  where
    keep Nothing = do
      putStrLn "Not valid, try again."
      readDescriptors
    keep (Just d) = do
      rest <- readDescriptors
      return (d : rest)

-- prints a list of events with a blank line after each one
printEvents :: [Event] -> IO ()
printEvents [] = return ()
printEvents (e : es) = do
  print e
  putStrLn ""
  printEvents es

-- task 14: asks the user for a list of descriptors and prints the events that have all of them (with searchEvents)
searchEventsIO :: Agenda -> IO ()
searchEventsIO agenda = do
  putStrLn "Search events. Add the descriptors to look for, then choose 0."
  qs <- readDescriptors
  showResult (searchEvents qs agenda)
  where
    showResult [] = putStrLn "No events found."
    showResult es = do
      putStrLn (show (length es) ++ " event(s) found:")
      putStrLn ""
      printEvents es
-- In task 13 we can't let the user create invalid events, so every question checks the answer
-- and if it is not valid it says why and asks again (the function calls itself)

-- a text that is not empty
askText :: String -> IO String
askText question = do
  s <- ask question
  if s == ""
    then do
      putStrLn "It cannot be empty, try again."
      askText question
    else return s

-- a yes or no question, "y" is True and "n" is False
askYesNo :: String -> IO Bool
askYesNo question = do
  s <- ask (question ++ " (y/n)")
  answer s
  where
    answer "y" = return True
    answer "n" = return False
    answer _   = do
      putStrLn "Please answer y or n."
      askYesNo question

-- a whole number
askInt :: String -> IO Int
askInt question = do
  s <- ask question
  answer (parseNumber s)
  where
    answer (Just n) = return n
    answer Nothing  = do
      putStrLn "Not a valid number, try again."
      askInt question

-- the type of the event
askType :: IO CalendarType
askType = do
  s <- ask "Type (private, doctors or work):"
  answer (parseType s)
  where
    answer (Just t) = return t
    answer Nothing  = do
      putStrLn "Not a valid type, try again."
      askType
-- a date that really exists. We build it with mkDate, so the working day Bool is already calculated
askDate :: IO Date
askDate = do
  d <- askInt "Day:"
  m <- askInt "Month (1-12):"
  y <- askInt "Year:"
  check (parseMonth m) d y
  where
    check Nothing _ _      = again -- the month is not between 1 and 12
    check (Just month) d y = valid (mkDate d month y)
    valid InvalidDate = again -- the day doesn't exist in that month
    valid date        = return date
    again = do
      putStrLn "That date does not exist, try again."
      askDate

-- an hour "hh:mm" that can be left empty (then it is Nothing)
askOptionalHM :: String -> IO (Maybe (Hours, Minutes))
askOptionalHM question = do
  s <- ask (question ++ " (hh:mm, or empty to skip)")
  answer s (parseHM s)
  where
    answer "" _        = return Nothing
    answer _ (Just hm) = return (Just hm)
    answer _ Nothing   = do
      putStrLn "Not a valid hour, try again."
      askOptionalHM question

-- a duration in minutes that can be left empty
askOptionalDuration :: IO (Maybe Duration)
askOptionalDuration = do
  s <- ask "Duration in minutes (or empty to skip):"
  answer s (parseNumber s)
  where
    answer "" _       = return Nothing
    answer _ (Just n) = return (Just n)
    answer _ Nothing  = do
      putStrLn "Not a valid number, try again."
      askOptionalDuration
-- asks for start, end and duration (each one can be skipped) and checks them with validTime
askTime :: IO Time
askTime = do
  s <- askOptionalHM "Start time"
  e <- askOptionalHM "End time"
  d <- askOptionalDuration
  check (Time s e d)
  where
    check t
      | validTime t = return t
      | otherwise   = do
          putStrLn "That time is not possible, try again."
          askTime
-- asks for names one by one until the user leaves the line empty
askNames :: IO [Person]
askNames = do
  s <- ask "Name of another participant (or empty to finish):"
  if s == ""
    then return []
    else do
      rest <- askNames
      return (Person s : rest)

-- the participants of the event, the owner is always the first one as the Final Project Document says
askParticipants :: Person -> IO Participants
askParticipants owner = do
  others <- askNames
  return (Participants owner others)

-- asks how the event repeats. If it is not punctual we also ask for the date of the last occurrence,
-- which can't be before the first date of the event
askRepetitions :: Maybe Date -> IO Repetitions
askRepetitions first = do
  s <- ask "Repetitions (punctual, daily, weekly or working days):"
  choose s
  where
    choose "punctual"     = return Punctual
    choose "daily"        = withLast Daily
    choose "weekly"       = withLast Weekly
    choose "working days" = withLast WorkingDays
    choose _ = do
      putStrLn "Not a valid repetition, try again."
      askRepetitions first
    withLast kind = do -- kind is Daily, Weekly or WorkingDays
      putStrLn "Date of the last occurrence:"
      lastDate <- askDate
      check kind lastDate
    check kind lastDate
      | notBefore first lastDate = return (kind lastDate)
      | otherwise = do
          putStrLn "The last occurrence cannot be before the first one, try again."
          withLast kind
    notBefore Nothing  _ = True -- the event has no date, so any last date is fine
    notBefore (Just d) l = d <= l
-- asks for a date only if the event has one
askDateIfAny :: Bool -> IO (Maybe Date)
askDateIfAny False = return Nothing
askDateIfAny True  = do
  d <- askDate
  return (Just d)

-- the When descriptor as a list, empty if there is no date, so we can join it with ++
dateDescriptor :: Maybe Date -> [EventCharacteristic]
dateDescriptor Nothing  = []
dateDescriptor (Just d) = [When d]

-- asks the user for a whole event. Every question checks its answer,
-- so the event is always correct and each descriptor appears only once
askEvent :: Person -> IO Event
askEvent owner = do
  desc    <- askText "Description:"
  kind    <- askType
  hasDate <- askYesNo "Does the event have a date?" -- the date is optional
  date    <- askDateIfAny hasDate
  time    <- askTime
  people  <- askParticipants owner
  rep     <- askRepetitions date
  return (Event ([Descript (Description desc), Type kind] ++ dateDescriptor date ++ [At time, With people, Repeat rep]))
-- tries to add the event with insert (task 8) and tells the user what happened.
-- Nothing means it is not complete: we only keep it (not scheduled) if it has no date and only a duration,
-- because those are the only events that can wait at the end of the agenda.
-- If insert gives back the same agenda it overlaps, so we don't add it
addToAgenda :: Event -> Agenda -> IO Agenda
addToAgenda e agenda = added (insert e agenda)
  where
    added Nothing
      | waiting e = do
          putStrLn "Event added (not scheduled yet)."
          return (withEvent agenda)
      | otherwise = do
          putStrLn "The event needs a date and a start or end time, or only a duration, so it was NOT added."
          return agenda
    added (Just new)
      | new == agenda = do
          putStrLn "It overlaps another event, so it was NOT added."
          return agenda
      | otherwise = do
          putStrLn "Event added."
          return new
    withEvent (Agenda o es) = Agenda o (es ++ [e])
    -- the only events that can wait unscheduled have no date and only a duration
    waiting x = wellFormed x && getDate x == Nothing && onlyDuration (getTime x)
    onlyDuration (Just (Time Nothing Nothing (Just _))) = True
    onlyDuration _                                      = False

-- keeps asking for events until the user says "n"
addEvents :: Agenda -> IO Agenda
addEvents agenda = do
  more <- askYesNo "Add an event?"
  next more
  where
    next False = return agenda
    next True  = do
      e <- askEvent (getOwner agenda)
      newAgenda <- addToAgenda e agenda
      addEvents newAgenda

-- task 13: creates an agenda from scratch, first the name of the owner and then as many events as the user wants
createAgendaIO :: IO Agenda
createAgendaIO = do
  putStrLn "Create a new agenda."
  name <- askText "Name of the owner:"
  addEvents (Agenda (Person name) [])

-- ============================================================
-- 10. Full example: two complete agendas
-- ============================================================
-- Pedro's and Saul's week from 19 to 23 July 2027 (Monday to Friday),
-- with every type, repetition and kind of time, to try all the tasks together

-- Pedro's events
fpClass :: Event -- every Monday 9:00 to 11:00 until the end of July
fpClass = Event [ Descript (Description "FP class"), Type Work, When (mkDate 19 July 2027)
                , At (Time (Just (9, 0)) (Just (11, 0)) Nothing), With (Participants pedro []), Repeat (Weekly (mkDate 31 July 2027)) ]

standup :: Event -- working days at 8:30, 15 minutes
standup = Event [ Descript (Description "Standup"), Type Work, When (mkDate 19 July 2027)
                , At (Time (Just (8, 30)) (Just (8, 45)) (Just 15)), With (Participants pedro []), Repeat (WorkingDays (mkDate 23 July 2027)) ]

dentist :: Event -- start and duration, the end is completed
dentist = Event [ Descript (Description "Dentist"), Type Doctors, When (mkDate 20 July 2027)
                , At (Time (Just (17, 0)) (Just (17, 45)) (Just 45)), With (Participants pedro []), Repeat Punctual ]

dinner :: Event -- shared with Saul, Pedro is the owner in his agenda
dinner = Event [ Descript (Description "Dinner"), Type Private, When (mkDate 23 July 2027)
               , At (Time (Just (21, 0)) (Just (23, 0)) Nothing), With (Participants pedro [saul]), Repeat Punctual ]

reading :: Event -- not scheduled yet, only a duration
reading = Event [ Descript (Description "Reading"), Type Private
                , At (Time Nothing Nothing (Just 30)), With (Participants pedro []), Repeat Punctual ]

pedroAgenda :: Agenda
pedroAgenda = Agenda pedro [fpClass, standup, dentist, dinner, reading]

-- Saul's events
lab :: Event -- every day from Monday to Wednesday, 9:00 to 12:00
lab = Event [ Descript (Description "Lab"), Type Work, When (mkDate 19 July 2027)
            , At (Time (Just (9, 0)) (Just (12, 0)) Nothing), With (Participants saul []), Repeat (Daily (mkDate 21 July 2027)) ]

physio :: Event
physio = Event [ Descript (Description "Physio"), Type Doctors, When (mkDate 21 July 2027)
               , At (Time (Just (16, 0)) (Just (17, 0)) (Just 60)), With (Participants saul []), Repeat Punctual ]

football :: Event -- Thursdays 19:00 to 21:00
football = Event [ Descript (Description "Football"), Type Private, When (mkDate 22 July 2027)
                 , At (Time (Just (19, 0)) (Just (21, 0)) Nothing), With (Participants saul []), Repeat (Weekly (mkDate 29 July 2027)) ]

dinnerSaul :: Event -- the same dinner, but in Saul's agenda he is the owner
dinnerSaul = Event [ Descript (Description "Dinner"), Type Private, When (mkDate 23 July 2027)
                   , At (Time (Just (21, 0)) (Just (23, 0)) Nothing), With (Participants saul [pedro]), Repeat Punctual ]

saulAgenda :: Agenda
saulAgenda = Agenda saul [lab, physio, football, dinnerSaul]

-- events to add or schedule
review :: Event -- Tuesday 10:00, an hour. Doesn't overlap anything of Pedro
review = Event [ Descript (Description "Code review"), Type Work, When (mkDate 20 July 2027)
               , At (Time (Just (10, 0)) Nothing (Just 60)), With (Participants pedro []), Repeat Punctual ]

clash :: Event -- Monday 10:00, overlaps the FP class
clash = Event [ Descript (Description "Clash"), Type Work, When (mkDate 19 July 2027)
              , At (Time (Just (10, 0)) Nothing (Just 30)), With (Participants pedro []), Repeat Punctual ]

sync :: Event -- 10:00 to 11:00 with both of them, no date: scheduleSharedEvent looks for a day
sync = Event [ Descript (Description "Sync"), Type Work
             , At (Time (Just (10, 0)) (Just (11, 0)) Nothing), With (Participants pedro [saul]), Repeat Punctual ]

swim :: Event -- 8:00 to 9:00 every day from Monday to Friday
swim = Event [ Descript (Description "Swim"), Type Private, When (mkDate 19 July 2027)
             , At (Time (Just (8, 0)) (Just (9, 0)) Nothing), With (Participants pedro []), Repeat (Daily (mkDate 23 July 2027)) ]

-- Test: pedroAgenda                                              -- the whole agenda
-- Test: listAgenda pedroAgenda                                   -- task 5, by date and time, Reading at the end
-- Test: listAgenda saulAgenda
-- Test: searchEvents [Type Work] pedroAgenda                     -- task 6, FP class and Standup
-- Test: searchEvents [With (Participants saul [])] pedroAgenda   -- the dinner
-- Test: deleteEvents [Type Doctors] saulAgenda                   -- task 7, without the physio
-- Test: insert review pedroAgenda                                -- task 8, added with its end (11:00)
-- Test: insert clash pedroAgenda == Just pedroAgenda             -- True, overlaps the class
-- Test: insert reading pedroAgenda == Nothing                    -- True, it has no date
-- Test: scheduleEvent reading pedroAgenda (mkDate 20 July 2027) (mkDate 20 July 2027)                  -- task 10, Reading on 20 July at 00:00
-- Test: scheduleRepeatedEvent swim pedroAgenda (mkDate 19 July 2027) (mkDate 19 July 2027) == pedroAgenda   -- True, the standup at 8:30 clashes
-- Test: scheduleSharedEvent sync [pedroAgenda, saulAgenda] (mkDate 19 July 2027) (mkDate 23 July 2027)    -- task 12, Sync on 22 July in both (Mon Pedro has class, Mon-Wed Saul has lab)

-- all the checks above in one: it has to give True
checks :: [Bool]
checks =
  [ length (listAgenda pedroAgenda) == 5
  , descText (last (listAgenda pedroAgenda)) == "Reading"                       -- unscheduled goes last
  , searchEvents [Type Work] pedroAgenda == [fpClass, standup]
  , searchEvents [With (Participants saul [])] pedroAgenda == [dinner]
  , deleteEvents [Type Doctors] saulAgenda == Agenda saul [lab, football, dinnerSaul]
  , insert review pedroAgenda == Just (Agenda pedro [fpClass, standup, dentist, dinner, reading, completeTime review])
  , insert clash pedroAgenda == Just pedroAgenda
  , insert reading pedroAgenda == Nothing
  , conflicts dinnerSaul pedroAgenda                                             -- the same dinner in both agendas
  , length (allPossibleSchedules reading pedroAgenda (mkDate 24 July 2027) (mkDate 24 July 2027)) == 95   -- Saturday, free all day: a start every 15 min from 00:00 to 23:30
  , scheduleRepeatedEvent swim pedroAgenda (mkDate 19 July 2027) (mkDate 19 July 2027) == pedroAgenda
  , scheduleRepeatedEvent swim saulAgenda (mkDate 19 July 2027) (mkDate 19 July 2027) /= saulAgenda   -- Saul has nothing at 8:00
  , [length (searchEvents [Descript (Description "Sync"), When (mkDate 22 July 2027)] x) | x <- shared] == [1, 1]   -- placed on Thursday in both
  , scheduleSharedEvent sync [pedroAgenda, saulAgenda] (mkDate 19 July 2027) (mkDate 21 July 2027) == [pedroAgenda, saulAgenda] -- no common day
  ]
  where
    shared = scheduleSharedEvent sync [pedroAgenda, saulAgenda] (mkDate 19 July 2027) (mkDate 23 July 2027)

-- Test: and checks   -- True
