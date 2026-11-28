-- =====================================================================
-- Scheduling.hs  (phase 2 of BOTH persons)
-- ---------------------------------------------------------------------
-- Functions that need both the time types (Tiempo.hs, Person A) and the
-- event types (Agenda.hs, Person B). Each section says who wrote it:
--
--   PERSON A   4  completeTime
--              8  insert
--              11 scheduleRepeatedEvent
--              12 scheduleSharedEvent
--   PERSON B   10 allPossibleSchedules
--              9  scheduleEvent
--              13 createAgendaIO
--
-- Rules of the brief: no `error`, no `let ... in`.
-- =====================================================================
module Scheduling where

import Tiempo
import Agenda

-- =====================================================================
-- SHARED HELPERS (Person A writes them, both use them)
-- =====================================================================

-- | Adds an event at the end of an agenda (no checks).
addEvent :: Event -> Agenda -> Agenda
addEvent e (Agenda o es) = Agenda o (es ++ [e])

-- | Puts an event in a slot: its Date and Time descriptors are replaced
--   by the given ones (all the other descriptors are kept).
setSlot :: (Date, Time) -> Event -> Event
setSlot (d, t) (Event ds) = Event (filter notDateTime ds ++ [When d, Timing t])
  where
    notDateTime (When _)   = False
    notDateTime (Timing _) = False
    notDateTime _          = True

-- | The same event treated as punctual, used where the brief says "do
--   not consider repetitions".
asPunctual :: Event -> Event
asPunctual (Event ds) = Event (map punctual ds)
  where
    punctual (Repetitions _) = Repetitions Punctual
    punctual d               = d

-- | An event is fully specified when it has a valid date and a complete
--   and consistent time.
isFullySpecified :: Event -> Bool
isFullySpecified e = maybeTest (/= InvalidDate) (getDate e) && maybeTest isFullTime (getTime e)

-- | First element of a list, or a default value when it is empty.
firstOr :: a -> [a] -> a
firstOr d []    = d
firstOr _ (x:_) = x

-- =====================================================================
-- PERSON A — task 4: completeTime
-- =====================================================================

-- | Completes the timing of an event with fillTime: start + end gives
--   the duration, start + duration gives the end, end + duration gives
--   the start. An event with only a duration (or without time) is left
--   unchanged, because it is not scheduled yet.
completeTime :: Event -> Event
completeTime (Event ds) = Event (map fill ds)
  where
    fill (Timing t) = Timing (fillTime t)
    fill d          = d

-- =====================================================================
-- PERSON A — task 8: insert
-- =====================================================================

-- | Inserts a fully specified event (valid date and complete time) if it
--   does not overlap any other event of the agenda; if it overlaps, the
--   original agenda is returned (also if the very same event is already
--   there). The brief asks to "raise an error" when
--   the event is not fully specified, and `error` is prohibited, so the
--   error is returned as `Left message`.
insert :: Event -> Agenda -> Either String Agenda
insert e ag
  | not (isFullySpecified e) = Left "insert: the event needs a valid date and a complete time"
  | full `elem` getEvents ag = Right ag
  | conflicts full ag        = Right ag
  | otherwise                = Right (addEvent full ag)
  where
    full = completeTime e

-- =====================================================================
-- PERSON B — task 10: allPossibleSchedules
-- =====================================================================

-- | Slots between two dates where the event fits without overlapping
--   anything of the agenda. Repetitions are not considered.
freeSlots :: Event -> Agenda -> Date -> Date -> [(Date, Time)]
freeSlots e ag from to = filter fits (timeCandidates (getTime e))
  where
    timeCandidates Nothing  = []
    timeCandidates (Just t) = candidates t from to
    fits s = not (conflicts (asPunctual (setSlot s e)) ag)

-- | Task 10. One agenda for every slot between StartDate and EndDate
--   where the event can be placed, from earliest to latest. The event can
--   have a full time (only the date is chosen) or only a duration (date
--   and start are chosen, every 15 minutes). Repetitions are not
--   considered.
allPossibleSchedules :: Event -> Agenda -> Date -> Date -> [Agenda]
allPossibleSchedules e ag from to = [ addEvent (setSlot s e) ag | s <- freeSlots e ag from to ]

-- =====================================================================
-- PERSON B — task 9: scheduleEvent
-- =====================================================================

-- | Task 9. Inserts an event with no date as early as possible between
--   StartDate and EndDate. If there is no free slot, the original agenda
--   is returned. Repetitions are not considered. (Thanks to lazy
--   evaluation only the first possible schedule is computed.)
scheduleEvent :: Event -> Agenda -> Date -> Date -> Agenda
scheduleEvent e ag from to = firstOr ag (allPossibleSchedules e ag from to)

-- =====================================================================
-- PERSON A — task 11: scheduleRepeatedEvent
-- =====================================================================

-- | True when a placed repeated event is coherent: its last occurrence
--   is not before its first one.
validRepetition :: Event -> Bool
validRepetition e = check (getDate e) (repOrPunctual e)
  where
    check _ Punctual               = True
    check (Just d) (Daily l)       = d <= l
    check (Just d) (Weekly l)      = d <= l
    check (Just d) (WorkingDays l) = d <= l
    check Nothing _                = False

-- | Task 11. Schedules the event at the earliest possible time taking
--   its repetitions into account: the first instance must fall between
--   StartDate and EndDate, the following ones may fall outside. No
--   instance may overlap the agenda. If it cannot be scheduled the
--   original agenda is returned.
scheduleRepeatedEvent :: Event -> Agenda -> Date -> Date -> Agenda
scheduleRepeatedEvent e ag from to = firstOr ag [ addEvent p ag | p <- placed, ok p ]
  where
    placed = [ setSlot s e | s <- timeCandidates (getTime e) ]
    timeCandidates Nothing  = []
    timeCandidates (Just t) = candidates t from to
    ok p = validRepetition p && not (conflicts p ag)

-- =====================================================================
-- PERSON A — task 12: scheduleSharedEvent
-- =====================================================================

-- | The event as stored in the agenda of `owner`: the owner is put as the
--   first participant (the brief requires it), followed by the others.
forOwner :: Person -> Event -> Event
forOwner owner (Event ds) = Event (others ++ [Participants (owner : filter (/= owner) people)])
  where
    others = filter notParticipants ds
    people = concat [ ps | Participants ps <- ds ]
    notParticipants (Participants _) = False
    notParticipants _                = True

-- | Task 12. Schedules an event at the earliest time when it fits in all
--   the agendas at once (with its repetitions), and returns the new
--   agendas. If there is no common slot the original list is returned.
scheduleSharedEvent :: Event -> [Agenda] -> Date -> Date -> [Agenda]
scheduleSharedEvent e ags from to = firstOr ags [ map (addTo p) ags | p <- placed, fitsAll p ]
  where
    placed = [ setSlot s e | s <- timeCandidates (getTime e) ]
    timeCandidates Nothing  = []
    timeCandidates (Just t) = candidates t from to
    fitsAll p = validRepetition p && all (not . conflicts p) ags
    addTo p ag = addEvent (forOwner (getOwner ag) p) ag

-- =====================================================================
-- PERSON B — task 13: createAgendaIO
-- =====================================================================

-- | Number of a descriptor kind, to detect repeated descriptors.
kind :: Descriptor -> Int
kind (Description _)  = 1
kind (Type _)         = 2
kind (When _)         = 3
kind (Timing _)       = 4
kind (Participants _) = 5
kind (Repetitions _)  = 6

-- | True when a list has some element twice.
hasRepeated :: [Int] -> Bool
hasRepeated []     = False
hasRepeated (x:xs) = x `elem` xs || hasRepeated xs

-- | Joins several Time descriptors typed separately ("start: 10:00;
--   duration: 30") into one; the first value of each part wins.
mergeTimes :: [Time] -> Time
mergeTimes ts = Time (firstOf [ s | Time (Just s) _ _ <- ts ])
                     (firstOf [ e | Time _ (Just e) _ <- ts ])
                     (firstOf [ d | Time _ _ (Just d) <- ts ])
  where
    firstOf []    = Nothing
    firstOf (x:_) = Just x

-- | Checks that a time is one of the shapes the brief allows: only a
--   duration, or any two parts, or the three parts, and that it is
--   consistent (positive duration, end after start, inside one day).
validTime :: Time -> Bool
validTime (Time Nothing Nothing (Just d)) = d > 0 && d <= 24 * 60
validTime (Time (Just _) Nothing Nothing) = False
validTime (Time Nothing (Just _) Nothing) = False
validTime (Time Nothing Nothing Nothing)  = False
validTime t                               = isFullTime t

-- | Builds a valid event from the descriptors typed by the user, or says
--   what is wrong. Required: description, type and time. Participants:
--   the owner is always added as the first one. Repetitions: punctual if
--   not given; a repeated event needs a date not after its last date.
buildEvent :: Person -> [Descriptor] -> Either String Event
buildEvent owner ds
  | hasRepeated (map kind others)          = Left "A descriptor is repeated."
  | null [ () | Description _ <- others ]  = Left "The description is required (desc: ...)."
  | null [ () | Type _ <- others ]         = Left "The type is required (type: private | doctors | work)."
  | null times                             = Left "The time is required (start/end/duration or time: hh:mm-hh:mm)."
  | not (validTime time)                   = Left "Invalid time: give a duration, or two of start/end/duration, consistently."
  | not (validRepetition event)            = Left "A repeated event needs a date not after the last repetition date."
  | otherwise                              = Right event
  where
    times  = [ t | Timing t <- ds ]
    time   = fillTime (mergeTimes times)
    others = filter notTime ds
    notTime (Timing _) = False
    notTime _          = True
    withRep = if null [ () | Repetitions _ <- others ] then others ++ [Repetitions Punctual] else others
    event  = forOwner owner (Event (withRep ++ [Timing time]))

-- | Task 13. Creates an agenda from scratch: asks for the owner and then
--   for as many events as the user wants. Errors in the input are
--   explained and the event is asked again, so no invalid event is
--   created. Fully scheduled events are added with `insert`, so they are
--   rejected if they overlap; the others are added as not scheduled.
createAgendaIO :: IO Agenda
createAgendaIO = do
  putStrLn "Name of the owner of the agenda:"
  owner <- getLine
  if trim owner == ""
    then putStrLn "The name cannot be empty." >> createAgendaIO
    else askEvents (Agenda (trim owner) [])

-- | Asks for one event, adds it if it is valid, and asks whether to
--   continue.
askEvents :: Agenda -> IO Agenda
askEvents ag = do
  putStrLn ""
  putStrLn "New event. Descriptors separated by ';', for example:"
  putStrLn "  desc: Dentist; type: doctors; date: 3/3/2026; start: 9:00; duration: 30; with: Ana; repeat: punctual"
  txt <- getLine
  next (either Left (buildEvent (getOwner ag)) (parseDescriptors txt))
  where
    next (Left err) = putStrLn ("Error: " ++ err) >> askEvents ag
    next (Right e)  = added e (if isFullySpecified e then insert e ag else Right (addEvent e ag))
    added _ (Left err) = putStrLn ("Error: " ++ err) >> askEvents ag
    added e (Right newAg)
      | length (getEvents newAg) == length (getEvents ag) =
          putStrLn "The event overlaps another event and was not added." >> again ag
      | otherwise = putStrLn "Event added:" >> print e >> again newAg
    again a = do
      putStrLn "Add another event? (y/n)"
      answer <- getLine
      if lower (trim answer) == "y" then askEvents a else return a
