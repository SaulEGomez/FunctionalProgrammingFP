-- Checks for the whole project (Tiempo.hs, Agenda.hs, Scheduling.hs).
-- Run from the repository root:
--   runghc -i. tests/AgendaTests.hs
module Main where

import Tiempo
import Agenda
import Scheduling

-- | A date of 2026 built with A's mkDate (working-day flag computed).
day :: Int -> Month -> Date
day d m = mkDate d m 2026

-- | A time given by start and end.
period :: (Int, Int) -> (Int, Int) -> Time
period s e = fillTime (Time (Just s) (Just e) Nothing)

dentist, meeting, standup, gym, idea :: Event
dentist = Event [ Timing (Time (Just (9, 0)) Nothing (Just 30)), Type Doctors
                , Description "Dentist", When (day 3 March)
                , Participants ["Sauly"], Repetitions Punctual ]
meeting = Event [ Description "Project meeting", Type Work, When (day 3 March)
                , Timing (Time (Just (10, 0)) (Just (11, 0)) Nothing)
                , Participants ["Sauly", "Ana", "Luis"], Repetitions Punctual ]
standup = Event [ Description "Standup", Type Work, When (day 2 March)
                , Timing (Time (Just (9, 15)) Nothing (Just 15))
                , Participants ["Sauly", "Ana"], Repetitions (Weekly (day 30 March)) ]
gym     = Event [ Description "Gym", Type Private, Timing (Time Nothing Nothing (Just 60))
                , Participants ["Sauly"], Repetitions Punctual ]
idea    = Event [ Description "Call grandma", Type Private
                , Participants ["Sauly"], Repetitions Punctual ]

agenda :: Agenda
agenda = Agenda "Sauly" [gym, meeting, idea, dentist, standup]

-- | Prints PASS/FAIL for one named check.
test :: String -> Bool -> IO ()
test name ok = putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)

-- | Parses a query, using an empty list when it fails.
query :: String -> [Descriptor]
query s = either (const []) id (parseDescriptors s)

-- | True for a Left value.
isLeft :: Either a b -> Bool
isLeft (Left _) = True
isLeft _        = False

-- | Start of the last event of an agenda, after completing its time.
lastSlot :: Agenda -> (Maybe Date, Maybe Time)
lastSlot ag = (getDate (last (getEvents ag)), getTime (last (getEvents ag)))

main :: IO ()
main = do
  putStrLn "--- show dentist (stored out of order) ---"
  print dentist

  putStrLn "--- Person A: Tiempo ---"
  test "daysInMonth February is 28" (daysInMonth February == 28)
  test "dayOfWeek 3 March 2026 is Tuesday" (dayOfWeek (day 3 March) jan1 == Tuesday)
  test "dayOfWeek 31 December 2026 is Thursday" (dayOfWeek (day 31 December) jan1 == Thursday)
  test "isWorkingDate weekday" (isWorkingDate (day 3 March) holidays jan1)
  test "isWorkingDate Saturday" (not (isWorkingDate (day 7 March) holidays jan1))
  test "isWorkingDate holiday 6 January" (not (isWorkingDate (day 6 January) holidays jan1))
  test "mkDate 30 February is invalid" (mkDate 30 February 2026 == InvalidDate)
  test "nextDate 28 February" (nextDate (day 28 February) == day 1 March)
  test "nextDate 31 December" (nextDate (day 31 December) == mkDate 1 January 2027)
  test "dateRange length" (length (dateRange (day 1 March) (day 31 March)) == 31)
  test "fillTime start+end" (fillTime (Time (Just (9, 0)) (Just (9, 45)) Nothing) == Time (Just (9, 0)) (Just (9, 45)) (Just 45))
  test "fillTime end+duration" (fillTime (Time Nothing (Just (10, 0)) (Just 30)) == Time (Just (9, 30)) (Just (10, 0)) (Just 30))
  test "fillTime only duration unchanged" (fillTime (Time Nothing Nothing (Just 30)) == Time Nothing Nothing (Just 30))
  test "occurrences weekly" (occurrences (day 2 March) (Weekly (day 30 March)) == [ day d March | d <- [2, 9, 16, 23, 30] ])
  test "occurrences working days skip weekend"
    (occurrences (day 6 March) (WorkingDays (day 10 March)) == [ day d March | d <- [6, 9, 10] ])
  test "slotOverlap overlapping" (slotOverlap (day 3 March, period (9, 0) (10, 0)) (day 3 March, period (9, 30) (11, 0)))
  test "slotOverlap back-to-back" (not (slotOverlap (day 3 March, period (9, 0) (10, 0)) (day 3 March, period (10, 0) (11, 0))))
  test "candidates fixed start: one per day" (length (candidates (period (9, 0) (10, 0)) (day 1 March) (day 3 March)) == 3)
  test "candidates only duration: every 15 min" (length (candidates (Time Nothing Nothing (Just 60)) (day 1 March) (day 1 March)) == 93)

  putStrLn "--- Person B: Agenda ---"
  test "Eq ignores descriptor order"
    (Event [Type Work, Description "x"] == Event [Description "x", Type Work])
  test "getDesc" (getDesc meeting == Just "Project meeting")
  test "listAgenda order"
    (map getDesc (listAgenda agenda)
       == map Just ["Standup", "Dentist", "Project meeting", "Call grandma", "Gym"])
  test "search by type" (searchEvents [Type Work] agenda == [meeting, standup])
  test "search by participant subset" (searchEvents [Participants ["Ana"]] agenda == [meeting, standup])
  test "search by start time" (searchEvents (query "start: 9:15") agenda == [standup])
  test "search by computed end time" (searchEvents (query "end: 9:30") agenda == [dentist, standup])
  test "search weekly without end date" (searchEvents (query "repeat: weekly") agenda == [standup])
  test "search combined" (searchEvents (query "type: work; with: Luis") agenda == [meeting])
  test "delete by type" (getEvents (deleteEvents [Type Private] agenda) == [meeting, dentist, standup])
  test "delete with empty list keeps agenda" (deleteEvents [] agenda == agenda)
  test "parse date by month name" (parseDescriptors "date: 3/march/2026" == Right [When (day 3 March)])
  test "parse rejects 30/2/2026" (isLeft (parseDescriptors "date: 30/2/2026"))
  test "parse error unknown key" (isLeft (parseDescriptors "colour: red"))
  test "parse repeat until" (parseDescriptors "repeat: daily until 5/3/2026" == Right [Repetitions (Daily (day 5 March))])
  test "conflict with meeting" (conflicts (Event [When (day 3 March), Timing (period (10, 30) (11, 30))]) agenda)
  test "no conflict back-to-back" (not (conflicts (Event [When (day 3 March), Timing (period (9, 30) (10, 0))]) agenda))
  test "conflict with a later weekly standup" (conflicts (Event [When (day 16 March), Timing (period (9, 20) (9, 40))]) agenda)

  putStrLn "--- Person A: phase 2 ---"
  test "completeTime" (getTime (completeTime dentist) == Just (period (9, 0) (9, 30)))
  test "insert free slot"
    (either (const False) ((== 6) . length . getEvents)
       (insert (Event [Description "Lunch", When (day 3 March), Timing (period (13, 0) (14, 0))]) agenda))
  test "insert overlapping returns original"
    (insert (Event [Description "Clash", When (day 3 March), Timing (period (10, 15) (10, 45))]) agenda == Right agenda)
  test "insert not fully specified is an error" (isLeft (insert gym agenda))
  test "scheduleRepeatedEvent skips Monday standup and Tuesday dentist"
    (lastSlot (scheduleRepeatedEvent
                 (Event [Description "Weekly sync", Timing (period (9, 15) (9, 30)), Repetitions (Weekly (day 31 March))])
                 agenda (day 2 March) (day 10 March))
       == (Just (day 4 March), Just (period (9, 15) (9, 30))))
  test "scheduleRepeatedEvent impossible returns original"
    (scheduleRepeatedEvent (Event [Description "x", Timing (period (9, 0) (9, 30)), Repetitions (Daily (day 2 March))])
       agenda (day 3 March) (day 3 March) == agenda)
  test "scheduleSharedEvent finds a common slot and puts owners first"
    (map lastSlot (scheduleSharedEvent (Event [Description "Lunch", Timing (Time Nothing Nothing (Just 60)), Participants ["Ana", "Sauly"]])
                    [agenda, Agenda "Ana" [Event [When (day 1 March), Timing (period (0, 0) (12, 0))]]] (day 1 March) (day 1 March))
       == replicate 2 (Just (day 1 March), Just (period (12, 0) (13, 0)))
     && map (getParticipants . last . getEvents)
          (scheduleSharedEvent (Event [Description "Lunch", Timing (Time Nothing Nothing (Just 60)), Participants ["Ana", "Sauly"]])
             [agenda, Agenda "Ana" []] (day 1 March) (day 1 March))
          == [Just ["Sauly", "Ana"], Just ["Ana", "Sauly"]])

  putStrLn "--- Person B: phase 2 ---"
  test "scheduleEvent earliest free start"
    (lastSlot (scheduleEvent (Event [Description "Call", Timing (Time Nothing Nothing (Just 60))])
                 (Agenda "S" [Event [When (day 3 March), Timing (period (0, 0) (9, 0))]]) (day 3 March) (day 3 March))
       == (Just (day 3 March), Just (period (9, 0) (10, 0))))
  test "scheduleEvent impossible returns original"
    (scheduleEvent (Event [Description "x", Timing (period (10, 0) (11, 0))]) agenda (day 3 March) (day 3 March) == agenda)
  test "allPossibleSchedules counts free days"
    (length (allPossibleSchedules (Event [Description "x", Timing (period (10, 0) (11, 0))]) agenda (day 1 March) (day 5 March)) == 4)
  test "buildEvent puts owner first and defaults to punctual"
    (either (const False) (\e -> getParticipants e == Just ["Sauly", "Ana"] && getRep e == Just Punctual)
       (buildEvent "Sauly" (query "desc: x; type: work; start: 9:00; duration: 30; with: Ana")))
  test "buildEvent merges start and duration"
    (either (const False) (\e -> getTime e == Just (period (9, 0) (9, 30)))
       (buildEvent "S" (query "desc: x; type: work; start: 9:00; duration: 30")))
  test "buildEvent rejects missing type" (isLeft (buildEvent "S" (query "desc: x; duration: 30")))
  test "buildEvent rejects repeated descriptor" (isLeft (buildEvent "S" (query "desc: x; desc: y; type: work; duration: 30")))
  test "buildEvent rejects inconsistent time" (isLeft (buildEvent "S" (query "desc: x; type: work; time: 10:00-11:00; duration: 30")))
  test "buildEvent rejects end before start" (isLeft (buildEvent "S" (query "desc: x; type: work; time: 11:00-10:00")))
