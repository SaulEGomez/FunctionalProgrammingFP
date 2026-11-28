-- Quick checks for Agenda.hs (Person B, phase 1).
-- Run from the repository root:
--   runghc -istubs -i. tests/AgendaTests.hs        (with A's stub)
--   runghc -i. tests/AgendaTests.hs                (once Tiempo.hs exists)
module Main where

import Agenda
import Tiempo

-- | A date with the working-day flag set to True (enough for tests).
day :: Int -> Month -> Date
day d m = Date (d, m, 2026) True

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
check :: String -> Bool -> IO ()
check name ok = putStrLn ((if ok then "PASS  " else "FAIL  ") ++ name)

-- | Parses a query, using an empty list when it fails.
q :: String -> [Descriptor]
q s = either (const []) id (parseDescriptors s)

main :: IO ()
main = do
  putStrLn "--- show dentist (stored out of order) ---"
  print dentist
  putStrLn "--- show gym (missing date) ---"
  print gym
  putStrLn "--- checks ---"
  check "Eq ignores descriptor order"
    (Event [Type Work, Description "x"] == Event [Description "x", Type Work])
  check "Eq different events" (dentist /= meeting)
  check "getDesc" (getDesc meeting == Just "Project meeting")
  check "getDate missing" (getDate gym == Nothing)
  check "listAgenda order"
    (map getDesc (listAgenda agenda)
       == map Just ["Standup", "Dentist", "Project meeting", "Call grandma", "Gym"])
  check "search by type" (searchEvents [Type Work] agenda == [meeting, standup])
  check "search by participant subset"
    (searchEvents [Participants ["Ana"]] agenda == [meeting, standup])
  check "search by start time (via completed time)"
    (searchEvents (q "start: 9:15") agenda == [standup])
  check "search by end time computed from duration"
    (searchEvents (q "end: 9:30") agenda == [dentist, standup])
  check "search weekly without end date" (searchEvents (q "repeat: weekly") agenda == [standup])
  check "search combined" (searchEvents (q "type: work; with: Luis") agenda == [meeting])
  check "search empty query returns all" (length (searchEvents [] agenda) == 5)
  check "delete by type"
    (getEvents (deleteEvents [Type Private] agenda) == [meeting, dentist, standup])
  check "delete with empty list keeps agenda" (deleteEvents [] agenda == agenda)
  check "parse date by month name" (parseDescriptors "date: 3/march/2026" == Right [When (day 3 March)])
  check "parse time interval"
    (parseDescriptors "time: 10:00-11:00" == Right [Timing (Time (Just (10, 0)) (Just (11, 0)) Nothing)])
  check "parse error unknown key" (isLeft (parseDescriptors "colour: red"))
  check "parse error bad hour" (isLeft (parseDescriptors "start: 25:00"))
  check "parse repeat until"
    (parseDescriptors "repeat: daily until 5/3/2026" == Right [Repetitions (Daily (day 5 March))])
  check "conflict: overlaps meeting"
    (conflicts (Event [When (day 3 March), Timing (Time (Just (10, 30)) Nothing (Just 60))]) agenda)
  check "no conflict: back-to-back with dentist"
    (not (conflicts (Event [When (day 3 March), Timing (Time (Just (9, 30)) (Just (10, 0)) Nothing)]) agenda))
  check "no conflict with itself" (not (conflicts meeting agenda))
  check "unscheduled never conflicts" (not (conflicts gym agenda))
  where
    isLeft (Left _) = True
    isLeft _ = False
