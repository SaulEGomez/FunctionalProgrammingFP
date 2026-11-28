-- =====================================================================
-- Agenda.hs  (Person B)
-- ---------------------------------------------------------------------
-- Events, descriptors and agendas, and the functions that work on them:
--   2  Show of events (descriptors in the order of the brief)
--   5  listAgenda
--   6  searchEvents
--   7  deleteEvents
--   14 searchEventsIO
-- plus the accessors, `matches`, a text parser for descriptors and
-- `conflicts`, which Person A uses in tasks 8 and 12.
--
-- Constraints of the brief respected here: no `error`, no `let ... in`.
-- All instances are written by hand (no `deriving`).
--
-- Date, Time and Repetition come from Person A's Tiempo.hs. Until the
-- real file exists, compile with the stub:   ghci -istubs Agenda.hs
-- =====================================================================
module Agenda where

import Tiempo

-- =====================================================================
-- 1. TYPES
-- =====================================================================

-- | The three possible kinds of event.
data EventType = Private | Doctors | Work

-- | A participant is identified by their name.
type Person = String

-- | One piece of information about an event. An event is a list of
--   these, in any order, without repeating a constructor.
data Descriptor = Description String     -- ^ text describing the event (*)
                | Type EventType          -- ^ private / doctors / work (*)
                | When Date               -- ^ date of the (first) occurrence
                | Timing Time             -- ^ start, end and/or duration (*)
                | Participants [Person]   -- ^ owner first, then guests (*)
                | Repetitions Repetition  -- ^ punctual / daily / weekly / working day (*)

-- | An event is a list of descriptors. `newtype` because it only wraps
--   the list, but lets us give events their own Eq and Show.
newtype Event = Event [Descriptor]

-- | An agenda has the name of its owner and the list of their events.
data Agenda = Agenda Person [Event]

-- =====================================================================
-- 2. HAND-WRITTEN INSTANCES (task 2)
-- =====================================================================

instance Eq EventType where
  Private == Private = True
  Doctors == Doctors = True
  Work    == Work    = True
  _       == _       = False

instance Show EventType where
  show Private = "private"
  show Doctors = "doctors"
  show Work    = "work"

-- | Two descriptors are equal when they have the same constructor and the
--   same contents.
instance Eq Descriptor where
  Description a  == Description b  = a == b
  Type a         == Type b         = a == b
  When a         == When b         = a == b
  Timing a       == Timing b       = a == b
  Participants a == Participants b = a == b
  Repetitions a  == Repetitions b  = sameRepetition a b
  _              == _              = False

instance Show Descriptor where
  show (Description s)  = "Description:  " ++ s
  show (Type t)         = "Type:         " ++ show t
  show (When d)         = "Date:         " ++ show d
  show (Timing t)       = "Time:         " ++ show t
  show (Participants p) = "Participants: " ++ joinWith ", " p
  show (Repetitions r)  = "Repetitions:  " ++ show r

-- | Two events are equal when they have the same descriptors, whatever
--   the order. Descriptors cannot repeat, so same length plus "every
--   descriptor of one is in the other" is enough.
instance Eq Event where
  Event ds1 == Event ds2 = length ds1 == length ds2 && all (`elem` ds2) ds1

-- | Pretty printing of an event: one line per descriptor, always in the
--   order of the brief (Description, Type, Date, Time, Participants,
--   Repetitions), whatever order they were stored in. Missing
--   descriptors are shown as "-". The time is shown completed (fillTime).
instance Show Event where
  show e = unlinesNoTrail
    [ line "Description:  " (getDesc e)
    , line "Type:         " (fmapShow (getType e))
    , line "Date:         " (fmapShow (getDate e))
    , line "Time:         " (fmapShow (completed (getTime e)))
    , line "Participants: " (fmapJoin (getParticipants e))
    , line "Repetitions:  " (fmapShow (getRep e))
    ]
    where
      line label Nothing  = label ++ "-"
      line label (Just s) = label ++ s
      fmapShow Nothing  = Nothing
      fmapShow (Just x) = Just (show x)
      completed Nothing  = Nothing
      completed (Just t) = Just (fillTime t)
      fmapJoin Nothing  = Nothing
      fmapJoin (Just ps) = Just (joinWith ", " ps)

instance Eq Agenda where
  Agenda o1 es1 == Agenda o2 es2 = o1 == o2 && es1 == es2

-- | An agenda is shown with its owner and its events, separated by blank
--   lines, in the order of listAgenda.
instance Show Agenda where
  show (Agenda o es) = "Agenda of " ++ o ++ " (" ++ show (length es) ++ " events)"
                       ++ concatMap (\e -> "\n\n" ++ show e) (listAgenda (Agenda o es))

-- | Repetitions are equal when they have the same frequency and the same
--   last date. (Uses A's constructors.)
sameRepetition :: Repetition -> Repetition -> Bool
sameRepetition Punctual       Punctual       = True
sameRepetition (Daily a)      (Daily b)      = a == b
sameRepetition (Weekly a)     (Weekly b)     = a == b
sameRepetition (WorkingDay a) (WorkingDay b) = a == b
sameRepetition _              _              = False

-- =====================================================================
-- 3. ACCESSORS
-- =====================================================================
-- Every descriptor can be missing, so all accessors return a Maybe.
-- Person A uses these in phase 2; if A needs another one, B adds it.

-- | Description of the event.
getDesc :: Event -> Maybe String
getDesc (Event ds) = firstJust [ s | Description s <- ds ]

-- | Type of the event.
getType :: Event -> Maybe EventType
getType (Event ds) = firstJust [ t | Type t <- ds ]

-- | Date of the event (first occurrence if it repeats).
getDate :: Event -> Maybe Date
getDate (Event ds) = firstJust [ d | When d <- ds ]

-- | Timing of the event, as stored (not completed).
getTime :: Event -> Maybe Time
getTime (Event ds) = firstJust [ t | Timing t <- ds ]

-- | Participants of the event.
getParticipants :: Event -> Maybe [Person]
getParticipants (Event ds) = firstJust [ p | Participants p <- ds ]

-- | Repetition of the event.
getRep :: Event -> Maybe Repetition
getRep (Event ds) = firstJust [ r | Repetitions r <- ds ]

-- | Repetition of the event, `Punctual` when it is not given.
repOrPunctual :: Event -> Repetition
repOrPunctual e = fromMaybe Punctual (getRep e)

-- | Events of an agenda.
getEvents :: Agenda -> [Event]
getEvents (Agenda _ es) = es

-- | Owner of an agenda.
getOwner :: Agenda -> Person
getOwner (Agenda o _) = o

-- =====================================================================
-- 4. SEARCHING AND DELETING (tasks 6 and 7)
-- =====================================================================

-- | `matches q e` says whether event `e` satisfies the query descriptor
--   `q`. A query can be partial:
--     * Time: only the components given in the query are compared, and
--       the event's time is completed first, so "start 10:00" finds an
--       event stored as start 10:00 + duration 60.
--     * Participants: every person in the query must take part (the event
--       may have more people).
--     * Repetitions: if the query's last date is InvalidDate only the
--       frequency is compared ("weekly" finds every weekly event).
--     * Description, Type, Date: must be equal.
matches :: Descriptor -> Event -> Bool
matches (Description s)  e = getDesc e == Just s
matches (Type t)         e = getType e == Just t
matches (When d)         e = getDate e == Just d
matches (Timing q)       e = maybeTest (timeMatches q . fillTime) (getTime e)
matches (Participants q) e = maybeTest (\ps -> all (`elem` ps) q) (getParticipants e)
matches (Repetitions q)  e = repMatches q (repOrPunctual e)

-- | An event matches a list of descriptors when it matches all of them.
matchesAll :: [Descriptor] -> Event -> Bool
matchesAll qs e = all (`matches` e) qs

-- | Each component present in the query time must be equal in the event
--   time. (Uses A's Time constructor.)
timeMatches :: Time -> Time -> Bool
timeMatches (Time qs qe qd) (Time s e d) = comp qs s && comp qe e && comp qd d
  where
    comp Nothing  _ = True
    comp (Just x) y = Just x == y

-- | Frequency match; the last date only counts when the query gives one.
--   (Uses A's Repetition constructors.)
repMatches :: Repetition -> Repetition -> Bool
repMatches Punctual       Punctual       = True
repMatches (Daily q)      (Daily d)      = anyDate q d
repMatches (Weekly q)     (Weekly d)     = anyDate q d
repMatches (WorkingDay q) (WorkingDay d) = anyDate q d
repMatches _              _              = False

-- | InvalidDate in a query means "any date".
anyDate :: Date -> Date -> Bool
anyDate q d = q == InvalidDate || q == d

-- | Task 6. All the events of the agenda that have every descriptor of
--   the list. An empty list returns every event.
searchEvents :: [Descriptor] -> Agenda -> [Event]
searchEvents qs (Agenda _ es) = filter (matchesAll qs) es

-- | Task 7. The agenda without the events that have every descriptor of
--   the list. An empty list deletes nothing (it would otherwise match,
--   and delete, every event).
deleteEvents :: [Descriptor] -> Agenda -> Agenda
deleteEvents [] ag = ag
deleteEvents qs (Agenda o es) = Agenda o (filter (not . matchesAll qs) es)

-- =====================================================================
-- 5. LISTING (task 5)
-- =====================================================================

-- | An event is scheduled when it has a valid date and, once its time is
--   completed, a start time.
isScheduled :: Event -> Bool
isScheduled e = maybeTest (/= InvalidDate) (getDate e) && startOf e /= Nothing

-- | Start (hours, minutes) of an event after completing its time.
--   (Uses A's Time constructor.)
startOf :: Event -> Maybe (Int, Int)
startOf e = maybeBind (getTime e) (\t -> startT (fillTime t))
  where
    startT (Time s _ _) = s

-- | `before a b` is True when scheduled event `a` goes before `b`: first
--   by date, then by start time.
before :: Event -> Event -> Bool
before a b = (getDate a, startOf a) <= (getDate b, startOf b)

-- | `byName a b` compares unscheduled events by their description
--   (events without a description go first, as "").
byName :: Event -> Event -> Bool
byName a b = fromMaybe "" (getDesc a) <= fromMaybe "" (getDesc b)

-- | Task 5. Events sorted from earliest date and time to latest; the
--   events that are not scheduled go at the end, in alphabetical order of
--   their description.
listAgenda :: Agenda -> [Event]
listAgenda (Agenda _ es) = sortWith before (filter isScheduled es)
                        ++ sortWith byName (filter (not . isScheduled) es)

-- | Merge sort with a "goes before or equal" function. Stable.
sortWith :: (a -> a -> Bool) -> [a] -> [a]
sortWith _ []  = []
sortWith _ [x] = [x]
sortWith le xs = merge (sortWith le l) (sortWith le r)
  where
    (l, r) = splitAt (length xs `div` 2) xs
    merge [] ys = ys
    merge xs' [] = xs'
    merge (x:xs') (y:ys)
      | le x y    = x : merge xs' (y:ys)
      | otherwise = y : merge (x:xs') ys

-- =====================================================================
-- 6. CONFLICTS (used by Person A in tasks 8 and 12)
-- =====================================================================

-- | All the (date, time) slots in which an event takes place, taking its
--   repetitions into account. Unscheduled events have no slots.
slots :: Event -> [(Date, Time)]
slots e = slotsOf (getDate e) (getTime e)
  where
    slotsOf (Just d) (Just t)
      | d /= InvalidDate = [ (o, fillTime t) | o <- occurrences d (repOrPunctual e) ]
    slotsOf _ _ = []

-- | `conflicts e ag` is True when some occurrence of `e` overlaps some
--   occurrence of another event of the agenda. An identical event already
--   in the agenda is not counted as a conflict with itself. Events that
--   are not scheduled never conflict.
conflicts :: Event -> Agenda -> Bool
conflicts e (Agenda _ es) = any clash (filter (/= e) es)
  where
    mine = slots e
    clash other = any (\s -> any (slotOverlap s) (slots other)) mine

-- =====================================================================
-- 7. PARSING DESCRIPTORS FROM TEXT
-- =====================================================================
-- A query is a list of "key: value" separated by ';', for example
--     type: work; with: Ana, Luis; start: 10:00
-- Keys (case-insensitive):
--     desc | description      any text
--     type                    private | doctors | work
--     date                    d/m/y, month as number or name: 3/12/2026, 3/december/2026
--     start | end             hh:mm
--     duration                minutes
--     time                    hh:mm-hh:mm
--     with | participants     names separated by ','
--     repeat | repetitions    punctual | daily | weekly | workingday  [until d/m/y]

-- | Parses a whole query. Returns the first error found, or the list of
--   descriptors. An empty text gives an empty list.
parseDescriptors :: String -> Either String [Descriptor]
parseDescriptors txt = collect (map parseDescriptor (filter (/= "") (map trim (splitOn ';' txt))))
  where
    collect [] = Right []
    collect (Left err : _) = Left err
    collect (Right d : rest) = eitherMap (d :) (collect rest)

-- | Parses a single "key: value" descriptor.
parseDescriptor :: String -> Either String Descriptor
parseDescriptor txt = withKey (break (== ':') txt)
  where
    withKey (_, "") = Left ("Missing ':' in \"" ++ txt ++ "\"")
    withKey (k, _ : v) = byKey (lower (trim k)) (trim v)

    byKey k v
      | k == "desc" || k == "description" = nonEmpty v (Description v)
      | k == "type"                       = orFail ("Unknown type: " ++ v) Type (parseType v)
      | k == "date"                       = orFail ("Bad date: " ++ v) When (parseDate v)
      | k == "start"    = orFail ("Bad hour: " ++ v) (\hm -> Timing (Time (Just hm) Nothing Nothing)) (parseHM v)
      | k == "end"      = orFail ("Bad hour: " ++ v) (\hm -> Timing (Time Nothing (Just hm) Nothing)) (parseHM v)
      | k == "duration" = orFail ("Bad duration: " ++ v) (\n -> Timing (Time Nothing Nothing (Just n))) (parseNat v)
      | k == "time"     = orFail ("Bad time (use hh:mm-hh:mm): " ++ v) Timing (parseInterval v)
      | k == "with" || k == "participants" =
          nonEmpty v (Participants (filter (/= "") (map trim (splitOn ',' v))))
      | k == "repeat" || k == "repetitions" =
          orFail ("Bad repetition: " ++ v) Repetitions (parseRep (words (lower v)))
      | otherwise = Left ("Unknown descriptor: " ++ k)

    nonEmpty v d = if v == "" then Left ("Empty value in \"" ++ txt ++ "\"") else Right d

    -- Builds the descriptor from a parsed value, or fails with a message.
    orFail err _ Nothing  = Left err
    orFail _   f (Just x) = Right (f x)

-- | private | doctors | work
parseType :: String -> Maybe EventType
parseType s
  | l == "private" = Just Private
  | l == "doctors" || l == "doctor" = Just Doctors
  | l == "work"    = Just Work
  | otherwise      = Nothing
  where
    l = lower s

-- | "d/m/y". The working-day flag is computed with A's isWorkingDate.
--   (Uses A's Date constructor.)
parseDate :: String -> Maybe Date
parseDate s = build (map trim (splitOn '/' s))
  where
    build [d, m, y] = maybeBind (parseNat d) (\dd ->
                      maybeBind (parseMonth m) (\mm ->
                      maybeBind (parseNat y) (\yy ->
                      if dd >= 1 && dd <= 31
                        then Just (withFlag (Date (dd, mm, yy) False))
                        else Nothing)))
    build _ = Nothing
    withFlag (Date dmy _) = Date dmy (isWorkingDate (Date dmy False) holidays jan1)
    withFlag InvalidDate  = InvalidDate

-- | Month by number (1..12) or by name (english, case-insensitive).
parseMonth :: String -> Maybe Month
parseMonth s = maybeOr (maybeBind (parseNat s) byNum) (lookup (lower s) names)
  where
    byNum n = if n >= 1 && n <= 12 then Just (snd (names !! (n - 1))) else Nothing
    names = [ ("january", January), ("february", February), ("march", March)
            , ("april", April), ("may", May), ("june", June), ("july", July)
            , ("august", August), ("september", September), ("october", October)
            , ("november", November), ("december", December) ]

-- | "hh:mm" with 0 <= hh < 24 and 0 <= mm < 60.
parseHM :: String -> Maybe (Int, Int)
parseHM s = check (splitOn ':' (trim s))
  where
    check [h, m] = maybeBind (parseNat h) (\hh ->
                   maybeBind (parseNat m) (\mm ->
                   if hh < 24 && mm < 60 then Just (hh, mm) else Nothing))
    check _ = Nothing

-- | "hh:mm-hh:mm": start and end. (Uses A's Time constructor.)
parseInterval :: String -> Maybe Time
parseInterval s = check (splitOn '-' s)
  where
    check [a, b] = maybeBind (parseHM a) (\s1 ->
                   maybeBind (parseHM b) (\e1 -> Just (Time (Just s1) (Just e1) Nothing)))
    check _ = Nothing

-- | Repetition words: "punctual", "daily", "weekly", "workingday" /
--   "working day", optionally followed by "until d/m/y". Without "until"
--   the last date is InvalidDate, which `matches` reads as "any".
--   (Uses A's Repetition constructors.)
parseRep :: [String] -> Maybe Repetition
parseRep ["punctual"]            = Just Punctual
parseRep ("working" : "day" : r) = withEnd WorkingDay r
parseRep ("workingday" : r)      = withEnd WorkingDay r
parseRep ("daily" : r)           = withEnd Daily r
parseRep ("weekly" : r)          = withEnd Weekly r
parseRep _                       = Nothing

-- | Reads the optional "until d/m/y" part of a repetition.
withEnd :: (Date -> Repetition) -> [String] -> Maybe Repetition
withEnd c []           = Just (c InvalidDate)
withEnd c ["until", d] = maybeBind (parseDate d) (Just . c)
withEnd _ _            = Nothing

-- =====================================================================
-- 8. SEARCH FROM THE CONSOLE (task 14)
-- =====================================================================

-- | Task 14. Asks the user for a list of descriptors, and prints the
--   matching events. If the text cannot be parsed it explains why and
--   asks again. An empty line shows every event.
searchEventsIO :: Agenda -> IO ()
searchEventsIO ag = do
  putStrLn "Enter descriptors separated by ';' (e.g. type: work; with: Ana; start: 10:00)"
  putStrLn "Keys: desc, type, date, start, end, duration, time, with, repeat"
  putStr "> "
  txt <- getLine
  answer (parseDescriptors txt)
  where
    answer (Left err) = do
      putStrLn ("Error: " ++ err)
      searchEventsIO ag
    answer (Right qs) = printEvents (listAgenda (Agenda (getOwner ag) (searchEvents qs ag)))

-- | Prints a list of events separated by blank lines.
printEvents :: [Event] -> IO ()
printEvents [] = putStrLn "No events found."
printEvents es = do
  putStrLn (show (length es) ++ " event(s) found:")
  mapM_ (\e -> putStrLn "" >> print e) es

-- =====================================================================
-- 9. SMALL HELPERS (generic, not about time)
-- =====================================================================

-- | First element of a list, if any.
firstJust :: [a] -> Maybe a
firstJust []    = Nothing
firstJust (x:_) = Just x

-- | Value inside a Maybe, or a default.
fromMaybe :: a -> Maybe a -> a
fromMaybe d Nothing  = d
fromMaybe _ (Just x) = x

-- | False for Nothing, otherwise the test on the value.
maybeTest :: (a -> Bool) -> Maybe a -> Bool
maybeTest _ Nothing  = False
maybeTest p (Just x) = p x

-- | Chains computations that may fail.
maybeBind :: Maybe a -> (a -> Maybe b) -> Maybe b
maybeBind Nothing  _ = Nothing
maybeBind (Just x) f = f x

-- | First Just of two.
maybeOr :: Maybe a -> Maybe a -> Maybe a
maybeOr (Just x) _ = Just x
maybeOr Nothing  y = y

-- | Applies a function to a Right value.
eitherMap :: (a -> b) -> Either String a -> Either String b
eitherMap _ (Left e)  = Left e
eitherMap f (Right x) = Right (f x)

-- | Splits a string at every occurrence of a character.
splitOn :: Char -> String -> [String]
splitOn c s = go (break (== c) s)
  where
    go (a, [])     = [a]
    go (a, _ : r)  = a : splitOn c r

-- | Removes spaces at both ends.
trim :: String -> String
trim = reverse . dropWhile (== ' ') . reverse . dropWhile (== ' ')

-- | Lower-case version of a string (ASCII letters only).
lower :: String -> String
lower = map low
  where
    low ch = if ch >= 'A' && ch <= 'Z' then toEnum (fromEnum ch + 32) else ch

-- | Natural number from a string of digits.
parseNat :: String -> Maybe Int
parseNat "" = Nothing
parseNat s
  | all (`elem` "0123456789") s = Just (foldl (\acc ch -> acc * 10 + fromEnum ch - fromEnum '0') 0 s)
  | otherwise = Nothing

-- | Joins strings with a separator.
joinWith :: String -> [String] -> String
joinWith _ []     = ""
joinWith _ [x]    = x
joinWith sep (x:xs) = x ++ sep ++ joinWith sep xs

-- | Like `unlines` but without the final newline.
unlinesNoTrail :: [String] -> String
unlinesNoTrail = joinWith "\n"
