module Task where
import Data.Time ( formatTime, defaultTimeLocale, parseTimeM, Day )
import Data.Char ( toLower )

data Task = Task
    {
        title :: Title
    ,   priority :: Priority
    ,   dueDate :: Maybe Day
    ,   status :: Status
    } deriving(Show, Eq)

type Title = String
type TodoName = String
type Index = Int

data Priority = High | Medium | Low deriving(Show, Eq)

data Status = Complete | Incomplete deriving(Show, Eq)

parsePriority :: String -> Priority
parsePriority str = 
    case map toLower str of
        "high" -> High
        "medium" -> Medium
        "low" -> Low
        _ -> Medium

parseStatus :: String -> Status
parseStatus s = 
    case map toLower s of
        "complete" -> Complete
        "incomplete" -> Incomplete
        _ -> Incomplete

parseDueDate :: String -> Maybe Day
parseDueDate = parseTimeM True defaultTimeLocale "%d/%m/%Y"

parsePriorityInput :: String -> Either String Priority
parsePriorityInput str = 
    case map toLower str of
        "high" -> Right High
        "medium" -> Right Medium
        "low" -> Right Low
        _ -> Left ("Invalid priority \"" ++ str ++ "\". Use high, medium or low.")

parseDueDateInput :: String -> Either String (Maybe Day)
parseDueDateInput str =
    case str of
        "-" -> Right Nothing
        _ -> 
            case parseDueDate str of
                Nothing -> Left ("Invalid date \"" ++ str ++ "\". Use dd/mm/yyyy.")
                Just day -> Right (Just day)