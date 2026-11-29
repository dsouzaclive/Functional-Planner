module Command where

import Data.Either (Either(Right))
import Data.Time
import Data.List
import Data.Char
import Control.Monad ( when )
import System.IO
import Text.Read (readMaybe)

import File
import Task
import Style

data Mode = Home | InTodo String

data Command = 
    -- home mode
        ShowTodo
    |   NewTodo TodoName
    |   DuplicateTodo TodoName TodoName
    |   RenameTodo TodoName TodoName
    |   RemoveTodo TodoName
    |   Use TodoName
    -- intodo mode
    |   ShowTasks
    |   ShowTaskByTaskId Index
    |   ShowTasksByStatus Status
    |   ShowTasksByPriority Priority
    |   NewTask Task
    |   AlterTaskSetTitle Index Title
    |   AlterTaskSetPriority Index Priority
    |   AlterTaskSetDueDate Index (Maybe Day)
    |   RemoveTask Index
    |   RemoveCompletedTasks
    |   MarkTask Status Index
    -- | Alter Task
    -- both modes
    |   Back
    |   Quit
    |   Help
    |   Version
    deriving(Show, Eq)

-- =========================================================================================================
-- auxilliary functions 
-- =========================================================================================================
tokenize :: String -> [String]
tokenize = go [] [] False
    where
        go tokens current _ [] =
            reverse (if null current then tokens else reverse current : tokens)

        go tokens current quoted (x:xs)
            | x == '"' =
                go tokens current (not quoted) xs

            | isSpace x && not quoted =
                if null current
                    then go tokens [] False xs
                    else go (reverse current : tokens) [] False xs

            | otherwise =
                go tokens (x:current) quoted xs

readIndex :: String -> Either String Index
readIndex str = 
    case readMaybe str of
        Nothing -> Left ("\"" ++ str ++ "\" is not a valid task ID.")
        Just index -> Right index

-- =========================================================================================================
-- parsing user entered commands to pre-defined commands
-- =========================================================================================================
parseCommand :: [String] -> Either String Command
parseCommand = parseFullCommand . aliasCommand

parseFullCommand :: [String] -> Either String Command
-- home mode commands
parseFullCommand ["show", "todoLists"]                                  = Right ShowTodo
parseFullCommand ["new", "todoList", name]                              = Right (NewTodo name)
parseFullCommand ["use", name]                                          = Right (Use name)
parseFullCommand ["remove", "todoList", name]                           = Right (RemoveTodo name)
parseFullCommand ["duplicate", "todoList", name1, name2]                = Right (DuplicateTodo name1 name2)
parseFullCommand ["rename", "todoList", oldName, newName]               = Right (RenameTodo oldName newName)
-- intodo mode commands
parseFullCommand ["show", "tasks"]                                      = Right ShowTasks
parseFullCommand ["show", "task", index]                                = (ShowTaskByTaskId <$> readIndex index)
parseFullCommand ["show", "tasks", "complete"]                          = Right (ShowTasksByStatus Complete)
parseFullCommand ["show", "tasks", "incomplete"]                        = Right (ShowTasksByStatus Incomplete)
parseFullCommand ["show", "tasks", "high"]                              = Right (ShowTasksByPriority High)
parseFullCommand ["show", "tasks", "medium"]                            = Right (ShowTasksByPriority Medium)
parseFullCommand ["show", "tasks", "low"]                               = Right (ShowTasksByPriority Low)
parseFullCommand ["new", "task", title]                                 = Right (NewTask (Task title Low Nothing Incomplete))
parseFullCommand ["new", "task", title, priority]                       = (NewTask <$> (Task title <$> parsePriorityInput priority <*> pure Nothing <*> pure Incomplete))
parseFullCommand ["new", "task", title, priority, dueDate]              = (NewTask <$> (Task title <$> parsePriorityInput priority <*> parseDueDateInput dueDate <*> pure Incomplete))
parseFullCommand ["alter", "task", index, "set", "title", title]        = (AlterTaskSetTitle <$> readIndex index <*> pure title)
parseFullCommand ["alter", "task", index, "set", "priority", priority]  = (AlterTaskSetPriority <$> readIndex index <*> parsePriorityInput priority)
parseFullCommand ["alter", "task", index, "set", "duedate", dueDate]    = (AlterTaskSetDueDate <$> readIndex index <*> parseDueDateInput dueDate)
parseFullCommand ["remove", "task", "complete"]                         = Right RemoveCompletedTasks
parseFullCommand ["remove", "task", index]                              = (RemoveTask <$> readIndex index)
parseFullCommand ["mark", "complete", index]                            = (MarkTask Complete <$> readIndex index)
parseFullCommand ["mark", "incomplete", index]                          = (MarkTask Incomplete <$> readIndex index)
-- both mode commands
parseFullCommand ["back"]                                               = Right Back
parseFullCommand ["quit"]                                               = Right Quit
parseFullCommand ["help"]                                               = Right Help
parseFullCommand ["version"]                                            = Right Version
parseFullCommand []                                                     = Left ("Empty command. Try \"help\" or \"h\".")
parseFullCommand cmd                                                    = Left ("Unknown command: " ++ (unwords cmd) ++ ". Try \"help\" or \"h\".")

aliasCommand :: [String] -> [String]
-- home mode short commands
aliasCommand ["sh", "l"]                               = ["show", "todoLists"] 
aliasCommand ["new", "l", name]                        = ["new", "todoList", name]
aliasCommand ["rm", "l", name]                         = ["remove", "todoList", name]
aliasCommand ["dup", "l", name1, name2]                = ["duplicate", "todoList", name1, name2]
aliasCommand ["rn", "l", oldName, newName]             = ["rename", "todoList", oldName, newName]
-- intodo mode short commands
aliasCommand ["sh", "t"]                                = ["show", "tasks"]
aliasCommand ["sh", "t", index]                         = ["show", "task", index]
aliasCommand ["sh", "tc"]                               = ["show", "tasks", "complete"]
aliasCommand ["sh", "ti"]                               = ["show", "tasks", "incomplete"]
aliasCommand ["sh", "th"]                               = ["show", "tasks", "high"]
aliasCommand ["sh", "tm"]                               = ["show", "tasks", "medium"]
aliasCommand ["sh", "tl"]                               = ["show", "tasks", "low"]
aliasCommand ["new", "t", title]                        = ["new", "task", title] 
aliasCommand ["new", "t", title, priority]              = ["new", "task", title, priority]
aliasCommand ["new", "t", title, priority, dueDate]     = ["new", "task", title, priority, dueDate]  
aliasCommand ["a", "tt", index, title]                  = ["alter", "task", index, "set", "title", title]
aliasCommand ["a", "tp", index, priority]               = ["alter", "task", index, "set", "priority", priority]
aliasCommand ["a", "td", index, dueDate]                = ["alter", "task", index, "set", "duedate", dueDate]
aliasCommand ["rm", "tc"]                               = ["remove", "task", "complete"]
aliasCommand ["rm", "t", index]                         = ["remove", "task", index]
aliasCommand ["m", "c", index]                             = ["mark", "complete", index]
aliasCommand ["m", "i", index]                             = ["mark", "incomplete", index]
-- both mode short commands
aliasCommand ["b"]                                      = ["back"]
aliasCommand ["q"]                                      = ["quit"]
aliasCommand ["h"]                                      = ["help"]
aliasCommand ["v"]                                      = ["version"]
aliasCommand cmd                                        = cmd

-- =========================================================================================================
-- print in a table format
-- =========================================================================================================
printTodoListTable :: Mode -> [FilePath] -> IO ()
printTodoListTable Home todoLists = do
    let header = ["Todo Lists"]
        table = header : map (:[]) todoLists

        widths = map (maximum . map length) (transpose table)
        separator = "-" ++ concatMap (\w -> replicate (w + 2) '-' ++ "-") widths
        formatRow row = " " ++
            concat (zipWith (\w cell ->
                " " ++ cell ++ replicate (w - length cell + 1) ' ' ++ " ")
                widths row)

    putStrLn separator
    mapM_ (\(i, row) -> do
        putStrLn (formatRow row)
        when (i == 0) (putStrLn separator)
        ) (zip [0..] table)
    putStrLn separator
    putStr "\n"

printTasksTable :: Mode -> [(Int, Task)] -> IO ()
printTasksTable (InTodo todo) tasks = do
    let header = ["Task ID", "Title", "Priority", "Due Date", "Status"]
        rows =
            [ [ show i
              , title t
              , symbolPriority (priority t)
              , maybe "-" (formatTime defaultTimeLocale "%d/%m/%Y") (dueDate t)
              , symbolStatus (status t)
              ]
            | (i, t) <- tasks ]
        table = header : rows

        widths = map (maximum . map length) (transpose table)
        separator = "-" ++ concatMap (\w -> replicate (w + 2) '-' ++ "-") widths
        formatRow row = " " ++
            concat (zipWith (\w cell ->
                " " ++ cell ++ replicate (w - length cell + 1) ' ' ++ " ")
                widths row)

        done = length (filter (\(_,t) -> status t == Complete) tasks)
        total = length tasks

        percentage = if total == 0 then 0 else (done * 100) `div` total

        barWidth = 30
        filled = (percentage * barWidth) `div` 100
        progressBar = replicate filled '#' ++ replicate (barWidth - filled) '-'

        progressBarText = "Progress: [" ++ setStyle (green) progressBar ++ "] " ++ show percentage ++ "%"
        right = show done ++ "/" ++ show total ++ " completed"

        gapWidth = max 1 (length separator - length progressBarText - length right + 8)
        gap = replicate gapWidth ' '

    putStrLn $ "\nTODO LIST: " ++ todo
    putStrLn $ progressBarText ++ gap ++ right

    putStrLn separator
    mapM_ (\(i, row) -> do
        putStrLn (formatRow row)
        when (i == 0) (putStrLn separator)
        ) (zip [0..] table)
    putStrLn separator
    putStr "\n"

    where 
        symbolStatus :: Status -> String
        symbolStatus Complete = "  [x]"
        symbolStatus Incomplete = "  [ ]"

        symbolPriority :: Priority -> String
        symbolPriority High = "   [H]"
        symbolPriority Medium = "   [M]"
        symbolPriority Low = "   [L]"

-- =========================================================================================================
-- execute commands & report any error
-- =========================================================================================================
execute :: Mode -> Command -> IO Mode

-- execute "show todoLists" command
execute Home ShowTodo = 
    getTodoLists >>= \todoLists ->
        printTodoListTable Home todoLists >> return Home

-- execute "new todoList" command
execute Home (NewTodo todo) = 
    report (createTodoList todo) ("Created new todo list: \"" ++ todo ++ "\".") >> return Home

-- execute "use" command
execute Home (Use todo) = 
    report (doesTodoListExist todo) "" >>= \success ->
        return $ if success then (InTodo todo) else Home

-- execute "remove todoList" command
execute Home (RemoveTodo todo) = 
    report (removeTodoList todo) ("Removed todo list: \"" ++ todo ++ "\".") >> return Home

-- execute "duplicate todoList" command
execute Home (DuplicateTodo todo1 todo2) = 
    report (duplicateTodoList todo1 todo2) ("Duplicated todo list \"" ++ todo1 ++ "\" and saved as \"" ++ todo2 ++ "\".") >> return Home

-- execute "rename todoList" command
execute Home (RenameTodo oldName newName) = 
    report (renameTodoList oldName newName) ("Renamed todo list \"" ++ oldName ++ "\" to \"" ++ newName ++ "\".") >> return Home

-- execute "show tasks" command
execute (InTodo todo) ShowTasks = 
    getTasks todo >>= \tasks ->
        printTasksTable (InTodo todo) tasks >> return (InTodo todo)

-- execute "show tasks by taskID" command
-- NOTE: error handling is handled here itself and not in report
execute (InTodo todo) (ShowTaskByTaskId index) =
    getTaskByTaskId todo index >>= \result ->
        case result of
            Left err -> putStrLn (setStyle (red) (showError err)) >> return (InTodo todo)
            Right tasks -> printTasksTable (InTodo todo) tasks >> return (InTodo todo)

-- execute "show tasks by status" command
execute (InTodo todo) (ShowTasksByStatus status) = 
    getTasksByStatus todo status >>= \tasks ->
        printTasksTable (InTodo todo) tasks >> return (InTodo todo)

-- execute "show tasks by priority" command
execute (InTodo todo) (ShowTasksByPriority priority) = 
    getTasksByPriority todo priority >>= \tasks ->
        printTasksTable (InTodo todo) tasks >> return (InTodo todo)

-- execute "new task" command
execute (InTodo todo) (NewTask task) = 
    createTask todo task >> return (InTodo todo)

-- execute "alter task set title" command
execute (InTodo todo) (AlterTaskSetTitle index title) = 
    report (alterTaskSetTitle todo index title) ("Changed title of task with taskID " ++ show index ++ ".") >> return (InTodo todo)

-- execute "alter task set priority" command
execute (InTodo todo) (AlterTaskSetPriority index priority) = 
    report (alterTaskSetPriority todo index priority) ("Changed priority of task with taskID " ++ show index ++ ".") >> return (InTodo todo)

-- execute "alter task set due date" command
execute (InTodo todo) (AlterTaskSetDueDate index dueDate) = 
    report (alterTaskSetDuedate todo index dueDate) ("Changed due date of task with taskID " ++ show index ++ ".") >> return (InTodo todo)

-- execute "remove task (by index)" command
execute (InTodo todo) (RemoveTask index) = 
    report (removeTask todo index) ("Removed task with taskID " ++ show index ++ ".") >> return (InTodo todo)

-- execute "remove completed tasks" command
execute (InTodo todo) RemoveCompletedTasks = removeCompletedTasks todo >> return (InTodo todo)

-- execute "mark task complete/incomplete (by index)" command
execute (InTodo todo) (MarkTask status index) = 
    report (markTask todo status index) ("Marked task with taskID " ++ show index ++ " as " ++ show status ++ ".") >> return (InTodo todo)

-- execute "back" command
execute _ Back = return Home

-- execute "help" command
execute mode Help = printHelp mode >> return mode

-- execute "version" command
execute mode Version = putStrLn (setStyle (cyan) ("Todo List Appication version: v" ++ version ++ ".")) >> return mode

-- fallback if a command is used in the wrong mode
execute mode command = do
    putStrLn (setStyle (red) ("Command unavailable in the current mode."))
    putStrLn (setStyle (red) "Try \"help\" or \"h\" to see the available commands.")
    return mode

report :: IO (Either Error ()) -> String -> IO Bool
report action successMsg = 
    action >>= \result ->
        case result of 
            Left err -> putStrLn (setStyle (red) (showError err)) >> return False
            Right () -> putStrLn (setStyle (green) successMsg) >> return True

-- =========================================================================================================
-- print the help documentation & version
-- =========================================================================================================
helpHomeFile, helpInTodoFile :: FilePath
helpHomeFile = "help/home.txt"
helpInTodoFile = "help/intodo.txt"

version :: String
version = "2.0"

printHelp :: Mode -> IO ()
printHelp Home = readFile' helpHomeFile >>= \content -> putStrLn $ setStyle (cyan) content
printHelp (InTodo _) = readFile' helpInTodoFile >>= \content -> putStrLn $ setStyle (cyan) content