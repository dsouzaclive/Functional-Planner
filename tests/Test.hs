import Test.HUnit
import System.Directory (doesDirectoryExist, removeDirectoryRecursive, createDirectoryIfMissing, withCurrentDirectory)
import Control.Exception (finally)
import Control.Monad (when)
import Data.Either (isLeft)
import Data.Time (fromGregorian)
import System.Exit

import Command
import File
import Task


-- =========================================================================================================
-- auxilliary functions
-- =========================================================================================================
-- temporary test directory
tempDir :: FilePath
tempDir = "testDir"

-- temporary file path
tempFilePath :: FilePath
tempFilePath = tempDir ++ "/data"

-- create a temporary directory to store the test files
createTempDirectory :: IO a -> IO a
createTempDirectory action = do
    doesDirectoryExist tempDir >>= \exists -> do
        when exists (removeDirectoryRecursive tempDir)
        createDirectoryIfMissing True tempFilePath
        withCurrentDirectory tempDir action `finally` removeDirectoryRecursive tempDir

-- perform file read/write operations using temporary files
fileCase :: String -> IO () -> Test
fileCase label action = label ~: TestCase (createTempDirectory action)

-- sample tasks
task1, task2, task3 :: Task
task1 = Task "Study Haskell Testing & Debugging"    High    (Just (fromGregorian 2026 12 25))   Incomplete
task2 = Task "Complete Haskell notes"               Medium  Nothing                             Incomplete
task3 = Task "Download Haskell notes"               Low     Nothing                             Complete

-- =========================================================================================================
-- tests
-- =========================================================================================================
-- tokenize returns the words by splitting it accurately 
tokenizeTests :: Test
tokenizeTests = "tokenize" ~: TestList
    [ "normal"          ~: ["a", "b"]               ~=? tokenize "a b"
    , "extra spaces"    ~: ["a", "b"]               ~=? tokenize "   a        b"
    , "quoted"          ~: ["use", "Study Haskell"] ~=? tokenize "use \"Study Haskell\""
    , "empty"           ~: []                       ~=? tokenize ""
    , "just spaces"     ~: []                       ~=? tokenize "    "
    ]

-- parsing correct commands returns valid command
parseCommandCorrectTests :: Test
parseCommandCorrectTests = "parse correct command" ~: TestList
    [ "show todoLists"              ~: Right ShowTodo                       ~=? parseCommand ["show", "todoLists"]
    , "show todoLists (alias)"      ~: Right ShowTodo                       ~=? parseCommand ["sh", "l"]
    , "new todoList"                ~: Right (NewTodo "gym")                ~=? parseCommand ["new", "l", "gym"]
    , "use todoList"                ~: Right (Use "gym")                    ~=? parseCommand ["use", "gym"]
    , "rename todoList"             ~: Right (RenameTodo "a" "b")           ~=? parseCommand ["rn", "l", "a", "b"]
    , "duplicate todoList"          ~: Right (DuplicateTodo "a" "b")        ~=? parseCommand ["dup", "l", "a", "b"]
    , "show tasks"                  ~: Right ShowTasks                      ~=? parseCommand ["sh", "t"]
    , "show task by index 3"        ~: Right (ShowTaskByTaskId 3)           ~=? parseCommand ["sh", "t", "3"]
    , "show completed tasks"        ~: Right (ShowTasksByStatus Complete)   ~=? parseCommand ["sh", "tc"]
    , "show high priority tasks"    ~: Right (ShowTasksByPriority High)     ~=? parseCommand ["sh", "th"]
    , "remove task"                 ~: Right (RemoveTask 2)                 ~=? parseCommand ["rm", "t", "2"]
    , "remove completed tasks"      ~: Right RemoveCompletedTasks           ~=? parseCommand ["rm", "tc"]
    , "mark task complete"          ~: Right (MarkTask Complete 1)          ~=? parseCommand ["m", "c", "1"]
    , "mark task incomplete"        ~: Right (MarkTask Incomplete 1)        ~=? parseCommand ["m", "i", "1"]
    , "back"                        ~: Right Back                           ~=? parseCommand ["b"]
    , "quit"                        ~: Right Quit                           ~=? parseCommand ["q"]
    , "help"                        ~: Right Help                           ~=? parseCommand ["h"]
    , "version"                     ~: Right Version                        ~=? parseCommand ["v"]
    
    , "new task: default priority is Low"
        ~: Right (NewTask (Task "x" Low Nothing Incomplete))
        ~=? parseCommand ["new", "t", "x"]
    , "new task with priority"
        ~: Right (NewTask (Task "x" High Nothing Incomplete))
        ~=? parseCommand ["new", "t", "x", "high"]
    , "new task with date"
        ~: Right (NewTask (Task "x" Low (Just (fromGregorian 2026 12 25)) Incomplete))
        ~=? parseCommand ["new", "t", "x", "low", "25/12/2026"]
    , "new task with no date"
        ~: Right (NewTask (Task "x" Low Nothing Incomplete))
        ~=? parseCommand ["new", "t", "x", "low", "-"]
    
    , "alter title"         ~: Right (AlterTaskSetTitle 1 "new")    ~=? parseCommand ["a", "tt", "1", "new"]
    , "alter priority"      ~: Right (AlterTaskSetPriority 1 Low)   ~=? parseCommand ["a", "tp", "1", "low"]
    , "alter date"    
        ~: Right (AlterTaskSetDueDate 1 (Just (fromGregorian 2026 12 25)))
        ~=? parseCommand ["a", "td", "1", "25/12/2026"]
    , "alter no date" ~: Right (AlterTaskSetDueDate 1 Nothing) ~=? parseCommand ["a", "td", "1", "-"]
    ]

-- parsing incorrect commands returns appropriate errors
parseCommandIncorrectTests :: Test
parseCommandIncorrectTests = "parse incorrect command" ~: TestList
    [ "empty command"           ~: True     ~=? isLeft (parseCommand [])
    , "unknown command"         ~: True     ~=? isLeft (parseCommand ["blah"])
    , "invalid index 1"         ~: True     ~=? isLeft (parseCommand ["rm", "t", "abc"])
    , "invalid index 2"         ~: True     ~=? isLeft (parseCommand ["rm", "t", "1.5"])
    , "task not found"          ~: True     ~=? isLeft (parseCommand ["sh", "t", "abc"])
    , "invalid priority"        ~: True     ~=? isLeft (parseCommand ["new", "t", "x", "hgih"])
    , "incorrect date format 1" ~: True     ~=? isLeft (parseCommand ["new", "t", "x", "low", "31/02/2026"])
    , "incorrect date format 2" ~: True     ~=? isLeft (parseCommand ["new", "t", "x", "low", "2026-12-25"])
    , "incomplete command"      ~: True     ~=? isLeft (parseCommand ["new", "l"])
    ]

-- parsing task attributes (priority, status, date) returns valid attributes or errors
parseTaskAttributesTests :: Test
parseTaskAttributesTests = "Task parsers" ~: TestList
    [ "priority high"       ~: High                             ~=? parsePriority "HIGH"
    , "priority fallback"   ~: Medium                           ~=? parsePriority "-"
    , "status complete"     ~: Complete                         ~=? parseStatus "Complete"
    , "status fallback"     ~: Incomplete                       ~=? parseStatus "garbage"
    , "valid date"          ~: Just (fromGregorian 2026 12 25)  ~=? parseDueDate "25/12/2026"
    , "invalid date 1"      ~: Nothing                          ~=? parseDueDate "99/99/9999"
    , "invalid date 2"      ~: True                             ~=? isLeft (parseDueDateInput "nope")
    , "input no date"       ~: Right Nothing                    ~=? parseDueDateInput "-"
    , "priority input ok"   ~: Right Low                        ~=? parsePriorityInput "low"
    , "priority input bad"  ~: True                             ~=? isLeft (parsePriorityInput "urgent")
    ]

-- =========================================================================================================
-- file read/write tests
-- =========================================================================================================
-- testing todolist (home mode) commands
todoListTests :: Test
todoListTests = "todoList" ~: TestList
    [ fileCase "create, duplicate name, invalid names" $ do
        createTodoList "gym" >>= assertEqual "create" (Right ())
        createTodoList "gym" >>= assertEqual "create duplicate" (Left (TodoListAlreadyExists "gym"))
        createTodoList "../gym" >>= assertEqual "path in name" (Left (InvalidName "../gym"))
        createTodoList "" >>= assertEqual "empty name" (Left (InvalidName ""))
        createTodoList "my list" >>= assertEqual "space in name" (Left (InvalidName "my list"))
    
    , fileCase "exists and list all" $ do
        -- set up the environment
        createTodoList "work"
        createTodoList "gym"

        doesTodoListExist "gym" >>= assertEqual "exists" (Right ())
        doesTodoListExist "nope" >>= assertEqual "not found" (Left (TodoListNotFound "nope"))
        getTodoLists >>= assertEqual "sorted list" ["gym", "work"]
    
    , fileCase "duplicate" $ do
        -- set up the environment
        createTodoList "work"
        createTodoList "gym"
        createTask "gym" task1

        duplicateTodoList "gym" "gym2" >>= assertEqual "duplicate ok" (Right ())
        getTasks "gym" >>= \t1 ->
            getTasks "gym2" >>= \t2 ->
                assertEqual "same tasks" t1 t2

        duplicateTodoList "gym" "work" >>= assertEqual "onto existing" (Left (TodoListAlreadyExists "work"))
        duplicateTodoList "nope" "x" >>= assertEqual "missing source" (Left (TodoListNotFound "nope"))

    , fileCase "rename" $ do
        -- set up the environment
        createTodoList "a"
        createTodoList "b"

        renameTodoList "a" "c" >>= assertEqual "rename valid" (Right ())
        getTodoLists >>= assertEqual "lists after rename" ["b", "c"]

        renameTodoList "c" "b" >>= assertEqual "rename to existing" (Left (TodoListAlreadyExists "b"))
        renameTodoList "nope" "x" >>= assertEqual "missing" (Left (TodoListNotFound "nope"))

    , fileCase "remove" $ do
        -- set up the environment
        createTodoList "gym"

        removeTodoList "gym" >>= assertEqual "remove ok" (Right ())
        removeTodoList "gym" >>= assertEqual "remove again" (Left (TodoListNotFound "gym"))
        getTodoLists >>= assertEqual "no lists left" []
    ]

-- testing tasks (intodo mode) commands
taskTests :: Test
taskTests = "tasks" ~: TestList
    [ fileCase "new list is empty" $ do
        -- set up the environment
        createTodoList "gym"
        
        getTasks "gym" >>= assertEqual "no tasks" []

    , fileCase "write then read, IDs start at 1" $ do
        -- set up the environment
        createTodoList "gym"
        mapM_ (createTask "gym") [task1, task2, task3]

        getTasks "gym" >>= assertEqual "round trip" [(1, task1), (2, task2), (3, task3)]

    , fileCase "tab removed, comma kept in title" $ do
        -- set up the environment
        createTodoList "gym"
        createTask "gym" (Task "a\tb" Low Nothing Incomplete)
        createTask "gym" (Task "milk, eggs" Low Nothing Incomplete)
        
        getTasks "gym" >>= \result ->
            assertEqual "titles" ["ab", "milk, eggs"] (map (title . snd) result)

    , fileCase "filters keep the original IDs" $ do
        -- set up the environment
        createTodoList "gym"
        mapM_ (createTask "gym") [task1, task2, task3]

        getTasksByStatus "gym" Complete >>= assertEqual "complete" [(3, task3)]
        getTasksByPriority "gym" High >>= assertEqual "high" [(1, task1)]

    , fileCase "get task by ID" $ do
        -- set up the environment
        createTodoList "gym"
        mapM_ (createTask "gym") [task1, task2]
        
        getTaskByTaskId "gym" 2 >>= assertEqual "found" (Right [(2, task2)])
        getTaskByTaskId "gym" 99 >>= assertEqual "too big" (Left (TaskNotFound 99))
        getTaskByTaskId "gym" 0 >>= assertEqual "zero" (Left (TaskNotFound 0))

    , fileCase "alter" $ do
        -- set up the environment
        createTodoList "gym"
        mapM_ (createTask "gym") [task1, task2, task3]

        r1 <- alterTaskSetTitle "gym" 2 "Call dad"
        r2 <- alterTaskSetPriority "gym" 2 High
        r3 <- alterTaskSetDuedate "gym" 2 (Just (fromGregorian 2027 1 1))

        assertEqual "all valid" [Right (), Right (), Right ()] [r1, r2, r3]
        getTasks "gym" >>= 
            assertEqual "only task 2 changed"
                [ (1, task1)
                , (2, Task "Call dad" High (Just (fromGregorian 2027 1 1)) Incomplete)
                , (3, task3) ]
        alterTaskSetDuedate "gym" 2 Nothing >>= assertEqual "clear date" (Right ())
        alterTaskSetTitle "gym" 99 "x" >>= assertEqual "missing task" (Left (TaskNotFound 99))

    , fileCase "mark" $ do
        -- set up the environment
        createTodoList "gym"
        mapM_ (createTask "gym") [task1, task3]

        markTask "gym" Complete 1 >>= assertEqual "mark complete" (Right ())
        markTask "gym" Complete 1 >>= assertEqual "mark twice" (Left (TaskAlreadyMarked Complete 1))
        markTask "gym" Incomplete 1 >>= assertEqual "mark incomplete" (Right ())
        markTask "gym" Complete 99 >>= assertEqual "missing task" (Left (TaskNotFound 99))

    , fileCase "remove task: IDs shift" $ do
        -- set up the environment
        createTodoList "gym"
        mapM_ (createTask "gym") [task1, task2, task3]

        removeTask "gym" 1 >>= assertEqual "remove ok" (Right ())
        getTasks "gym" >>= assertEqual "IDs shifted" [(1, task2), (2, task3)]
        removeTask "gym" 99 >>= assertEqual "missing" (Left (TaskNotFound 99))

    , fileCase "remove completed" $ do
        -- set up the environment
        createTodoList "gym"
        mapM_ (createTask "gym") [task1, task2, task3]
        removeCompletedTasks "gym"
        
        getTasks "gym" >>= assertEqual "only incomplete left" [(1, task1), (2, task2)]

    , fileCase "malformed lines are skipped" $ do
        -- set up the environment
        createTodoList "gym"
        appendFile "data/gym.txt" "garbage\n\nonly\ttwo\tfields\n"
        createTask "gym" task1
        
        getTasks "gym" >>= assertEqual "only the good line" [(1, task1)]
    ]

-- =========================================================================================================
-- main test code block
-- =========================================================================================================
main :: IO ()
main = do
    _ <- runTestTT $ TestList 
        [ tokenizeTests
        , parseCommandCorrectTests
        , parseCommandIncorrectTests
        , parseTaskAttributesTests
        , todoListTests
        , taskTests
        ]
    return ()