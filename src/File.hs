module File where

import Data.List
import Data.Char
import Data.Time
import Data.Either
import System.Directory ( doesFileExist, listDirectory, removeFile, renameFile, createDirectoryIfMissing )
import System.FilePath ( dropExtension )
import System.IO

import Task

-- =========================================================================================================
-- set up file paths
-- =========================================================================================================
dataDir :: String
dataDir = "data"

createPath :: String -> FilePath
createPath fileName = dataDir ++ "/" ++ fileName ++ ".txt"

-- =========================================================================================================
-- error messages & handling
-- =========================================================================================================
data Error = 
    -- todo list errors
    TodoListAlreadyExists TodoName
    | TodoListNotFound TodoName
    | InvalidName TodoName
    -- task errors
    | TaskNotFound Index  
    | TaskAlreadyMarked Status Index
    deriving(Show, Eq)

showError :: Error -> String
-- todo list errors messages
showError (TodoListAlreadyExists name) = "Error: Todo List \"" ++ name ++ "\" already exists."
showError (TodoListNotFound name) = "Error: Todo List \"" ++ name ++ "\" not found."
showError (InvalidName name) = "Error: Invalid name \"" ++ name ++ "\" for Todo List."
-- task errors messages
showError (TaskNotFound index) = "Error: Task with index " ++ show index ++ ", not found."
showError (TaskAlreadyMarked status index) = "Error: Task with index " ++ show index ++ ", already marked as " ++ show status ++ "."

validName :: String -> Bool
validName str = not (null str) && all valid str
    where 
        valid n = isAlphaNum n || n `elem` "-_"

-- =========================================================================================================
-- file read & write functions
-- =========================================================================================================
readTodo :: FilePath -> IO [Task]
readTodo fileName = 
    withFile (createPath fileName) ReadMode $ \h ->
        hGetContents' h >>= \contents ->
            return [t | Just t <- map parseTask (lines contents)]

    where
        parseTask :: String -> Maybe Task
        parseTask str = 
            case splitTab str of
                [title, priority, dueDate, status] -> Just (Task title (parsePriority priority) (parseDueDate dueDate) (parseStatus status))
                _ -> Nothing
        
        splitTab :: String -> [String]
        splitTab str = 
            let (first, remaining) = break (== '\t') str
            in first : case remaining of
                        [] -> []
                        (_:xs) -> splitTab xs

writeTodo :: FilePath -> Task -> IO ()
writeTodo fileName task = 
    withFile (createPath fileName) AppendMode $ \h -> hPutStr h line

    where
        line :: String
        line = intercalate "\t"
            [ filter (/= '\t') (title task)
            , show (priority task)
            , maybe "-" (formatTime defaultTimeLocale "%d/%m/%Y") (dueDate task)
            , show (status task)
            ] ++ "\n"

-- =========================================================================================================
-- todo list functions
-- =========================================================================================================
doesTodoListExist :: FilePath -> IO (Either Error ())
doesTodoListExist fileName
    | not $ validName fileName = return (Left (InvalidName fileName))
    | otherwise = do
        doesFileExist (createPath fileName) >>= \exists ->
            if exists 
                then return (Right ())
                else return (Left (TodoListNotFound fileName))

getTodoLists :: IO [FilePath]
getTodoLists = 
    createDirectoryIfMissing True dataDir >> listDirectory dataDir >>= \files -> 
        return (map dropExtension files)

createTodoList :: FilePath -> IO (Either Error ())
createTodoList fileName =
    doesTodoListExist fileName >>= \result ->
        case result of 
            Right () -> return (Left (TodoListAlreadyExists fileName))
            Left (InvalidName name) -> return (Left (InvalidName name))
            Left _ -> do
                writeFile (createPath fileName) ""
                return (Right ())

removeTodoList :: FilePath -> IO (Either Error ())
removeTodoList fileName = do
    doesTodoListExist fileName >>= \result ->
        case result of
            Left err -> return (Left err)
            Right () -> removeFile (createPath fileName) >> return (Right ())

duplicateTodoList :: FilePath -> FilePath -> IO (Either Error ())
duplicateTodoList fileName1 fileName2 = do
    doesTodoListExist fileName1 >>= \result ->
        case result of
            Left err -> return (Left err)
            Right () -> 
                createTodoList fileName2 >>= \result2 ->
                    case result2 of
                        Left err -> return (Left err)
                        Right () -> 
                            getTasks fileName1 >>= \tasks -> do
                                mapM_ (\(_,task) -> createTask fileName2 task) tasks
                                return (Right ())

renameTodoList :: FilePath -> FilePath -> IO (Either Error ())
renameTodoList fileName1 fileName2 = do
    doesTodoListExist fileName1 >>= \result ->
        case result of
            Left err -> return (Left err)
            Right () -> do
                doesTodoListExist fileName2 >>= \result2 ->
                    case result2 of
                        Right () -> return (Left (TodoListAlreadyExists fileName2))
                        Left (InvalidName name) -> return (Left (InvalidName name))
                        Left _ -> do
                            renameFile (createPath fileName1) (createPath fileName2)
                            return (Right ())

-- =========================================================================================================
-- task functions
-- =========================================================================================================
getTasks :: FilePath -> IO [(Index, Task)]
getTasks fileName = zip [1..] <$> readTodo fileName

getTaskByTaskId :: FilePath -> Index -> IO (Either Error [(Index, Task)])
getTaskByTaskId fileName index =
    getTasks fileName >>= \tasks ->
        case lookup index tasks of
            Nothing -> return (Left (TaskNotFound index))
            Just task -> return (Right [(index, task)])

getTasksByStatus :: FilePath -> Status -> IO [(Index, Task)]
getTasksByStatus fileName stat =
    filter (\(_, task) -> status task == stat) <$> getTasks fileName

getTasksByPriority :: FilePath -> Priority -> IO [(Index, Task)]
getTasksByPriority fileName pri =
    filter (\(_, task) -> priority task == pri) <$> getTasks fileName

createTask :: FilePath -> Task -> IO ()
createTask = writeTodo

alterTaskSetTitle :: FilePath -> Index -> Title -> IO (Either Error ())
alterTaskSetTitle fileName index newTitle =
    getTasks fileName >>= \tasks ->
        case lookup index tasks of
            Nothing -> return (Left (TaskNotFound index))
            Just task -> do
                let updatedTask = task {title = newTitle}
                    updatedTasks = [if i == index then updatedTask else t | (i, t) <- tasks]

                -- empty the file & rewrite the task in it
                writeFile (createPath fileName) ""
                mapM_ (writeTodo fileName) updatedTasks

                return (Right ())

alterTaskSetPriority :: FilePath -> Index -> Priority -> IO (Either Error ())
alterTaskSetPriority fileName index newPriority =
    getTasks fileName >>= \tasks ->
        case lookup index tasks of
            Nothing -> return (Left (TaskNotFound index))
            Just task -> do
                let updatedTask = task {priority = newPriority}
                    updatedTasks = [if i == index then updatedTask else t | (i, t) <- tasks]

                -- empty the file & rewrite the task in it
                writeFile (createPath fileName) ""
                mapM_ (writeTodo fileName) updatedTasks

                return (Right ())

alterTaskSetDuedate :: FilePath -> Index -> Maybe Day -> IO (Either Error ())
alterTaskSetDuedate fileName index newDueDate =
    getTasks fileName >>= \tasks ->
        case lookup index tasks of
            Nothing -> return (Left (TaskNotFound index))
            Just task -> do
                let updatedTask = task {dueDate = newDueDate}
                    updatedTasks = [if i == index then updatedTask else t | (i, t) <- tasks]

                -- empty the file & rewrite the task in it
                writeFile (createPath fileName) ""
                mapM_ (writeTodo fileName) updatedTasks

                return (Right ())

removeTask :: FilePath -> Index -> IO (Either Error ())
removeTask fileName index =
    getTasks fileName >>= \tasks ->
        case lookup index tasks of
            Nothing -> return (Left (TaskNotFound index))
            Just task -> do
                let remainingTasks = [t | (i, t) <- tasks, index /= i]

                -- empty the file & rewrite the task in it
                writeFile (createPath fileName) ""
                mapM_ (writeTodo fileName) remainingTasks

                return (Right ())

removeCompletedTasks :: FilePath -> IO ()
removeCompletedTasks fileName =
    getTasks fileName >>= \tasks -> do
        let tasksNotToBeRemoved = [t | (_, t) <- tasks, status t /= Complete]

        -- empty the file & rewrite the task in it
        writeFile (createPath fileName) ""
        mapM_ (writeTodo fileName) tasksNotToBeRemoved

markTask :: FilePath -> Status -> Index -> IO (Either Error ())
markTask fileName stat index =
    getTasks fileName >>= \tasks ->
        case lookup index tasks of
            Nothing -> return (Left (TaskNotFound index))
            Just task ->
                if status task == stat
                    then return (Left (TaskAlreadyMarked stat index))
                    else do
                        let updatedTask = task {status = stat}
                            updatedTasks = [if i == index then updatedTask else t | (i, t) <- tasks]

                        -- empty the file & rewrite the task in it
                        writeFile (createPath fileName) ""
                        mapM_ (writeTodo fileName) updatedTasks

                        return (Right ())