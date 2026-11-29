import System.IO ( hFlush, stdout )

import Command
import Style

-- =========================================================================================================
-- auxiliary functions
-- =========================================================================================================
marker :: Mode -> String
marker Home = setStyle (yellow) "todo:> "
marker (InTodo todo) = setStyle (yellow) $ "todo/" ++ todo ++ ":> "

loop :: Mode -> IO ()
loop mode = do
    putStr (marker mode)
    hFlush stdout
    getLine >>= \input -> 
        case parseCommand (tokenize input) of
            Left err -> do
                putStrLn (setStyle (red) ("Error: " ++ err)) >> loop mode
            Right Quit -> case mode of
                            Home -> putStrLn $ setStyle (grey) "Todo list exited successfully."
                            (InTodo _) -> loop Home
            Right cmd -> execute mode cmd >>= \mode -> loop mode

-- =========================================================================================================
-- main code block
-- =========================================================================================================
main :: IO ()
main = do
    putStrLn $ setStyle (grey) "Todo list loaded successfully."
    loop Home