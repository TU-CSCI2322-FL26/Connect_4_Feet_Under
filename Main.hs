module Main where

import InputOutput
import ConnectingFour
import GameIO
import System.Environment (getArgs)
import System.Console.GetOpt
import Solving

main :: IO ()
main =
    do args <- getArgs
       let (flags, inputs, errors) = getOpt Permute options args
       case (inputs, errors, elem Help flags) of
            ([s], [], False) -> 
                do gs <- loadGame fname
                   dispatch flags gs
            _ -> printHelp errors

dispatch :: [Flag] -> GameState -> IO ()
dispatch flags gs
    | elem Interactive flags    = playGame gs
    | move and verbose
    | move 
    | otherwise                 = prettyPrint gs

printHelp :: [String] -> IO ()
printHelp errors = putStrLn $ (unlines errors) ++ (usageInfo "ConnectFour [options] [file]" options)