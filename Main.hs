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
       dispatch flags inputs errors

dispatch :: [Flag] -> [String] -> [String] -> IO ()
dispatch flags inputs errors
    | elem Help flags || not (null errors)  = printHelp errors
    | otherwise                             = playGame (head inputs)

printHelp :: [String] -> IO ()
printHelp errors = putStrLn $ (unlines errors) ++ (usageInfo "ConnectFour [options] [file]" options)