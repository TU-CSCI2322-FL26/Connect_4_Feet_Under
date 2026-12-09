module Main where

import ConnectingFour
import GameIO
import System.Environment (getArgs)
import System.Console.GetOpt
import Solving
import Text.Read
import Data.Maybe

data Flag = Winner | Depth String | Help | Move String | Verbose | Interactive deriving (Eq, Show) --Main

options :: [OptDescr Flag] --Main
options = [ Option ['w'] ["winner"] (NoArg Winner) "Prints out the best move.", 
            Option ['d'] ["depth"] (ReqArg Depth "<num>") "Print's the best move, cutoff at depth <num>.",
            Option ['h'] ["help"] (NoArg Help) "Print usage information and exits.",
            Option ['m'] ["move"] (ReqArg Move "<move>") "Makes <move> and prints out the resulting board.",
            Option ['v'] ["verbose"] (NoArg Verbose) "Outputs the move and a description of how good it is.",
            Option ['i'] ["interactive"] (NoArg Interactive) "Playes a new game against a CPU starting from <file> board."
          ]

playGame :: GameState -> IO ()
playGame gs = do
    prettyPrint gs
    putStrLn "Where would you like to move?"
    mv <- getLine
    case (readMaybe mv :: Maybe Int, mv) of
        (Just n, _)  -> 
            case makeAMove n gs of
                Just newGS ->  
                        if hasWon newGS == Just (Won PlayerOne)
                            then prettyPrint newGS >> putStrLn "Player One wins :D"
                        else if hasWon newGS == Just (Won PlayerTwo)
                            then prettyPrint newGS >> putStrLn "Player Two wins :D"
                        else if fullBoard newGS == True
                            then prettyPrint newGS >> putStrLn "Tie, no player wins :("
                        else playGame newGS
                Nothing -> putStrLn "That is not a valid move >:(" >> playGame gs
        (Nothing, "l") -> putStrLn (show (legalMoves gs)) >> playGame gs
        (Nothing, "q") -> putStrLn "Game quit!"
        (Nothing, _) -> putStrLn "That is not a valid move >:(" >> playGame gs

putBestMove :: GameState -> IO ()
putBestMove game = 
    case bestMove game of 
        Nothing -> prettyPrint game
        Just best -> prettyPrint (fromJust (makeAMove best game))

main :: IO ()
main =
    do args <- getArgs
       let (flags, inputs, errors) = getOpt Permute options args
       case (inputs, errors, elem Help flags) of
            ([s], [], False) -> 
                do gs <- loadGame s
                   dispatch flags gs
            _ -> printHelp errors

dispatch :: [Flag] -> GameState -> IO ()
dispatch flags gs
    | elem Interactive flags    = playGame gs
    | elem Winner flags         = print (bestMove gs)
    | otherwise = print (snd (whoMightWin gs depth))
    where
        depth = case [d | Depth d <- flags] of
                    (d:_) -> read d
                    []    -> 5

printHelp :: [String] -> IO ()
printHelp errors = putStrLn $ (unlines errors) ++ (usageInfo "ConnectFour [file] [options]" options)