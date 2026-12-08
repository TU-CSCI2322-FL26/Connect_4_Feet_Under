module InputOutput where

import Text.Read
import ConnectingFour
import Data.Maybe
import System.Console.GetOpt

data Flag = Winner | Depth String | Help | Move String | Verbose | Interactive deriving (Eq, Show) --Main

options :: [OptDescr Flag] --Main
options = [ Option ['w'] ["winner"] (NoArg Winner) "Prints out the best move.", 
            Option ['d'] ["depth"] (ReqArg Depth "<num>") "Print's the best move, cutoff at depth <num>.",
            Option ['h'] ["help"] (NoArg Help) "Print usage information and exits.",
            Option ['m'] ["move"] (ReqArg Move "<move>") "Makes <move> and prints out the resulting board.",
            Option ['v'] ["verbose"] (NoArg Verbose) "Outputs the move and a description of how good it is.",
            Option ['i'] ["interactive"] (NoArg Interactive) "Playes a new game against a CPU starting from <file> board."
          ]

prettyPrint :: GameState -> IO () --GameIO
prettyPrint gs = putStr $ prettyShowGame gs

prettyShowGame :: GameState -> String --GameIO
prettyShowGame (cols, turn) =
    unlines ([""] ++ rows ++ [divider, colNumbers, "", turnText] ++ [""])
    where
        showCell :: Maybe Piece -> String
        showCell (Just PlayerOne) = "R"
        showCell (Just PlayerTwo) = "Y"
        showCell Nothing = "·"
        
        getPieceAt :: Int -> Column -> Maybe Piece
        getPieceAt rowIdx (_, pieces) =
            if rowIdx < length pieces
                then Just (pieces !! rowIdx) -- yeah yeah whatever i wanna use it so im using it
                else Nothing -- bigger than thing, bad.
        
        renderRow :: Int -> String
        renderRow rowIdx =
            "| " ++ unwords [showCell (getPieceAt rowIdx col) | col <- cols] ++ " |"
        
        rows = [renderRow r | r <- [5, 4, 3, 2, 1, 0]]
        divider = "+---------------+"
        colNumbers = "  1 2 3 4 5 6 7  "
        turnText = "Current Turn: " ++ show turn

playGame :: GameState -> IO () --Main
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

putBestMove :: GameState -> IO () --Main
putBestMove game = 
    case bestMove game of 
        Nothing -> prettyPrint game

        Just best -> prettyPrint (fromJust (makeAMove best game))
