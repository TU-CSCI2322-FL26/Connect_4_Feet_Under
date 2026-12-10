module GameIO where
import ConnectingFour

{-

store the gamestate with 1-7 for the column and then 1 or 2 for the pieces
top value is the current player

1
1 1 2 1
2 2 1
3
4 1 1 2 2
5 2
6 1
7

-}

--story 13:
readGame :: String -> GameState
readGame input =
    case lines input of
        (playerLine : colLines) ->
            let currentPlayer = parsePlayer playerLine
                columns = map parseColumn colLines
            in (columns, currentPlayer)
        [] -> error "no input for readGame"

parsePlayer :: String -> Player
parsePlayer "1" = PlayerOne
parsePlayer "2" = PlayerTwo
parsePlayer str = error ("invalid player:" ++ str) -- oo im fancy with it

parseColumn :: String -> Column
parseColumn line =
    case words line of
        (colStr : pieceStrs) ->
            let colNum = read colStr
                pieces = map parsePlayer pieceStrs
            in (colNum, pieces)
        [] -> error "empty column line for readGame"

showGame :: GameState -> String
showGame (columns, currentPlayer) =
    unlines (showPlayer currentPlayer : map renderCol columns)
    where
        showPlayer :: Player -> String
        showPlayer PlayerOne = "1"
        showPlayer PlayerTwo = "2"
        
        renderCol :: Column -> String
        renderCol (colNum, pieces) =
            unwords (show colNum : map showPlayer pieces)

writeGame :: GameState ->  FilePath -> IO ()
writeGame game filepath = writeFile filepath (showGame game) 

loadGame :: FilePath -> IO GameState
loadGame filepath = do 
                    content <- readFile filepath
                    return $ readGame content

prettyPrint :: GameState -> IO ()
prettyPrint gs = putStr $ prettyShowGame gs

prettyShowGame :: GameState -> String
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
        turnText = "Current Turn: " ++ showCell (Just turn)

prettyPrintEnd :: GameState -> IO ()
prettyPrintEnd gs = putStr $ prettyShowEndGame gs

prettyShowEndGame :: GameState -> String
prettyShowEndGame (cols, turn) =
    unlines ([""] ++ rows ++ [divider, colNumbers, ""] ++ [""])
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