module Solving where

import Data.Maybe
import ConnectingFour

scoreBoard :: GameState -> Int
scoreBoard (columns, _) =
    case hasWon (columns, PlayerOne) of
        Just (Won PlayerOne) -> 3000
        Just (Won PlayerTwo) -> -3000
        Just Tie -> 0
        Nothing -> sum (map scoreGroup groups)
  where
    groups =
        [[cellAt column row | column <- [startColumn .. startColumn + 3]] | startColumn <- [0 .. 3], row <- [0 .. 5]]
        ++
        [[cellAt column (startRow + offset) | offset <- [0 .. 3]] | column <- [0 .. 6], startRow <- [0 .. 2]]
        ++
        [[cellAt (startColumn + offset) (startRow + offset) | offset <- [0 .. 3]] | startColumn <- [0 .. 3], startRow <- [0 .. 2]]
        ++
        [[cellAt (startColumn + offset) (startRow - offset) | offset <- [0 .. 3]] | startColumn <- [0 .. 3], startRow <- [3 .. 5]]

    cellAt column row
        | column < 0 || row < 0 = Nothing
        | otherwise =
            case drop column columns of
                ((_, pieces):_) ->
                    case drop row pieces of
                        (piece:_) -> Just piece
                        [] -> Nothing
                [] -> Nothing

    scoreGroup cells
        | hasPlayerOne && hasPlayerTwo = 0
        | otherwise = scoreCount playerOneCount - scoreCount playerTwoCount
      where
        hasPlayerOne = Just PlayerOne `elem` cells
        hasPlayerTwo = Just PlayerTwo `elem` cells
        playerOneCount = length (filter (== Just PlayerOne) cells)
        playerTwoCount = length (filter (== Just PlayerTwo) cells)

    scoreCount 1 = 1
    scoreCount 2 = 10
    scoreCount 3 = 30
    scoreCount _ = 0

whoMightWin ::  GameState -> Int -> Int 
whoMightWin game@( _ , player) depth
    |depth == 0 =  scoreBoard game
    |depth > 0 && player == PlayerOne = maximum [whoMightWin (fromJust (makeAMove move game)) depth - 1| move <- legalMoves game]
    |depth > 0 && player == PlayerTwo = minimum [whoMightWin (fromJust (makeAMove move game)) depth - 1| move <- legalMoves game]