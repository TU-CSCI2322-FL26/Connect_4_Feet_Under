module Solving where

import Data.Maybe
import ConnectingFour
import Debug.Trace
import GameIO

childGames :: GameState -> [(GameState, Move)]
childGames gs = catMaybes [liftFst (makeAMove mv gs, mv) | mv <- [1..7]]

liftFst (Nothing, _) = Nothing
liftFst (Just a, b) = Just (a,b)

whoWillWin :: GameState -> Winner
whoWillWin gs@(cols, turn) =
    case hasWon gs of
        Just winner -> winner
        Nothing -> bestFor turn [ whoWillWin newGS | (newGS, move) <- childGames gs ]

bestFor :: Player -> [Winner] -> Winner
bestFor turn wins =
    if elem (Won turn) wins
        then Won turn
    else if elem Tie wins
        then Tie
    else Won (opponent turn)

bestMove :: GameState -> Maybe Move
bestMove gs@(_, turn)
    | null allmvs = Nothing
    | otherwise =   let moveScores = [ (mv, whoWillWin newGS) | (newGS, mv) <- childGames gs ]
                        bestOutcome = bestFor turn (map snd moveScores)
                        bestMoves = [ mv | (mv, outcome) <- moveScores, outcome == bestOutcome ]
                    in  case bestMoves of
                        (mv:_) -> Just mv
                        [] -> Nothing
    where allmvs = legalMoves gs

rateOutcome :: Winner -> Int
rateOutcome (Won PlayerOne) = 3000
rateOutcome (Won PlayerTwo) = -3000
rateOutcome Tie = 0

scoreBoard :: GameState -> Int
scoreBoard gs@(columns, _) =
    case hasWon gs of
        Just outcome -> rateOutcome outcome 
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

whoMightWin ::  GameState -> Int -> (Int, Maybe Move) 
whoMightWin game@(_, player) 0 = (scoreBoard game, Nothing)
whoMightWin game@(_, player) depth = 
    case hasWon game of
        Just outcome -> (rateOutcome outcome, Nothing)
        Nothing -> 
            if depth < 0
                then error "depth must be greater than 0"
                else miniMax player [(rating childg, Just move)| (childg, move) <- childGames game]
    where
        rating game =  fst $ whoMightWin (game) (depth-1)

miniMax :: Player -> [(Int, Maybe Move)] -> (Int, Maybe Move)
miniMax PlayerOne = customMax
miniMax PlayerTwo = minimum

customMax :: [(Int, Maybe Move)] -> (Int, Maybe Move)
customMax [t] = t
customMax ((3000, mv):_) = (3000, mv)
customMax (x:xs) = max x (customMax xs)