-------------------------------------------------------------------------------
--  Email   : mortalreminder.pt@outlook.com
--  Purpose : Program provides a module Proj2 (Location, toLocation,
--            fromLocation, feedback, GameState, initialGuess, nextGuess)
--            for solving a simplified battleship game. This module searches
--            efficiently for positions of 3 battleshipes hidden on a 4x8
--            grids through minimax strategy.
--  Approach:
--            1. Use Chebyshev distance to compute the feedback.
--            2. Use feedback to maintain candidate target combinations.
--            3. Use minimax strategy to select the best guess.
--            4. Choose the first guess carefully to improve information
--               efficiency.
-------------------------------------------------------------------------------

module Proj2 (Location, toLocation, fromLocation, feedback,
              GameState, initialGuess, nextGuess) where

import Data.Char (digitToInt, intToDigit, ord)
import Data.List (foldl', minimumBy)
import Data.Ord  (comparing)
import qualified Data.Map as Map

-- | Col type represents 'A' to 'H' on game board.
type Col = Char

-- | Row type represents 1 to 4 on game board.
type Row = Int

-- | Location data type represents a location on game board.
data Location = Location Col Row
  deriving (Eq, Ord, Show)

-- | GameState type represents possible target combinations.
type GameState = [[Location]]

-- | Convert location String to Location
-- Parse a two chars String to Location.
--
-- Parameter:
-- * String: A two chars String where the first char represents a Col
--   ('A'-'H') and second char is a Row ('1'-'4')
--
-- Return:
-- * Maybe Location - Just Location if String isvalid, otherwise Nothing
--
-- Example:
-- > toLocation "C1"
-- Just (Location 'C' 1)
--
-- > toLocation "I1"
-- Nothing
toLocation :: String -> Maybe Location
toLocation [col, row]
  | col >= 'A' && col <= 'H'
    && row >= '1' && row <= '4' =
      Just (Location col (digitToInt row))
  | otherwise = Nothing
toLocation _ = Nothing

-- | Convert Location to location String
-- Convert a Location to a two chars string.
--
-- Parameter:
-- * Location: A Location to with Col and Row.
--
-- Return:
-- * String: A two chars String where the first char represents a Col and
--   second char is a Row.
--
-- Example:
-- > fromLocation (Location 'C' 1)
-- "C1"
fromLocation :: Location -> String
fromLocation (Location col row) = [col, intToDigit row]

-- | Compute 2 locations Chebyshev distance
-- Use Chebyshev distance to compute the distance between two locations,
-- where Chebyshev distance = max(|x1-x2|, |y1-y2|).
--
-- Parameter:
-- * Location: First location to compute.
-- * Location: Second location to compute.
--
-- Return:
-- * Int: Chebyshev distance between two locations.
--
-- Example:
-- > computeDistance (Location 'C' 1) (Location 'C' 3)
-- 2
computeDistance :: Location -> Location -> Int
computeDistance (Location col1 row1) (Location col2 row2) =
  max (abs (ord col1 - ord col2)) (abs (row1 - row2))

-- | Compute feedback of a guessing.
-- Compute the number of exactly located, 1 space away and 2 spaces away
-- from a guessing.
-- Feedback rule:
-- - Exactly located: guess location exactly located at a target location
-- - 1 space away: guess location exactly 1 space away from a target location
-- - 2 spaces away: guess location exactly 2 spaces away from a target
--   location
-- - Otherwise: distance over 2 not considered.
--
-- Parameter:
-- * [Location]: Target combination for comparison.
-- * [Location]: Guessed combination.
--
-- Return:
-- * (Int, Int, Int): A tuple containing (exactly located count, 1 space
--   away count, 2 spaces away count).
--
-- Example:
-- > feedback [Location 'A' 1, Location 'B' 1, Location 'C' 3]
--   [Location 'A' 1, Location 'A' 2, Location 'A' 3]
-- (1, 1, 1)
feedback :: [Location] -> [Location] -> (Int, Int, Int)
feedback targets = foldl' updateFeedback (0, 0, 0)
  where
    updateFeedback :: (Int, Int, Int) -> Location -> (Int, Int, Int)
    updateFeedback (numLocated, numOneSpace, numTwoSpace) guessLocation =
      case minimum (map (computeDistance guessLocation) targets) of
        -- Search the min distance to all targets.
        0 -> (numLocated + 1, numOneSpace, numTwoSpace)
        1 -> (numLocated, numOneSpace + 1, numTwoSpace)
        2 -> (numLocated, numOneSpace, numTwoSpace + 1)
        _ -> (numLocated, numOneSpace, numTwoSpace)

-- | List all valid locations.
-- The range is col 'A' to 'H', row 1 to 4.
--
-- Return:
-- * [Location]: All valid locations.
allLocations :: [Location]
allLocations = [Location col row | col <- ['A'..'H'], row <- [1..4]]

-- | List all possible guess combinations.
-- Each guess is a possible answer. Use ordered guess for avoiding
-- duplicates.
--
-- Return:
-- * [[Location]]: All possible combinations.
allGuesses :: [[Location]]
allGuesses = [[g1, g2, g3]
             | (i, g1) <- zip [0..] allLocations
             -- Make sure to select in order (i < j < k)
             , (j, g2) <- zip [0..] allLocations, i < j
             , (k, g3) <- zip [0..] allLocations, j < k]

-- | Generate first guess and game state (all possible guesses).
-- Reason of choosing A3, D1, H3:
-- 1. Maximize effect of (0,0,0) feedback, which exclude almost 50%
--    unlikely guesses.
-- 2. Minimize overlap of influence areas.
-- 3. Break symmetry to reduce information redundancy.
--
-- Return:
-- * ([Location], GameState): A tuple containing the initial guess (3
--   locations) and initial game state (all possible target locations).
initialGuess :: ([Location], GameState)
initialGuess = ([Location 'A' 3, Location 'D' 1, Location 'H' 3],
                allGuesses)

-- | Compute score of a guess.
-- Use minimax strategy to compute score:
-- 1. Compute feedback for each candidate
-- 2. Group candidates by feedback
-- 3. Use Σ(count(f)^2) / T to compute score, where f is feedback,
--    count(f) is feedback occurrences.
-- 4. Return sum of square of count of feedback result.
--
-- Parameter:
-- * [Location]: guess combination for computing score.
-- * [[Location]]: candidate combinations list.
--
-- Return:
-- * Int: Score of this guess.
computeScore :: [Location] -> [[Location]] -> Int
computeScore guess candidates =
  let feedbackResult = map (`feedback` guess) candidates
      -- Count each feedback occurrences.
      feedbackMap = Map.fromListWith (+) [(fb, 1) | fb <- feedbackResult]
  in sum [count * count | count <- Map.elems feedbackMap]

-- | Select best guess from candidate guesses.
-- Use computeScore to score all candidate combinations, and select the
-- lowest as next guess.
--
-- Parameter:
-- * [[Location]] - candidate combinations list to choose.
--
-- Return:
-- * [Location]: Best guess combination.
selectBest :: [[Location]] -> [Location]
selectBest candidates = fst bestGuess
  where
    -- | Compute score for all candidate guesses.
    guessScore :: [([Location], Int)]
    guessScore = [(guess, computeScore guess candidates)
                 | guess <- candidates]
    -- | Select the lowest guess score.
    bestGuess :: ([Location], Int)
    bestGuess = minimumBy (comparing snd) guessScore

-- | Generate next best guess based on feedback.
-- Use feedback to filter candidate guesses, and select guess with lowest
-- score.
--
-- Parameter:
-- * ([Location], GameState): A tuple contains previous guess and game
--   state.
-- * (Int, Int, Int): The feedback from the previous guess (exactly located,
--   1 space away, 2 spaces away).
--
-- Return:
-- * ([Location], GameState): A tuple contains next guess and game state.
nextGuess :: ([Location], GameState) -> (Int, Int, Int)
             -> ([Location], GameState)
nextGuess (lastGuess, lastState) lastFeedback =
  let newState = [candidate | candidate <- lastState,
                  feedback candidate lastGuess == lastFeedback]
      nextGuess = selectBest newState
  in (nextGuess, newState)
