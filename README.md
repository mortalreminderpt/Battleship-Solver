# Battleship Solver (Haskell)

A Haskell module that efficiently solves a simplified Battleship puzzle using **Chebyshev distance feedback** and a **minimax strategy**.
The solver identifies the positions of three hidden ships on a 4×8 grid.

## Overview

* **Board:** 8 columns (`A–H`), 4 rows (`1–4`)
* **Goal:** Find all 3 hidden ship locations
* **Feedback:** `(exact, one-away, two-away)` — based on Chebyshev distance
* **Strategy:**

  1. Use feedback to prune inconsistent candidates
  2. Apply **minimax** scoring to pick the most informative next guess
  3. A carefully chosen first guess (`A3, D1, H3`) maximizes information gain

## Exported API

```haskell
module Proj2
  ( Location        -- data Location = Location Char Int
  , toLocation      -- String -> Maybe Location   e.g. "C1" -> Just (Location 'C' 1)
  , fromLocation    -- Location -> String         e.g. Location 'C' 1 -> "C1"
  , feedback        -- [Location] -> [Location] -> (Int, Int, Int)
  , GameState       -- type GameState = [[Location]]
  , initialGuess    -- ([Location], GameState)
  , nextGuess       -- ([Location], GameState) -> (Int,Int,Int) -> ([Location], GameState)
  ) where
```

## 💡 Example (in GHCi)

```haskell
-- Start the game
let (g0, st0) = initialGuess
-- Suppose the feedback for g0 is (1,1,0)
let (g1, st1) = nextGuess (g0, st0) (1,1,0)
-- Continue feeding new feedback into nextGuess...
```

## How It Works

1. **Feedback Calculation** — For each guess, compute Chebyshev distances to all targets and count (0,1,2) cases.
2. **State Filtering** — Keep only target sets consistent with previous feedback.
3. **Minimax Selection** — For each possible guess, group remaining candidates by feedback and compute:
   [
   \text{score} = \sum (\text{count}(f)^2)
   ]
   The guess with the lowest score is chosen next.

## Project Structure

```
battleship.hs  # Core Haskell implementation
README.md      # Documentation
```
