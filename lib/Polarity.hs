module Polarity (polarity) where


import Data.Maybe (isNothing, fromMaybe)
import Data.List (transpose)

polarity :: [String] -> ([Int], [Int], [Int], [Int]) -> [String]
type Board = [[Char]]
type Result = [[Maybe Char]]
type Move = [(Int, Int, Char)]
polarity board (left, right, top, bottom) =
  let puzzle = board
      rows = length puzzle
      cols = length (head puzzle)
      emptyResult = replicate rows (replicate cols Nothing)
      pRow = replicate rows 0
      mRow = replicate rows 0
      pCol = replicate cols 0
      mCol = replicate cols 0
      solution = solve puzzle emptyResult 0 rows cols (left, right, top, bottom) pRow mRow pCol mCol
  in maybe [] (map (map (fromMaybe '.'))) solution

solve :: Board -> Result -> Int -> Int -> Int -> ([Int], [Int], [Int], [Int]) -> [Int] -> [Int] -> [Int] -> [Int] -> Maybe Result
solve _ res idx rows cols _ _ _ _ _ | idx == rows * cols = Just res
solve puzzle res idx rows cols constraints@(left, right, top, bottom) pRow mRow pCol mCol =
  let (r, c) = divMod idx cols
  in case res !! r !! c of
       Just _ -> solve puzzle res (idx + 1) rows cols constraints pRow mRow pCol mCol
       Nothing ->
         let cell = puzzle !! r !! c
             moves = case cell of
               'L' | c + 1 < cols, puzzle !! r !! (c + 1) == 'R', isNothing (res !! r !! (c + 1)) ->
                 [ [(r, c, '+'), (r, c + 1, '-')], [(r, c, '-'), (r, c + 1, '+')], [(r, c, 'X'), (r, c + 1, 'X')] ]
               'T' | r + 1 < rows, puzzle !! (r + 1) !! c == 'B', isNothing (res !! (r + 1) !! c) ->
                 [ [(r, c, '+'), (r + 1, c, '-')], [(r, c, '-'), (r + 1, c, '+')], [(r, c, 'X'), (r + 1, c, 'X')] ]
               _ -> []
         in tryMoves moves puzzle res idx rows cols constraints pRow mRow pCol mCol

tryMoves :: [Move] -> Board -> Result -> Int -> Int -> Int -> ([Int], [Int], [Int], [Int]) -> [Int] -> [Int] -> [Int] -> [Int] -> Maybe Result
tryMoves [] _ _ _ _ _ _ _ _ _ _ = Nothing
tryMoves (move:moves) puzzle res idx rows cols constraints pRow mRow pCol mCol
  | not (checkAdjacency res move rows cols) = tryMoves moves puzzle res idx rows cols constraints pRow mRow pCol mCol
  | otherwise =
      let newRes = applyMove res move
          (pRow', mRow', pCol', mCol') = updateCounters move pRow mRow pCol mCol
      in if vConstraints newRes constraints pRow' mRow' pCol' mCol'
         then tryMoves moves puzzle res idx rows cols constraints pRow mRow pCol mCol
         else case solve puzzle newRes (idx + 1) rows cols constraints pRow' mRow' pCol' mCol' of
                Just result -> Just result
                Nothing -> tryMoves moves puzzle res idx rows cols constraints pRow mRow pCol mCol

applyMove :: Result -> Move -> Result
applyMove res move = foldl (\acc (r, c, val) -> update acc r c (Just val)) res move

update :: [[a]] -> Int -> Int -> a -> [[a]]
update grid r c val = 
  take r grid ++
  [take c (grid !! r) ++ [val] ++ drop (c + 1) (grid !! r)] ++
  drop (r + 1) grid

checkAdjacency :: Result -> Move -> Int -> Int -> Bool
checkAdjacency res move rows cols = all valid move
  where
    valid (r, c, ch)
      | ch == '+' || ch == '-' = all (checkDir ch) [(-1,0),(1,0),(0,-1),(0,1)]
      | otherwise = True
      where
        checkDir s (dr, dc) =
          let r' = r + dr
              c' = c + dc
          in r' < 0 || r' >= rows || c' < 0 || c' >= cols || res !! r' !! c' /= Just s

updateCounters :: Move -> [Int] -> [Int] -> [Int] -> [Int] -> ([Int], [Int], [Int], [Int])
updateCounters move pRow mRow pCol mCol = foldl update (pRow, mRow, pCol, mCol) move
  where
    update (pr, mr, pc, mc) (r, c, val) = case val of
      '+' -> (inc pr r, mr, inc pc c, mc)
      '-' -> (pr, inc mr r, pc, inc mc c)
      _   -> (pr, mr, pc, mc)
    inc xs i = take i xs ++ [xs !! i + 1] ++ drop (i + 1) xs

vConstraints :: Result -> ([Int], [Int], [Int], [Int]) -> [Int] -> [Int] -> [Int] -> [Int] -> Bool
vConstraints res (left, right, top, bottom) pRow mRow pCol mCol =
  let rowsCheck = any (rowConstraint left right) (zip3 res pRow mRow)
      colsCheck = any (colConstraint top bottom) (zip3 (transpose res) pCol mCol)
  in rowsCheck || colsCheck
  where
    rowConstraint l r (row, p, m) =
      let unknown = length (filter isNothing row)
      in constraintViolated (l !! index) p unknown || constraintViolated (r !! index) m unknown
      where index = fromMaybe 0 $ lookup row (zip res [0..])

    colConstraint t b (col, p, m) =
      let unknown = length (filter isNothing col)
      in constraintViolated (t !! index) p unknown || constraintViolated (b !! index) m unknown
      where index = fromMaybe 0 $ lookup col (zip (transpose res) [0..])

    constraintViolated expected actual unknown
      | expected == -1 = False
      | actual > expected = True
      | actual + unknown < expected = True
      | otherwise = False
         



