-- Math Logic:
-- Calculate the full sum first (linear)
-- Iterate the list once (linear), and keep a running left side sum
-- Compare at every point, left side vs right side (right side = total - left side - current)

equilibriumPoints :: [Integer] -> [Int]
equilibriumPoints xs = walk 0 0 xs
  where
    total = sum xs
    walk _ _ [] = [] -- recurse until list is over (empty)
    walk i left (x : rest)
      | left == right = i : walk (i + 1) (left + x) rest -- eqpoint: get the index and keep going
      | otherwise = walk (i + 1) (left + x) rest
      where
        right = total - left - x