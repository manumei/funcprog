-- Math logic:
-- First element is a record breaker, append it keep track of it as curr_max record breaker
-- Then check next element against curr_max, and curr_max = max(curr_max, curr_elem), keeping track of the biggest record breaker
-- Until the list is empty
recordBreakers :: [Integer] -> [Integer]
recordBreakers [] = [] -- empty list no rbs
recordBreakers (x : xs) = x : walk x xs -- first element is rb
  where
    walk _ [] = []
    walk currMax (y : ys)
      | y > currMax = y : walk y ys -- new record: append it, and it becomes the new currMax
      | otherwise = walk currMax ys -- not a record: skip it, currMax stays the same