-- merge two sorted infinite lists into one sorted list without duplicates
union :: [Integer] -> [Integer] -> [Integer]
union (x : xs) (y : ys)
  | x < y = x : union xs (y : ys)
  | x > y = y : union (x : xs) ys
  | otherwise = x : union xs ys

-- merge infinitely many sorted lists, given that their first elements increase
-- x is smaller than everything in later rows, so it can be output before looking at them
-- the union will take each x from the first list and append until the head of the next list is smaller
-- then it appends the head of the next list and shifts to the next smallest elements in the lists (by calling union with the head)
unionAll :: [[Integer]] -> [Integer]
unionAll ((x : xs) : rest) = x : union xs (unionAll rest)

minus :: [Integer] -> [Integer] -> [Integer]
-- xs is the list of total numbers to try
-- ys is the list of numbers to exclude from xs
minus (x : xs) (y : ys)
  | x < y = x : minus xs (y : ys) -- keep x, since y is the smallest element of ys, x cannot appear later
  | x > y = minus (x : xs) ys -- y fell behind, skip to the next exclude element
  | otherwise = minus xs ys -- x is excluded! drop it

-- for the exclusions, "iterate" i
-- when i=1, start at 4 (1 + 1 + 2*1*1), step is 3 (2*1+1)
-- when i=2, start at 12 (2 + 2 + 2*2*2), step is 5 (2*2+1)
-- etc.
primes :: [Integer]
primes = 2 : map (\m -> 2 * m + 1) (minus [1 ..] excluded)
  where
    -- start is 2 * i * (i + 1) for each i, step is 2 * i + 1
    excluded = unionAll [[2 * i * (i + 1), 2 * i * (i + 1) + 2 * i + 1 ..] | i <- [1 ..]]