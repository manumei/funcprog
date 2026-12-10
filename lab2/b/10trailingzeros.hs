-- Idea:
-- Like the Fibonacci trick
-- Two lists: Evens (1+Z(n/2)) and Odds (always 0)
-- Interleave them like the hint said, all the elements from even list fall on the n*2 place in the final list
-- And add 1 to all of them (+1) cause recursive formula is Z(2n) = 1 + Z(n)
-- Base case: Z(0) is 1, so replace first element of the list with 1 (1 : tail)
interleave :: [a] -> [a] -> [a]
interleave (x : xs) ys = x : interleave ys xs

trailingZeros :: [Integer]
trailingZeros = interleave (1 : map (+ 1) (tail trailingZeros)) (repeat 0)