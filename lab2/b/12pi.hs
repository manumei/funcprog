import Data.Char (digitToInt)
import Data.List (isPrefixOf, tails)

-- Infinite list of decimal digits of pi: 3,1,4,1,5,9,...
piDigits :: [Integer]
piDigits = digits 1 0 1 1 3 3
  where
    digits q r t k n l
      | 4 * q + r - t < n * t =
          -- We can safely emit digit n
          n : digits (10 * q) (10 * (r - n * t)) t k n' l
      | otherwise =
          -- Need to refine the approximation first
          digits (q * k) ((2 * q + r) * l) (t * l) (k + 1) n'' (l + 2)
      where
        n' = (10 * (3 * q + r)) `div` t - 10 * n
        n'' = (q * (7 * k + 2) + r * l) `div` (t * l)

-- To search for a specific number:
-- Take the number as a list of its digits (ds)
-- Take the pi digits tails shifted index by index
-- So [3,1,4,1,5,9], [1,4,1,5,9], [4,1,5,9], etc.
-- Pair index 'i' with the shifted tails, so (0,[3,1,4,1,5,9]), (1,[1,4,1,5,9]), (2,[4,1,5,9]), etc. (zip)
-- Check when ds is a prefix of the tail, when match, then it's at position i
-- The number is then found at the i+len(ds)'th position (example, 123456, 45 is found at the 3+2 = 5th digit)
-- Once I can find a given n, just use the function for every number from 0 to n, and take the max of its values (furthest to find)

neededPiDigits :: Int -> Int
neededPiDigits n = maximum [firstNum m | m <- [0 .. n]]
  where
    firstNum :: Int -> Int
    firstNum m = head [i + length ds | (i, rest) <- zip [0 ..] (tails piDigits), isPrefixOf ds rest]
      where
        ds = digitsOf m

    digitsOf :: Int -> [Integer]
    digitsOf k = map (toInteger . digitToInt) (show k)