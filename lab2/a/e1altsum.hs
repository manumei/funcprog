alternatingSum :: [Integer] -> Integer
alternatingSum []       = 0
alternatingSum (x : xs) = x - alternatingSum xs