fixpoint :: (Integer -> Integer) -> Integer
fixpoint f = try 0
  where
    try x
      | f x == x = x -- fix point
      | otherwise = try (x + 1) -- next iter