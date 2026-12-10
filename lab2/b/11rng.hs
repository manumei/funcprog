random :: [Integer]
random = gen 2773639
  where
    gen x = x : gen ((25214903917 * x + 11) `mod` 2 ^ 45)