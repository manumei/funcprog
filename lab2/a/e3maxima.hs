-- Math Logic: Check if INdex 1 is a local maxima, append if so, move on otherwise
-- But always pop index 0 and recurse to next index 1 (whic is now index 1+i for iteration i)
localMaxima :: [Integer] -> [Integer]
localMaxima (prev : curr : next : rest) -- if it has at least 3 elements, it pattern matches here (prev,curr,next)
  | curr > prev && curr > next = curr : localMaxima (curr : next : rest)
  | otherwise                  = localMaxima (curr : next : rest)
localMaxima _ = [] -- if it has less than 3 elements, it pattern matches here and just finishes, empty list