pipeline :: [a -> a] -> a -> [a]
pipeline []       x = [x]
pipeline (f : fs) x = x : pipeline fs (f x)