-- Logic:
-- It works like GCD: LCP(a,b,c) = LCP(LCP(a,b),c)
-- So break down into a pair a,b and recurse lcp(a,lcp(c,lcp(...))) until lcp(y,z) with the last two elements
commonPrefix :: [String] -> String
commonPrefix strs = foldr1 prefixOfTwo strs

-- to find prefix of two strings, just compare first character, if equal then pop and add it,
-- recurse on the popped lists, now their first characters is the original 2nd, then 3rd, etc. keep going until not equal
prefixOfTwo :: String -> String -> String
prefixOfTwo (a : as) (b : bs)
  | a == b = a : prefixOfTwo as bs
  | otherwise = ""
prefixOfTwo _ _ = ""
