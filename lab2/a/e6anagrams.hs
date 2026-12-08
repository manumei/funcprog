-- Logic:
-- Anagrams have the same letters, so same lexicographical order
-- Sort the words, make pair (word_sorted, word)
-- Then group the pairs by the word_sorted key, so anagrams are together

import Data.List (groupBy, sort)

anagramGroups :: [String] -> [[String]]
anagramGroups ws = [[w | (_, w) <- grp] | grp <- groups] -- drop the keys
  where
    pairs = [(sort w, w) | w <- ws]
    groups = groupBy sameKey (sort pairs)
    sameKey (key1, _) (key2, _) = key1 == key2