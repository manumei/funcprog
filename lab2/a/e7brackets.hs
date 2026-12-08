-- Logic:
-- Keep a stack and push the latest open bracket type as a close (if '{' push '}')
-- If a closing bracket shows up, check it must match the top of the stack
-- If it doesnt match it: UNBALANCED, if it matches it: pop and continue
-- balanced if when the string finishes, stack is empty

balancedBrackets :: String -> Bool
balancedBrackets str = walk [] str
  where
    walk stack [] = null stack -- string finished: balanced only if nothing is left open
    walk stack (c : cs)
      | c == '(' = walk (')' : stack) cs -- opening bracket: push the closing one we now expect
      | c == '[' = walk (']' : stack) cs
      | c == '{' = walk ('}' : stack) cs
      | c `elem` ")]}" = closeWith c stack cs
      | otherwise = walk stack cs --
    closeWith c (top : rest) cs = c == top && walk rest cs -- matches the top: pop and continue
    closeWith _ [] _ = False -- if no open brackets, a close is unbalanced