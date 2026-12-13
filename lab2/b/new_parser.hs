import Data.Char
import Debug

{- parser for the grammar:
    E  -> T E'
    E' -> + T E' | - T E' | <empty string>
    T  -> F T'
    T' -> * F T' | / F T' | % F T' | <empty string>
    F  -> ( E ) | <integer>
-}

type Token  = String
type Tokens = [String]

lexer :: String -> Tokens
lexer [] = []
lexer str@(c:cs)
  | elem c "\n\t "   = lexer cs
  | elem c "+-*/%()^" = [c] : lexer cs
  | isDigit c        = takeWhile isDigit str : lexer (dropWhile isDigit str)
  | otherwise        = abort $ printf "illegal character '%c' found." c

-- E -> T E' : value of the first T becomes starting accumulator for E'
parseE :: Tokens -> (Integer, Tokens)
parseE = parseE' . parseT

-- E' : accumulator is the value of everything to the left so far
parseE' :: (Integer, Tokens) -> (Integer, Tokens)
parseE' (acc, "+":toks) = let (v, rest) = parseT toks in parseE' (acc + v, rest)
parseE' (acc, "-":toks) = let (v, rest) = parseT toks in parseE' (acc - v, rest)
parseE' (acc, toks)     = (acc, toks)                -- <empty string>: done

-- T -> F T' (also call ParseP insteadf of T now for exp)
parseT :: Tokens -> (Integer, Tokens)
parseT = parseT' . parseP

parseT' :: (Integer, Tokens) -> (Integer, Tokens)
parseT' (acc, "*":toks) = let (v, rest) = parseP toks in parseT' (acc * v, rest)
parseT' (acc, "/":toks) = let (v, rest) = parseP toks in parseT' (acc `div` v, rest)
parseT' (acc, "%":toks) = let (v, rest) = parseP toks in parseT' (acc `mod` v, rest)
parseT' (acc, toks)     = (acc, toks)

-- F -> ( E ) | <integer>
parseF :: Tokens -> (Integer, Tokens)
parseF [] = abort "error: unexpected end of input."
-- work with negative numbers, negate from the Prelude, and parse the rest 
parseF ("-":toks) = let (v, rest) = parseF toks in (negate v, rest)
parseF ("(":toks) = case parseE toks of
  (v, ")":rest) -> (v, rest)                         -- the matching ')' must come next
  _             -> abort "error: expected ')'."
parseF (tok:toks)
  | isDigit (head tok) = (read tok, toks)
  | otherwise          = abort $ printf "Error, unexpected '%s'." tok

-- P -> F ^ P | F (right-associative exp, parse recursively)
parseP :: Tokens -> (Integer, Tokens)
parseP toks = case parseF toks of
  (base, "^":rest) -> let (e, rest') = parseP rest in (base ^ e, rest')
  (base, rest)     -> (base, rest)            -- no ^ follows: just the factor

-- not throwing errors with trailing unneeded chars (test 8 implies it should work anyway) 
evalParser :: String -> Integer
evalParser str = fst (parseE (lexer str))