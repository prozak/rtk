module Filter (filterTokens) where

import TreesLexer

-- Appending once is observable even when both parse paths agree.
filterTokens :: [PosToken] -> [PosToken]
filterTokens = map rename
  where
    rename (PosToken p (Tk__ident x)) = PosToken p (Tk__ident (x ++ "x"))
    rename t = t
