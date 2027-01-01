-- | Offside rule for grammars with explicit braces and semicolon separators.
-- This module only needs base. It can also be compiled alongside a generated
-- parser, independently of the rest of RTK.
module RTKLayout (Kind(..), Config(..), applyLayout) where

-- | Classify real tokens, including the lexer's positioned EOF marker.
data Kind = Introducer | Open | Close | Semi | End | Other
    deriving (Eq, Show)

-- | The three insertion functions copy the position of their argument
-- (the next real token, or EOF) onto a virtual token.
data Config t = Config
    { position :: t -> (Int, Int)
    , classify :: t -> Kind
    , openBrace :: t -> t
    , closeBrace :: t -> t
    , semicolon :: t -> t
    }

data Frame = Explicit | Implicit Int

-- | A keyword followed by a real opening brace leaves the block explicit.
-- Otherwise the first item's column sets the alignment. A new line at that
-- column starts a sibling and a dedent closes as many blocks as necessary.
-- Explicit braces shield outer indentation. Only implicit blocks close at
-- EOF. Errors use the same line:column:message format as the generated lexer.
applyLayout :: Config t -> [t] -> Either String [t]
applyLayout cfg = walk [] 0 []
  where
    kind = classify cfg
    problem t msg = let (line, col) = position cfg t
                    in Left (show line ++ ":" ++ show col ++ ":layout error: " ++ msg)

    -- Accumulate in reverse. Reconsider a dedenting token after each pop,
    -- including after the last pop when it may start an outer sibling.
    walk _ _ _ [] = Left "layout error: missing end-of-input token"
    walk stack prev out input@(t : ts) = case (stack, kind t) of
        (Implicit n : outer, k)
            | k == End || k == Close || (line > prev && col < n) ->
                walk outer prev (closeBrace cfg t : out) input
        (Explicit : _, End) -> problem t "missing '}'"
        ([], End) | null ts -> Right (reverse (t : out))
                  | otherwise -> problem t "tokens after end of input"
        (Explicit : outer, Close) -> walk outer line (t : out) ts
        ([], Close) -> problem t "unmatched '}'"
        (Implicit n : _, k)
            | line > prev && col == n && k /= Semi && not (afterSemi out) ->
                emit stack (semicolon cfg t : out) t ts
        _ -> emit stack out t ts
      where
        (line, col) = position cfg t

    afterSemi (t : _) = kind t == Semi
    afterSemi [] = False

    emit stack out t ts = case kind t of
        Introducer -> start stack (t : out) ts
        Open -> walk (Explicit : stack) line (t : out) ts
        _ -> walk stack line (t : out) ts
      where
        (line, _) = position cfg t

    start _ _ [] = Left "layout error: missing end-of-input token"
    start stack out (t : ts)
        | kind t == Open = emit stack out t ts
        | kind t `elem` [End, Close, Semi] = problem t "expected a block after layout keyword"
        | Implicit n : _ <- stack, col <= n =
            problem t ("expected a block indented past column " ++ show n)
        | otherwise = emit (Implicit col : stack) (openBrace cfg t : out) t ts
      where
        (_, col) = position cfg t
