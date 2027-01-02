{-# LANGUAGE QuasiQuotes #-}
-- | Haskell fragments built with the generated Haskell grammar.
module HaskellSource (typeName, listAlias, renderInline) where

import HaskellLexer (PosToken(..), Token(..), scanTokens)
import HaskellParser (TopDecl, TyCon(TypeName), rtkNoPos)
import HaskellPP (PpItem(PpTok), layTopDecl)
import HaskellQQ (topDecl)

-- Splicing bypasses the quote's lexer. Require exactly one constructor
-- identifier, including the check that no whitespace or comments vanished.
typeName :: String -> Maybe TyCon
typeName s = case scanTokens s of
    Right [PosToken _ (Tk__conid n), PosToken _ EndOfFile]
        | n == s -> Just (TypeName rtkNoPos n)
    _ -> Nothing

listAlias :: TyCon -> TyCon -> TopDecl
listAlias lhs item = [topDecl| type $TyCon:lhs = [$TyCon:item] |]

-- Keep GenAST's single-line spelling. The block printer exposes the actual
-- token boundaries, so we can attach brackets without editing token text.
renderInline :: TopDecl -> String
renderInline decl = joinTokens False [s | PpTok s <- layTopDecl decl, not (null s)]
  where
    joinTokens _ [] = ""
    joinTokens space (s:ss) =
        [' ' | space && s /= "]"] ++ s ++ joinTokens (s /= "[") ss
