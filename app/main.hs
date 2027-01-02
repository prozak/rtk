import Lexer
import Parser (parse)
import Syntax
import Frontend (cleanGrammarTokens, lexGenerated, parseGeneratedTokens)
import Diagnostics (Diagnostic (..), renderDiagnostic)
import StringLiterals
import Normalize
import GenY
import GenX
import GenQ
import GenPP
import DebugOptions
import qualified Debug as D
import Control.Monad (unless, when)
import Data.Data (Data)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.Maybe (catMaybes, isJust)
import Control.Exception (IOException, evaluate, try)
import System.Directory (createDirectoryIfMissing)
import System.IO (hPutStrLn, stderr)
import System.Exit (exitSuccess, exitWith, ExitCode (ExitFailure))

main :: IO ()
main = do
    -- Parse command-line options
    opts <- parseOptions

    -- Load grammar file
    content <- readFile (grammarFile opts)

    -- --debug-rule: trace one rule through the pipeline, printing only its
    -- representation after each stage. Remember whether it was seen at any
    -- stage so an unknown name can fail the run at the end (catches typos).
    ruleFound <- newIORef False
    let traceRule trace = case debugRule opts of
            Just name -> do
                found <- trace name
                when found $ writeIORef ruleFound True
            Nothing -> return ()

    -- Both lexers consume through EOF before returning Right. Share the
    -- resulting stream between token output, tracing and the parser.
    let frontEnd scan parseTokens display traceTokens = do
            (eTokens, lexTime) <- runStageWith id opts "Lexical Analysis" (scan content)
            tokens <- orDie opts eTokens
            when (debugTokens opts) $ display tokens
            traceRule $ \name -> traceTokens opts name tokens
            when (debugStage opts == Just StageLex) exitAfterDebug

            (eGrammar, parseTime) <- runStage opts "Parsing" (parseTokens tokens)
            g <- orDie opts eGrammar
            return (g, [lexTime, parseTime])
        displayGenerated tokens = do
            D.debugSection opts "LEXER OUTPUT - TOKENS (generated front end)"
            putStrLn $ "Total tokens: " ++ show (length tokens)
            putStrLn ""
            mapM_ print tokens

    (grammar, frontEndTimings) <-
        if useGenerated opts
            then frontEnd lexGenerated parseGeneratedTokens displayGenerated D.traceGeneratedRuleTokens
            else frontEnd scanTokens (fmap cleanGrammarTokens . parse) (D.printTokens opts) D.traceRuleTokens

    when (debugParse opts) $
        D.printParsedGrammar opts grammar

    traceRule $ \name -> D.traceRuleParsed opts name "After Parse" grammar

    when (debugStage opts == Just StageParse)
        exitAfterDebug

    -- Stage 3: String Literal Normalization
    (grammar0, maybeT3) <- runStage opts "String Normalization" $ normalizeStringLiterals grammar

    when (debugStringNorm opts) $
        D.printComparison opts "Before String Normalization" grammar "After String Normalization" grammar0

    traceRule $ \name -> D.traceRuleParsed opts name "After String Normalization" grammar0

    when (debugStage opts == Just StageStringNorm)
        exitAfterDebug

    -- Stage 4: Clause Normalization
    (eGrammar1, maybeT4) <- runStage opts "Clause Normalization" $ normalizeTopLevelClauses grammar0
    grammar1 <- orDie opts eGrammar1

    when (debugClauseNorm opts) $
        D.printNormalGrammar opts "CLAUSE NORMALIZATION OUTPUT" grammar1

    traceRule $ \name -> D.traceRuleNormal opts name "After Clause Normalization" grammar1

    when (debugStage opts == Just StageClauseNorm)
        exitAfterDebug

    -- Stage 5: Constructor Name Filling
    (grammar2, maybeT5) <- runStage opts "Constructor Name Filling" $ fillConstructorNames grammar1

    when (debugConstructors opts) $
        D.printNormalGrammar opts "FINAL GRAMMAR (with Constructor Names)" grammar2

    traceRule $ \name -> D.traceRuleNormal opts name "After Constructor Fill" grammar2

    -- Constructor fill is the last traced stage: a rule that matched nowhere
    -- can only be a typo, so fail the run
    case debugRule opts of
        Just name -> do
            found <- readIORef ruleFound
            when (not found) $ do
                hPutStrLn stderr $
                    "rtk: rule '" ++ name ++ "' was not found at any pipeline stage"
                exitWith (ExitFailure 1)
        Nothing -> return ()

    when (debugStage opts == Just StageFillNames)
        exitAfterDebug

    -- Statistics and Analysis (before code generation)
    when (showStats opts) $
        D.showGrammarStats opts grammar grammar2

    when (analyzeConflicts opts) $
        D.analyzeGrammarConflicts opts grammar2

    when (showRuleGraph opts) $
        D.printRuleGraph opts grammar2

    when (listRules opts) $
        D.printRuleList opts grammar2

    -- Validation
    when (validateGrammar opts) $ do
        valid <- D.runGrammarValidation opts grammar2
        when (not valid) $
            putStrLn "Warning: Grammar has validation issues."

    when (showUnusedRules opts) $
        D.findUnusedRules opts grammar2

    when (checkLeftRecursion opts) $
        D.detectLeftRecursion opts grammar2

    when (suggestShortcuts opts) $
        D.suggestGrammarShortcuts opts grammar2

    -- Expand specific rule if requested
    case expandRule opts of
        Just ruleName -> do
            found <- D.tryShowExpandedRule opts grammar2 ruleName
            unless found $ exitWith (ExitFailure 1)
        Nothing -> return ()

    -- Stage 6: Code Generation
    let grammar_name = getNGrammarName grammar2
        tokenMode = tokenFilter opts

    (eY, maybeT6) <- runStage opts "Parser (Y) Generation" $ genYWithFilter tokenMode grammar2
    y_content <- orDie opts eY

    (eX, maybeT7) <- runStage opts "Lexer (X) Generation" $ genXWithFilter tokenMode grammar2
    x_content <- orDie opts eX

    (eQ, maybeT8) <- runStage opts "QuasiQuoter (Q) Generation" $ genQWithFilter tokenMode grammar2
    q_content <- orDie opts eQ

    -- Optional fifth generator (task 9): the pretty-printer. Generated only
    -- when --generate-pp (or a --debug-pp-spec dump) is requested, so the
    -- default invocation stays byte-for-byte unchanged.
    let ppRequested = generatePp opts || debugPpSpec opts
        ppLayout = if ppLayoutBlock opts then PPBlock else PPFlat
    (mPpContent, maybeT9) <-
        if ppRequested
            then do
                (ePp, t) <- runStage opts "PrettyPrinter (PP) Generation" $ genPPWithFilter tokenMode ppLayout grammar2
                pp <- orDie opts ePp
                return (Just pp, t)
            else return (Nothing, Nothing)

    -- Debug generated specs if requested
    when (debugParserSpec opts) $ do
        D.debugSection opts "GENERATED HAPPY PARSER SPECIFICATION"
        putStrLn y_content

    when (debugLexerSpec opts) $ do
        D.debugSection opts "GENERATED ALEX LEXER SPECIFICATION"
        putStrLn x_content

    when (debugQQSpec opts) $ do
        D.debugSection opts "GENERATED QUASIQUOTER CODE"
        putStrLn q_content

    when (debugPpSpec opts) $ do
        D.debugSection opts "GENERATED PRETTY-PRINTER CODE"
        maybe (return ()) putStrLn mPpContent

    -- Write output files (unless we're only validating). A spec dump still
    -- writes the files; validation alone suppresses them.
    let specDumpRequested = any id [debugParserSpec opts, debugLexerSpec opts, debugQQSpec opts, debugPpSpec opts]
    when (not (validateGrammar opts) || specDumpRequested) $ do
        let dir = outputDir opts
        -- A missing output directory is created on the fly; any remaining
        -- IO failure (no permission, a file where the directory should be)
        -- is rendered as a one-line diagnostic instead of escaping as an
        -- uncaught IOException
        written <- try $ do
            createDirectoryIfMissing True dir
            writeFile (dir ++ "/" ++ grammar_name ++ "Parser.y") y_content
            writeFile (dir ++ "/" ++ grammar_name ++ "Lexer.x") x_content
            writeFile (dir ++ "/" ++ grammar_name ++ "QQ.hs") q_content
            -- --generate-pp adds the fifth artifact; never written otherwise
            when (generatePp opts) $
                maybe (return ()) (writeFile (dir ++ "/" ++ grammar_name ++ "PP.hs")) mPpContent
        case written of
            Left e -> orDie opts $ Left $ Diagnostic Nothing Nothing $
                "cannot write generated files: " ++ show (e :: IOException)
            Right () -> return ()

    -- Show timing profile if requested
    when (profileStages opts) $ do
        let allTimings = catMaybes (frontEndTimings ++ [maybeT3, maybeT4, maybeT5, maybeT6, maybeT7, maybeT8, maybeT9])
        when (not $ null allTimings) $
            D.showTimingInfo opts allTimings

    -- Success message
    when (not $ any id [debugTokens opts, debugParse opts, debugStringNorm opts,
                        debugClauseNorm opts, debugConstructors opts,
                        debugParserSpec opts, debugLexerSpec opts, debugQQSpec opts,
                        debugPpSpec opts,
                        showStats opts, validateGrammar opts,
                        isJust (debugRule opts)]) $ do
        putStrLn $ "Successfully generated files for " ++ grammar_name

-- | Either surface a pipeline diagnostic on stderr and exit 1, or return the
-- value. The grammar file name gives the diagnostic its GNU-style prefix.
orDie :: DebugOptions -> Either Diagnostic a -> IO a
orDie opts (Left d)  = do
    hPutStrLn stderr (renderDiagnostic (grammarFile opts) d)
    exitWith (ExitFailure 1)
orDie _    (Right a) = return a

-- | Run one pure pipeline stage. Under --profile-stages the result is forced
-- to normal form inside the timed window, so the timing reflects the stage
-- that produced the value rather than the stage that first consumed it.
runStage :: Data a => DebugOptions -> String -> a -> IO (a, Maybe D.TimingInfo)
runStage = runStageWith D.deepForce

-- The generated lexer has no Data instance for tokens. Evaluating its
-- Either result already scans the entire input, including late failures.
runStageWith :: (a -> a) -> DebugOptions -> String -> a -> IO (a, Maybe D.TimingInfo)
runStageWith force opts name value
    | profileStages opts = do
        (result, timing) <- D.timed name $ evaluate $ force value
        return (result, Just timing)
    | otherwise = return (value, Nothing)

-- Helper function
exitAfterDebug :: IO ()
exitAfterDebug = do
    putStrLn ""
    putStrLn "Stopped after requested debug stage."
    exitSuccess
