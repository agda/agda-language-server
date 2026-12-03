{-# LANGUAGE CPP #-}
{-# LANGUAGE ViewPatterns #-}

-- | Rendering tests (#73).
--
-- Each test checks one property: for a concrete syntax tree @t@, the
-- plain text of ALS's @render t@ is the same as Agda's own @prettyShow t@,
-- up to whitespace. The layout is the client's job; the text must match.
--
-- The coverage is partial: it has only the renderer cases that changed
-- from Agda 2.8.0 to 2.9.0, and assumes that the rest renders correctly.
-- Covering the rest of the renderer with the same property is planned.
module Test.Render (tests) where

import Test.Tasty

#if MIN_VERSION_Agda(2,9,0)
import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Foldable (toList)
import qualified Data.Text as Text
import System.FilePath (dropExtension, (</>))
import Test.Hover (copyTree, runSessionIn)
import Test.LSP (runIOTCM, withTempDir)
import Agda.Syntax.Abstract.Name (mkName_)
import Agda.Syntax.Common (NameId (..), defaultNamedArg, noPlaceholder)
import Agda.Syntax.Common.Aspect (Aspect, Aspects (..))
import qualified Agda.Syntax.Common.Aspect as Asp
import Agda.Syntax.Common.Pretty (Pretty, prettyShow)
import Agda.Syntax.Concrete
import Agda.Syntax.Concrete.Pretty ()
import Agda.Syntax.Parser (exprParser, moduleParser, parse, parseFile, runPMIO)
import Agda.Syntax.Position (RangeFile (RangeFile), noRange)
import Agda.Syntax.TopLevelModuleName.Boot (noModuleNameHash)
import Agda.Utils.FileName (absolute)
import Data.List.NonEmpty (NonEmpty ((:|)))
import Agda.Utils.Null (empty)
import qualified Agda.Utils.Set1 as Set1
import Render (Render, render, toPlainText)
import Test.Tasty.HUnit
#endif

tests :: FilePath -> TestTree
#if MIN_VERSION_Agda(2,9,0)
tests alsPath =
  testGroup
    "Render"
    [ testGroup "Real sessions" (map (sessionCase alsPath) fixtures),
      testCase "open import with arguments" $ do
        d <- importDecl
        agrees d "open import M a",
      testCase "open import with an as name" $ do
        Import open kw x _ dir <- importDecl
        n <- nameOf "N"
        agrees (Import open kw x (Left (AsName n noRange)) dir) "open import M as N",
      testCase "open with arguments" $ do
        ds <- parseDecls "open M a"
        case ds of
          [Private _ _ [d@ModuleMacro {}]] -> agrees d "open M a"
          _ -> assertFailure ("not one inserted module macro: " ++ show (length ds)),
      testCase "open module" $ do
        d <- oneDecl "open module X = M"
        agrees d "open module X = M",
      testCase "dot pattern" $ do
        ds <- parseDecls "f : A → A\nf .x = x"
        case ds of
          [_, d] -> agrees d "f .x = x"
          _ -> assertFailure ("not two declarations: " ++ show (length ds)),
      testCase "ETA_EQUALITY pragma" $ do
        d <- oneDecl "{-# ETA_EQUALITY #-}"
        agrees d "{-# ETA_EQUALITY #-}",
      testCase "sharp cohesion" $ do
        e <- parseExpr "(@♯ x : A) → A"
        agrees e "(@♯ x : A) → A",
      testCase "highlighted expression" $ do
        e <- parseExpr "f x"
        agrees (Highlighted empty e) "f x",
      testCase "known operator application with an aspect" $ do
        e <- knownOpApp (Just (Asp.Name (Just Asp.Function) True))
        agrees e "x + y",
      testCase "known operator application without an aspect" $ do
        e <- knownOpApp Nothing
        agrees e "x + y",
      testCase "do block" $ do
        e <- parseExpr "do x"
        agrees e "do x",
      testCase "qualified do block" $ do
        e <- parseExpr "M.do x"
        agrees e "M.do x",
      testCase "idiom brackets" $ do
        e <- parseExpr "(| f x |)"
        agrees e "⦇ f x ⦈",
      testCase "qualified idiom brackets" $ do
        e <- parseExpr "M.(| f x |)"
        agrees e "M.⦇ f x ⦈",
      testCase "quantity 0" $ do
        e <- parseExpr "(@0 x : A) → A"
        agrees e "(@0 x : A) → A",
      testCase "erased quantity" $ do
        e <- parseExpr "(@erased x : A) → A"
        agrees e "(@erased x : A) → A",
      testCase "function clause" $ do
        d <- clauseOf "f : A → A\nf x = x"
        agrees d "f x = x",
      testCase "function clause with a modality" $ do
        d <- clauseOf "@0 f : A → A\n@0 f x = x"
        agrees d "@0 f x = x",
      testCase "function clause with a polarity" $ do
        d <- clauseOf "@++ f : A → A\n@++ f x = x"
        agrees d "@++ f x = x",
      testCase "rewrite in a typed binder" $ do
        e <- parseExpr "(@rewrite p : x ≡ y) → A"
        agrees e "(@rewrite p : x ≡ y) → A",
      testCase "rewrite in a hidden domain-free binder" $ do
        e <- parseExpr "λ {@rewrite p} → p"
        agrees e "λ {@rewrite p} → p",
      -- Agda adds no parentheses for @rewrite alone
      testCase "rewrite in a visible domain-free binder" $ do
        e <- parseExpr "λ (@rewrite p) → p"
        agrees e "λ @rewrite p → p"
    ]

-- | Asserts Agda's text first, so a failure shows whether the snippet has
-- the feature, then that ALS's text is the same.
agrees :: (Render a, Pretty a) => a -> String -> Assertion
agrees t expected = do
  normalize (prettyShow t) @?= expected
  normalize (toPlainText (render t)) @?= expected
  where
    normalize = unwords . words

-- | The declarations inside @module M where@, followed by the lines of
-- the snippet
parseDecls :: String -> IO [Declaration]
parseDecls src = do
  path <- absolute "M.agda"
  let file = RangeFile path Nothing
  (result, _warnings) <- runPMIO $ parseFile False moduleParser file ("module M where\n\n" ++ src ++ "\n")
  case result of
    Left err -> assertFailure ("parse error: " ++ prettyShow err)
    Right (((Mod _ _ [Module _ _ _ _ ds], _attrs), _fileType)) -> return ds
    Right _ -> assertFailure "not one top-level module"

oneDecl :: String -> IO Declaration
oneDecl src = do
  ds <- parseDecls src
  case ds of
    [d] -> return d
    _ -> assertFailure ("not one declaration: " ++ show (length ds))

parseExpr :: String -> IO Expr
parseExpr src = do
  (result, _warnings) <- runPMIO $ parse exprParser src
  case result of
    Left err -> assertFailure ("parse error: " ++ prettyShow err)
    Right (e, _attrs) -> return e

-- | The clause of a type signature followed by one clause
clauseOf :: String -> IO Declaration
clauseOf src = do
  ds <- parseDecls src
  case ds of
    [_, d@FunClause {}] -> return d
    _ -> assertFailure ("not a signature and a clause: " ++ show (length ds))

importDecl :: IO Declaration
importDecl = do
  d <- oneDecl "open import M a"
  case d of
    Import _ _ _ (Right _) _ -> return d
    _ -> assertFailure "not an import with arguments"

nameOf :: String -> IO Name
nameOf s = do
  e <- parseExpr s
  case e of
    Ident (QName n) -> return n
    _ -> assertFailure ("not an unqualified name: " ++ s)

-- | @x + y@ as the type checker gives it back: 'KnownOpApp' is built only
-- when abstract syntax is turned back into concrete syntax
knownOpApp :: Maybe Aspect -> IO Expr
knownOpApp asp = do
  op <- parseExpr "_+_"
  x <- parseExpr "x"
  y <- parseExpr "y"
  case op of
    Ident q@(QName n) ->
      return $
        KnownOpApp
          empty {aspect = asp}
          noRange
          q
          (Set1.singleton (mkName_ (NameId 0 noModuleNameHash) (prettyShow n)))
          (arg x :| [arg y])
    _ -> assertFailure "not an unqualified operator"
  where
    arg = defaultNamedArg . noPlaceholder . Ordinary

-- | The fixtures under test/data/Render/fixtures that the real-session
-- tests load, each with its commands in test/data/Render/commands
fixtures :: [FilePath]
fixtures =
  [ "LaterPrims.agda",
    "Issue3072.agda",
    "SharedDefinitions.agda",
    "Issue5989/Import.agda",
    "Issue857.agda",
    "Issue4570.agda",
    "Issue2726.agda",
    "Issue2640.agda",
    "Issue4881a.agda",
    "Issue2368.agda",
    "LockInteractionPoint.agda",
    "Issue2028-where.agda"
  ]

-- | Loads the fixture in ALS, sends its commands, and checks that the plain
-- text of every rendered item is Agda's raw text for it, up to whitespace.
-- The load must not fail, or nothing would be checked. Later commands may
-- fail: some name things that are not in scope, and render nothing.
sessionCase :: FilePath -> FilePath -> TestTree
sessionCase alsPath fixture = testCase fixture $ do
  commands <-
    JSON.eitherDecodeFileStrict ("test" </> "data" </> "Render" </> "commands" </> dropExtension fixture ++ ".json")
      >>= either (assertFailure . ("bad commands file: " ++)) return
  withTempDir ("als-test-render-" ++ map slash fixture) $ \dir -> do
    copyTree ("test" </> "data" </> "Render" </> "fixtures") dir
    let file = dir </> fixture
        iotcm cmd = "IOTCM " ++ show file ++ " NonInteractive Direct( " ++ cmd ++ " )"
        load = "Cmd_load " ++ show file ++ " [\"--no-libraries\", \"-i\", " ++ show dir ++ "]"
    (loaded, answers) <- runSessionIn alsPath dir $ do
      loaded <- runIOTCM (iotcm load)
      answers <- mapM (runIOTCM . iotcm) (commands :: [String])
      return (loaded, concat answers)
    errors loaded @?= []
    let items = concatMap renderedItems (loaded ++ answers)
    map (normalize . fst) items @?= map (normalize . snd) items
  where
    slash '/' = '-'
    slash c = c
    normalize = unwords . words

-- | The errors in 'ResponseDisplayInfo' responses
errors :: [JSON.Value] -> [String]
errors responses =
  [ Text.unpack e
  | Just info <- map displayInfo responses,
    Just (JSON.String e) <- [field "DisplayInfoError" info]
  ]

-- | The plain text and the raw text of every item that has both, in the
-- 'ResponseDisplayInfo' responses
renderedItems :: JSON.Value -> [(String, String)]
renderedItems response = case displayInfo response of
  Nothing -> []
  Just info ->
    concat
      [ [ item
        | Just (JSON.Array (toList -> [_, JSON.Array blocks])) <- [field "DisplayInfoGeneric" info],
          Just item <- map block (toList blocks)
        ],
        [ item
        | Just (JSON.Array (toList -> [_, JSON.Array goals, JSON.Array metas, _, _])) <- [field "DisplayInfoAllGoalsWarnings" info],
          Just item <- map block (toList goals ++ toList metas)
        ],
        [ item
        | tag <- ["DisplayInfoCurrentGoal", "DisplayInfoInferredType"],
          Just b <- [field tag info],
          Just item <- [block b]
        ]
      ]
  where
    block b = case (tagOf b, contentsOf b) of
      (Just "Labeled", Just (JSON.Array (toList -> (inlines : JSON.String raw : _)))) -> Just (plainText inlines, Text.unpack raw)
      (Just "Unlabeled", Just (JSON.Array (toList -> (inlines : JSON.String raw : _)))) -> Just (plainText inlines, Text.unpack raw)
      _ -> Nothing

-- | The 'IR.DisplayInfo' of a 'ResponseDisplayInfo' response
displayInfo :: JSON.Value -> Maybe JSON.Value
displayInfo response
  | tagOf response == Just "ResponseDisplayInfo" = contentsOf response
  | otherwise = Nothing

-- | The contents of a value with the given constructor tag
field :: Text.Text -> JSON.Value -> Maybe JSON.Value
field tag v
  | tagOf v == Just tag = contentsOf v
  | otherwise = Nothing

tagOf :: JSON.Value -> Maybe Text.Text
tagOf (JSON.Object o) | Just (JSON.String t) <- KeyMap.lookup "tag" o = Just t
tagOf _ = Nothing

contentsOf :: JSON.Value -> Maybe JSON.Value
contentsOf (JSON.Object o) = KeyMap.lookup "contents" o
contentsOf _ = Nothing

-- | 'Render.RichText.toPlainText' over the JSON of 'Inlines'
plainText :: JSON.Value -> String
plainText (JSON.Array xs) = concatMap inline (toList xs)
  where
    inline x = case (tagOf x, contentsOf x) of
      (Just "Icon", Just (JSON.Array (toList -> (JSON.String s : _)))) -> Text.unpack s
      (Just "Text", Just (JSON.Array (toList -> (JSON.String s : _)))) -> Text.unpack s
      (Just "Link", Just (JSON.Array (toList -> [_, ys, _]))) -> plainText ys
      (Just "Hole", Just (JSON.Number i)) -> "?" ++ show (round i :: Integer)
      (Just "Horz", Just (JSON.Array ys)) -> unwords (map plainText (toList ys))
      (Just "Vert", Just (JSON.Array ys)) -> unlines (map plainText (toList ys))
      (Just "Parn", Just ys) -> "(" ++ plainText ys ++ ")"
      (Just "PrHz", Just (JSON.Array ys)) -> "(" ++ unwords (map plainText (toList ys)) ++ ")"
      _ -> error ("not an inline: " ++ show x)
plainText v = error ("not inlines: " ++ show v)
#else
tests _ = testGroup "Render" []
#endif
