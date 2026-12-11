{-# LANGUAGE OverloadedStrings #-}

-- | Names in printed expressions must carry their real highlighting kinds
-- (datatype, record, postulate, ...), not the @function@ and
-- @inductiveconstructor@ that Agda's 'AbstractToConcrete' guesses for every
-- defined name and constructor before agda/agda#9012.
module Test.NameKinds (tests) where

import qualified Data.Aeson as JSON
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Char (isSpace)
import Data.Foldable (toList)
import Data.List (groupBy)
import Data.Function (on)
import System.FilePath ((</>))
import Test.Hover (copyTree)
import Test.LSP (runIOTCM, withTempDir)
import Test.OtherFile (initializationOptions, runSessionWithOptionsIn)
import Test.Render.Trees (Labelled, inlines)
import Test.Tasty
import Test.Tasty.HUnit

tests :: FilePath -> TestTree
tests alsPath =
  testGroup
    "Name kinds"
    [ testCase "goal types label names with their real kinds" $ do
        responses <- load alsPath "als-test-name-kinds-goal" "NameKinds.agda"
        fmap nameRuns (allGoals responses)
          @?= [ [ ("S", ["record"]),
                  ("Stream", ["record"]),
                  ("D", ["datatype"]),
                  ("D", ["datatype"]),
                  ("R", ["record"]),
                  ("P", ["postulate"]),
                  ("cons", ["coinductiveconstructor"]),
                  ("≡", ["datatype", "operator"]),
                  ("cons", ["coinductiveconstructor"]),
                  ("d0", ["inductiveconstructor"]),
                  ("∷", ["coinductiveconstructor", "operator"]),
                  ("≡", ["datatype", "operator"]),
                  ("d0", ["inductiveconstructor"]),
                  ("∷", ["coinductiveconstructor", "operator"])
                ]
              ]
    ]

-- | Loads the fixture of that name, from test/data/NameKinds, in a fresh
-- session. Returns the responses to the load.
load :: FilePath -> String -> FilePath -> IO [JSON.Value]
load alsPath name fixture = withTempDir name $ \dir -> do
  copyTree ("test" </> "data" </> "NameKinds") dir
  let file = dir </> fixture
      cmd = "IOTCM " ++ show file ++ " NonInteractive Direct( Cmd_load " ++ show file ++ " [] )"
  runSessionWithOptionsIn alsPath dir (initializationOptions []) (runIOTCM cmd)

-- | The text of each goal of the all-goals view
allGoals :: [JSON.Value] -> [Labelled]
allGoals responses =
  [ labelled text
  | JSON.Object response <- responses,
    KeyMap.lookup "tag" response == Just "ResponseDisplayInfo",
    Just (JSON.Object info) <- [KeyMap.lookup "contents" response],
    KeyMap.lookup "tag" info == Just "DisplayInfoAllGoalsWarnings",
    Just (JSON.Array contents) <- [KeyMap.lookup "contents" info],
    (_ : JSON.Array goals : _) <- [toList contents],
    JSON.Object goal <- toList goals,
    Just (JSON.Array block) <- [KeyMap.lookup "contents" goal],
    (text : _) <- [toList block]
  ]

-- | The labelled characters of an Inlines value
labelled :: JSON.Value -> Labelled
labelled = either error id . parseEither inlines

-- | The words of the text that carry a name kind other than @bound@, each
-- with its labels. A word is a run of non-space characters with the same
-- labels.
nameRuns :: Labelled -> [(String, [String])]
nameRuns xs =
  [ (map fst run, labels)
  | run@((c, labels) : _) <- groupBy ((==) `on` key) xs,
    not (isSpace c),
    any (`elem` nameKinds) labels
  ]
  where
    key (c, labels) = (isSpace c, labels)

-- | Agda's names for the name kinds, @bound@ aside
nameKinds :: [String]
nameKinds =
  [ "generalizable",
    "inductiveconstructor",
    "coinductiveconstructor",
    "datatype",
    "field",
    "function",
    "module",
    "postulate",
    "primitive",
    "record",
    "argument",
    "macro"
  ]
