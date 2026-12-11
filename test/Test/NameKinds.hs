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
import qualified Data.Text as Text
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
              ],
      testCase "names not in scope label with their real kinds" $ do
        responses <- load alsPath "als-test-name-kinds-out-of-scope" "OutOfScope.agda"
        fmap nameRuns (allGoals responses)
          @?= [ [ ("Hidden.D", ["datatype"]),
                  ("Hidden.R", ["record"]),
                  ("Hidden.P", ["postulate"]),
                  ("Hidden.S", ["record"]),
                  ("g", ["postulate"])
                ],
                [("Q", ["postulate"]), ("Hidden.cons", ["coinductiveconstructor"])]
              ],
      testCase "boundaries label names with their real kinds" $ do
        responses <- goalType alsPath "als-test-name-kinds-boundary" "Boundary.agda"
        fmap nameRuns (section "Boundary" responses)
          @?= [ [("i0", ["inductiveconstructor"]), ("R", ["record"])],
                [("i1", ["inductiveconstructor"]), ("R", ["record"])]
              ],
      testCase "goal constraints label names with their real kinds" $ do
        responses <- goalType alsPath "als-test-name-kinds-constraints" "GoalConstraints.agda"
        concatMap nameRuns (section "Constraints" responses)
          @?= [ ("D", ["datatype"]),
                ("cong", ["postulate"]),
                ("Nat", ["datatype"]),
                ("apply", ["function"]),
                ("Nat", ["datatype"]),
                ("refl", ["postulate"]),
                ("Nat", ["datatype"])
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

-- | Loads the fixture of that name, from test/data/NameKinds, in a fresh
-- session, and asks for the type and context of its first goal. Returns the
-- responses to that request.
goalType :: FilePath -> String -> FilePath -> IO [JSON.Value]
goalType alsPath name fixture = withTempDir name $ \dir -> do
  copyTree ("test" </> "data" </> "NameKinds") dir
  let file = dir </> fixture
      cmd c = "IOTCM " ++ show file ++ " NonInteractive Direct( " ++ c ++ " )"
  runSessionWithOptionsIn alsPath dir (initializationOptions []) $ do
    _ <- runIOTCM (cmd ("Cmd_load " ++ show file ++ " []"))
    runIOTCM (cmd "Cmd_goal_type_context Normalised 0 noRange \"\"")

-- | The text of each block under the header of that name in the goal-type
-- view, up to the next header. Under "Boundary", only the faces: the
-- context follows them with no header of its own.
section :: String -> [JSON.Value] -> [Labelled]
section header responses =
  [ labelled text
  | JSON.Object response <- responses,
    KeyMap.lookup "tag" response == Just "ResponseDisplayInfo",
    Just (JSON.Object info) <- [KeyMap.lookup "contents" response],
    KeyMap.lookup "tag" info == Just "DisplayInfoGeneric",
    Just (JSON.Array contents) <- [KeyMap.lookup "contents" info],
    [_, JSON.Array blocks] <- [toList contents],
    JSON.Object block <- takeWhile (not . isHeader) (drop 1 (dropWhile (not . isHeaderOf header) (toList blocks))),
    KeyMap.lookup "tag" block == Just "Unlabeled",
    Just (JSON.Array fields) <- [KeyMap.lookup "contents" block],
    (text : JSON.String raw : _) <- [toList fields],
    header /= "Boundary" || "⊢" `Text.isInfixOf` raw
  ]
  where
    isHeader (JSON.Object o) = KeyMap.lookup "tag" o == Just "Header"
    isHeader _ = False
    isHeaderOf h (JSON.Object o) = isHeader (JSON.Object o) && KeyMap.lookup "contents" o == Just (JSON.String (Text.pack h))
    isHeaderOf _ _ = False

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
