{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleInstances #-}

module Render.Interaction where

import Agda.Interaction.Base
import Agda.Interaction.Output (OutputConstraint, OutputForm)
import Agda.Syntax.Internal (Blocker (..))
import Agda.TypeChecking.Errors (Verbalize (..))
import Agda.TypeChecking.Monad
import Agda.TypeChecking.Pretty (prettyTCM)
import qualified Agda.Utils.Null as Null
import qualified Data.IntMap as IntMap
import qualified Data.Map as Map
import qualified Data.Set as Set
import Render.Class
import Render.Concrete ()
import Render.Internal ()
import Render.Name ()
import Render.Position ()
import Render.RichText
import Render.TypeChecking ()

--------------------------------------------------------------------------------

-- | OutputForm
instance (Render a, Render b) => Render (OutputForm a b) where
  render form@(OutputForm _ _ unblock _) = renderOutputFormWith (render unblock) form

-- | Like the 'Render' instance, but names the metas that block the constraint
-- as Agda does, which only 'TCM' can look up
renderOutputForm :: (Render a, Render b) => OutputForm a b -> TCM Inlines
renderOutputForm form@(OutputForm _ _ unblock _) = do
  doc <- prettyTCM unblock
  -- 'show' breaks a long blocker into lines: put it back on one line
  pure $ renderOutputFormWith (text (unwords (words (show doc)))) form

-- | Renders an 'OutputForm', given its rendered blocker
renderOutputFormWith :: (Render a, Render b) => Inlines -> OutputForm a b -> Inlines
renderOutputFormWith blocker (OutputForm r pids unblock c) =
  fsep
    [render c, prange r, parensNonEmpty (sep [blockedOn unblock, prPids pids])]
  where
    parensNonEmpty :: Inlines -> Inlines
    parensNonEmpty d
      | Null.null d = mempty
      | otherwise = parens d
    prPids [] = mempty
    prPids [pid] = "belongs to problem" <+> render pid
    prPids pids' =
      "belongs to problems"
        <+> fsep
          (punctuate "," $ fmap render pids')

    comma
      | null pids = mempty
      | otherwise = ","

    blockedOn (UnblockOnAll bs) | Set.null bs = mempty
    blockedOn (UnblockOnAny bs) | Set.null bs = "stuck" <> comma
    blockedOn _ = "blocked on" <+> (blocker <> comma)

    prange rr
      | null s = mempty
      | otherwise = text $ " [ at " ++ s ++ " ]"
      where
        s = show $ render rr

-- | OutputConstraint
instance (Render a, Render b) => Render (OutputConstraint a b) where
  render (OfType name expr) = render name <> " : " <> render expr
  render (JustType name) = "Type " <> render name
  render (JustSort name) = "Sort " <> render name
  render (CmpInType cmp expr name1 name2) =
    render name1
      <> " "
      <> render cmp
      <> " "
      <> render name2
      <> " : "
      <> render expr
  render (CmpElim pols expr names1 names2) =
    render names1
      <> " "
      <> render pols
      <> " "
      <> render names2
      <> " : "
      <> render expr
  render (CmpTypes cmp name1 name2) =
    render name1 <> " " <> render cmp <> " " <> render name2
  render (CmpLevels cmp name1 name2) =
    render name1 <> " " <> render cmp <> " " <> render name2
  render (CmpTeles cmp name1 name2) =
    render name1 <> " " <> render cmp <> " " <> render name2
  render (CmpSorts cmp name1 name2) =
    render name1 <> " " <> render cmp <> " " <> render name2
  render (Assign name expr) = render name <> " := " <> render expr
  render (TypedAssign name expr1 expr2) =
    render name <> " := " <> render expr1 <> " :? " <> render expr2
  render (PostponedCheckArgs name exprs expr1 expr2) =
    -- Like Agda, parenthesize only the arguments that print with a space
    let paren e =
          let d = render e
           in mparens (any (`elem` [' ', '\n']) (toPlainText d)) d
        exprs' = fmap paren exprs
     in render name
          <> " := "
          <> parens ("_ : " <> render expr1)
          <> " "
          <> fsep exprs'
          <> " : "
          <> render expr2
  render (IsEmptyType expr) = "Is empty: " <> render expr
  render (SizeLtSat expr) = "Not empty type of sizes: " <> render expr
  render (FindInstanceOF name expr exprs) =
    let exprs' =
          (\(q, e, t) -> render q <+> "=" <+> render e <> " : " <> render t)
            <$> exprs
     in fsep
          [ "Resolve instance argument ",
            render name <> " : " <> render expr,
            "Candidate:",
            vcat exprs'
          ]
  render (ResolveInstanceOF q) = "Resolve output type of instance" <?> render q
  render (PTSInstance name1 name2) =
    "PTS instance for (" <> render name1 <> ", " <> render name2 <> ")"
  render (PostponedCheckFunDef name expr _err) =
    "Check definition of " <> render name <> " : " <> render expr
  render (CheckLock t lk) =
    "Check lock" <+> render lk <+> "allows" <+> render t
  render (UsableAtMod modality t) =
    "Is usable at" <+> text (verbalize modality) <+> "modality:" <+> render t
  render (DataSort _name expr) =
    fsep ["Sort", render expr, "allows data/record definitions"]

-- | IPBoundary'
instance (Render c) => Render (IPBoundary' c) where
  render (IPBoundary m) = vcat $ flip fmap (Map.toList m) $ \case
    (boundary, rhs) ->
      fsep (punctuate "," xs) <+> "⊢" <+> render rhs
      where
        xs = flip fmap (IntMap.toList boundary) $ \(l, r) ->
          text $ concat ["@", show l, " = ", if r then "i1" else "i0"]

instance Render c => Render (IPFace' c) where
  render (IPFace' eqs val) = do
    let
      xs = map (\ (l,r) -> render l <+> "=" <+> render r) eqs
    fsep (punctuate "," xs) <+> "⊢" <+> render val
