{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleInstances #-}

-- | Agda's 'AbstractToConcrete' labels every defined name 'Asp.Function'
-- and every constructor @'Asp.Constructor' 'Inductive'@, whatever the name
-- really is (agda/agda#9012 fixes this for Agda 2.10). 'fixKinds' gives
-- those names their real kinds again: from the scope the expression was
-- printed in, the way source highlighting gives them, and for names that
-- are not in scope, from the kinds that 'printedKinds' computes before the
-- conversion, the way agda/agda#9012 does.
module Render.NameKinds (FixKinds (..), Heads (..), printedKinds) where

import Agda.Interaction.Base (OutputConstraint_boot (..), OutputForm_boot (..))
import Agda.Interaction.Highlighting.Precise (kindOfNameToNameKind)
import qualified Agda.Syntax.Abstract as A
#if MIN_VERSION_Agda(2,9,0)
import Agda.Syntax.Abstract.Name (AbstractName (..), getAmbiguous)
#else
import Agda.Syntax.Abstract.Name (AmbiguousQName (..))
#endif
import Agda.Syntax.Abstract.Name (nameId, qnameName)
import qualified Agda.Syntax.Abstract.Views as AV
import Agda.Syntax.Common (Induction (Inductive))
import qualified Agda.Syntax.Common.Aspect as Asp
import qualified Agda.Syntax.Concrete as C
import Agda.Syntax.Concrete.Generic (mapExpr)
import Agda.Syntax.Internal (ConHead (..))
import Agda.Syntax.Scope.Base (NameMapEntry (..), ScopeInfo, scopeInverseName, scopeLookup')
#if !MIN_VERSION_Agda(2,9,0)
import Agda.Syntax.Scope.Base (AbstractName (..))
#endif
import Agda.Syntax.Translation.AbstractToConcrete (abstractToConcrete_)
import Agda.TypeChecking.Monad.Base
  ( Definition (..),
    Defn (..),
    IPFace' (..),
    TCM,
    isMacro,
    pattern AbstractDefn,
    pattern Axiom,
    pattern Constructor,
    conSrcCon,
    pattern DataOrRecSig,
    pattern Datatype,
    pattern Function,
    pattern GeneralizableVar,
    pattern Primitive,
    pattern PrimitiveSort,
    pattern Record,
  )
import Agda.TypeChecking.Monad.Signature (getConstInfo', isProperProjection)
import Agda.TypeChecking.Monad.State (getScope)
import Agda.Utils.Lens ((^.))
#if MIN_VERSION_Agda(2,9,0)
import qualified Data.HashMap.Strict as HMap
#endif
import Data.Foldable (toList)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes, listToMaybe)

-- | Things that hold concrete expressions whose names may carry Agda's
-- guessed kinds
class FixKinds a where
  -- | Gives each name whose kind Agda guessed its real kind: the kind of the
  -- name in the scope, or else the kind that the map gives its printed name
  fixKinds :: ScopeInfo -> Map C.QName Asp.NameKind -> a -> a

instance FixKinds C.Expr where
  fixKinds scope kinds = mapExpr $ \case
    C.KnownIdent k q -> C.KnownIdent (relabel scope kinds q k) q
    C.KnownOpApp k r q xs es -> C.KnownOpApp (relabel scope kinds q k) r q xs es
    e -> e

instance FixKinds (OutputConstraint_boot tcErr C.Expr C.Expr) where
  fixKinds scope kinds = \case
    OfType b a -> OfType (f b) (f a)
    CmpInType c a b1 b2 -> CmpInType c (f a) (f b1) (f b2)
    CmpElim ps a bs1 bs2 -> CmpElim ps (f a) (map f bs1) (map f bs2)
    JustType b -> JustType (f b)
    CmpTypes c b1 b2 -> CmpTypes c (f b1) (f b2)
    CmpLevels c b1 b2 -> CmpLevels c (f b1) (f b2)
    CmpTeles c b1 b2 -> CmpTeles c (f b1) (f b2)
    JustSort b -> JustSort (f b)
    CmpSorts c b1 b2 -> CmpSorts c (f b1) (f b2)
    Assign b a -> Assign (f b) (f a)
    TypedAssign b a1 a2 -> TypedAssign (f b) (f a1) (f a2)
    PostponedCheckArgs b as a1 a2 -> PostponedCheckArgs (f b) (map f as) (f a1) (f a2)
    IsEmptyType a -> IsEmptyType (f a)
    SizeLtSat a -> SizeLtSat (f a)
    FindInstanceOF b a cs -> FindInstanceOF (f b) (f a) [(f x, f y, f z) | (x, y, z) <- cs]
    ResolveInstanceOF x -> ResolveInstanceOF x
    PTSInstance b1 b2 -> PTSInstance (f b1) (f b2)
    PostponedCheckFunDef x a err -> PostponedCheckFunDef x (f a) err
    CheckLock b1 b2 -> CheckLock (f b1) (f b2)
    DataSort x b -> DataSort x (f b)
    UsableAtMod m b -> UsableAtMod m (f b)
    where
      f = fixKinds scope kinds

instance FixKinds (OutputForm_boot tcErr C.Expr C.Expr) where
  fixKinds scope kinds (OutputForm r pids blocker c) = OutputForm r pids blocker (fixKinds scope kinds c)

instance FixKinds (IPFace' C.Expr) where
  fixKinds scope kinds (IPFace' eqns rhs) =
    IPFace' [(f x, f y) | (x, y) <- eqns] (f rhs)
    where
      f = fixKinds scope kinds

-- | The kinds that Agda guesses for every defined name and constructor
guessed :: Asp.NameKind -> Bool
guessed k = k == Asp.Function || k == Asp.Constructor Inductive

-- | The kind of the name in the scope, if it is in scope
kindInScope :: ScopeInfo -> C.QName -> Maybe Asp.NameKind
kindInScope scope q = case scopeLookup' q scope of
  (n, _) : _ -> Just (kindOfNameToNameKind (anameKind n))
  [] -> Nothing

-- | The real kind of a name whose kind Agda guessed: from the scope, or
-- else from the map
realKind :: ScopeInfo -> Map C.QName Asp.NameKind -> C.QName -> Maybe Asp.NameKind
realKind scope kinds q = case kindInScope scope q of
  Just k -> Just k
  Nothing -> Map.lookup q kinds

#if MIN_VERSION_Agda(2,9,0)
-- | Replaces a guessed kind in the aspects with the real kind, keeping the
-- rest of the aspects
relabel :: ScopeInfo -> Map C.QName Asp.NameKind -> C.QName -> Asp.Aspects -> Asp.Aspects
relabel scope kinds q asp = case Asp.aspect asp of
  Just (Asp.Name (Just k) op)
    | guessed k,
      Just k' <- realKind scope kinds q ->
        asp {Asp.aspect = Just (Asp.Name (Just k') op)}
  _ -> asp
#else
-- | Replaces a guessed kind with the real kind
relabel :: ScopeInfo -> Map C.QName Asp.NameKind -> C.QName -> Asp.NameKind -> Asp.NameKind
relabel scope kinds q k
  | guessed k, Just k' <- realKind scope kinds q = k'
  | otherwise = k
#endif

--------------------------------------------------------------------------------

-- | Abstract syntax that 'Agda.Syntax.Translation.AbstractToConcrete' prints
-- with guessed name kinds
class Heads a where
  -- | The defined names ('A.Def'') and constructors ('A.Con') in it
  heads :: a -> [A.Expr]

instance Heads A.Expr where
  heads = AV.foldExpr $ \case
    e@A.Def' {} -> [e]
    e@A.Con {} -> [e]
    _ -> []

-- | The heads of the expressions; the metas in the other positions hold none
instance Heads (OutputConstraint_boot tcErr A.Expr b) where
  heads = \case
    OfType _ a -> heads a
    CmpInType _ a _ _ -> heads a
    CmpElim _ a _ _ -> heads a
    JustType _ -> []
    CmpTypes {} -> []
    CmpLevels {} -> []
    CmpTeles {} -> []
    JustSort _ -> []
    CmpSorts {} -> []
    Assign _ a -> heads a
    TypedAssign _ a1 a2 -> heads a1 ++ heads a2
    PostponedCheckArgs _ as a1 a2 -> concatMap heads as ++ heads a1 ++ heads a2
    IsEmptyType a -> heads a
    SizeLtSat a -> heads a
    FindInstanceOF _ a cs -> heads a ++ concat [heads x ++ heads y ++ heads z | (x, y, z) <- cs]
    ResolveInstanceOF _ -> []
    PTSInstance {} -> []
    PostponedCheckFunDef _ a _ -> heads a
    CheckLock {} -> []
    DataSort {} -> []
    UsableAtMod {} -> []

-- | The real kind of each defined name and constructor in the abstract
-- syntax, by the name it prints as. Each head is printed alone, in the
-- current context, so it prints as 'Agda.Syntax.Translation.AbstractToConcrete'
-- prints it in the whole expression.
printedKinds :: Heads a => a -> TCM (Map C.QName Asp.NameKind)
printedKinds x = Map.fromListWith (\_ first -> first) . catMaybes <$> mapM entry (heads x)
  where
    entry e = do
      kind <- headKind e
      printed <- abstractToConcrete_ e
      pure $ case (kind, printed) of
        (Just k, C.KnownIdent _ q) -> Just (q, k)
        _ -> Nothing

-- | The real kind of a head, as agda/agda#9012 gives it
headKind :: A.Expr -> TCM (Maybe Asp.NameKind)
headKind = \case
  A.Def' q _ -> exprNameKind q
  -- like source highlighting: the first candidate with a known kind
  A.Con c -> listToMaybe . catMaybes <$> mapM exprNameKind (toList (candidates c))
  _ -> pure Nothing
  where
#if MIN_VERSION_Agda(2,9,0)
    candidates = getAmbiguous
#else
    candidates = unAmbQ
#endif

-- | The kind of a defined name: first from the scope, then from the
-- signature, as agda/agda#9012 does. The scope comes first because the
-- signature gives 'Asp.Postulate' for a datatype or record that is still
-- being checked.
exprNameKind :: A.QName -> TCM (Maybe Asp.NameKind)
exprNameKind q = do
  scope <- getScope
#if MIN_VERSION_Agda(2,9,0)
  let entry = HMap.lookup (nameId (qnameName q)) (scope ^. scopeInverseName)
#else
  let entry = Map.lookup q (scope ^. scopeInverseName)
#endif
  case entry of
    Just e -> pure (Just (kindOfNameToNameKind (qnameKind e)))
    Nothing ->
      getConstInfo' q >>= \case
        Right d -> pure (Just (defnToNameKind (theDef d)))
        Left _ -> pure Nothing

-- | The syntax-highlighting kind of a definition: Agda 2.9's
-- 'Agda.TypeChecking.Pretty.defnToNameKind'
defnToNameKind :: Defn -> Asp.NameKind
defnToNameKind Axiom {} = Asp.Postulate
defnToNameKind DataOrRecSig {} = Asp.Postulate
defnToNameKind GeneralizableVar {} = Asp.Generalizable
defnToNameKind d@Function {}
  | isProperProjection d = Asp.Field
  | isMacro d = Asp.Macro
  | otherwise = Asp.Function
defnToNameKind Datatype {} = Asp.Datatype
defnToNameKind Record {} = Asp.Record
defnToNameKind Constructor {conSrcCon = c} = Asp.Constructor (conInductive c)
defnToNameKind Primitive {} = Asp.Primitive
defnToNameKind PrimitiveSort {} = Asp.Primitive
defnToNameKind AbstractDefn {} = Asp.Function
