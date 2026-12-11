{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleInstances #-}

-- | Agda's 'AbstractToConcrete' labels every defined name 'Asp.Function'
-- and every constructor @'Asp.Constructor' 'Inductive'@, whatever the name
-- really is (agda/agda#9012 fixes this for Agda 2.10). 'fixKinds' gives
-- those names their real kinds again, from the scope the expression was
-- printed in, the way source highlighting gives them.
module Render.NameKinds (FixKinds (..)) where

import Agda.Interaction.Base (OutputConstraint_boot (..), OutputForm_boot (..))
import Agda.Interaction.Highlighting.Precise (kindOfNameToNameKind)
#if MIN_VERSION_Agda(2,9,0)
import Agda.Syntax.Abstract.Name (AbstractName (..))
#endif
import Agda.Syntax.Common (Induction (Inductive))
import qualified Agda.Syntax.Common.Aspect as Asp
import qualified Agda.Syntax.Concrete as C
import Agda.Syntax.Concrete.Generic (mapExpr)
import Agda.Syntax.Scope.Base (ScopeInfo, scopeLookup')
#if !MIN_VERSION_Agda(2,9,0)
import Agda.Syntax.Scope.Base (AbstractName (..))
#endif
import Agda.TypeChecking.Monad.Base (IPFace' (..))

-- | Things that hold concrete expressions whose names may carry Agda's
-- guessed kinds
class FixKinds a where
  -- | Gives each name whose kind Agda guessed the kind it has in the scope
  fixKinds :: ScopeInfo -> a -> a

instance FixKinds C.Expr where
  fixKinds scope = mapExpr $ \case
    C.KnownIdent k q -> C.KnownIdent (relabel scope q k) q
    C.KnownOpApp k r q xs es -> C.KnownOpApp (relabel scope q k) r q xs es
    e -> e

instance FixKinds (OutputConstraint_boot tcErr C.Expr C.Expr) where
  fixKinds scope = \case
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
      f = fixKinds scope

instance FixKinds (OutputForm_boot tcErr C.Expr C.Expr) where
  fixKinds scope (OutputForm r pids blocker c) = OutputForm r pids blocker (fixKinds scope c)

instance FixKinds (IPFace' C.Expr) where
  fixKinds scope (IPFace' eqns rhs) =
    IPFace' [(f x, f y) | (x, y) <- eqns] (f rhs)
    where
      f = fixKinds scope

-- | The kinds that Agda guesses for every defined name and constructor
guessed :: Asp.NameKind -> Bool
guessed k = k == Asp.Function || k == Asp.Constructor Inductive

-- | The kind of the name in the scope, if it is in scope
kindInScope :: ScopeInfo -> C.QName -> Maybe Asp.NameKind
kindInScope scope q = case scopeLookup' q scope of
  (n, _) : _ -> Just (kindOfNameToNameKind (anameKind n))
  [] -> Nothing

#if MIN_VERSION_Agda(2,9,0)
-- | Replaces a guessed kind in the aspects with the kind of the name in the
-- scope, keeping the rest of the aspects
relabel :: ScopeInfo -> C.QName -> Asp.Aspects -> Asp.Aspects
relabel scope q asp = case Asp.aspect asp of
  Just (Asp.Name (Just k) op)
    | guessed k,
      Just k' <- kindInScope scope q ->
        asp {Asp.aspect = Just (Asp.Name (Just k') op)}
  _ -> asp
#else
-- | Replaces a guessed kind with the kind of the name in the scope
relabel :: ScopeInfo -> C.QName -> Asp.NameKind -> Asp.NameKind
relabel scope q k
  | guessed k, Just k' <- kindInScope scope q = k'
  | otherwise = k
#endif
