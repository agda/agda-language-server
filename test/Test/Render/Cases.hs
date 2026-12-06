{-# LANGUAGE CPP #-}
{-# LANGUAGE ExistentialQuantification #-}

-- | Fixed syntax trees, deliberately including printer disagreements.
-- No printer is called here; no parsing, enumeration, or random generation.
module Test.Render.Cases
  (Case (..), cases)
where

import Data.String (fromString)
import Data.Int (Int32)
import Data.Word (Word32)
import qualified Agda.Syntax.Common.Pretty as PP
import Agda.Utils.Time (CPUTime (..))
import Render.Utils ()
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Data.Strict.Maybe as Strict
import Agda.Syntax.Common hiding (named)
import qualified Agda.Syntax.Concrete as C
import Agda.Syntax.Concrete.Pretty (NamedBinding (..), Tel (..))
import Agda.Syntax.Common.Pretty (Pretty)
import qualified Agda.Syntax.Common.Aspect as Asp
import qualified Agda.Syntax.Abstract.Name as A
import Agda.Syntax.Position
import Agda.Syntax.Literal
import Agda.Syntax.Internal (Blocker (..))
import Agda.Syntax.TopLevelModuleName.Boot (ModuleNameHash (..), TopLevelModuleName' (..))
import Agda.Interaction.Base (OutputForm_boot (..), OutputConstraint_boot (..))
import Agda.Interaction.Output (OutputForm, OutputConstraint)
import Agda.Interaction.BasicOps ()
#if MIN_VERSION_Agda(2,8,0)
import Agda.TypeChecking.Monad (IPFace' (..), TCErr (GenericException), NamedMeta (..), Comparison (..), Polarity (..))
#else
import Agda.TypeChecking.Monad (IPFace' (..), TCErr (Exception), NamedMeta (..), Comparison (..), Polarity (..))
#endif
import Agda.TypeChecking.Positivity.Occurrence (Occurrence (..))
import qualified Agda.Utils.List1 as L1
import qualified Agda.Utils.List2 as L2
#if MIN_VERSION_Agda(2,8,0)
import qualified Agda.Utils.Set1 as Set1
#else
#endif
import Agda.Utils.FileName (mkAbsolute, AbsolutePath)
import System.Info (os)
import Render.Class (Render)
import Render.Concrete ()
import Render.Interaction ()

-- | Existential selectors for the metadata remain usable without Show.
data Case = forall a. (Render a, Pretty a) => Case
  { caseName :: String, caseWhy :: String, caseTree :: a }

n :: String -> C.Name
n s = C.simpleName (fromString s)

q :: String -> C.QName
q = C.QName . n

anon :: C.Name
anon = C.NoName noRange (NameId 0 (ModuleNameHash 0))

parts :: [C.NamePart] -> C.Name
parts = C.Name noRange C.InScope . L1.fromList

op :: C.QName
op = C.Qual (n "M") (C.QName (parts [C.Hole, C.Id "+", C.Hole]))

x, y, z, meta, app :: C.Expr
x = C.Ident (q "x")
y = C.Ident (q "y")
z = C.Ident (q "z")
meta = C.Underscore noRange Nothing
app = C.App noRange x (na y)

p :: C.Pattern
p = C.IdentP True (q "p")

na :: a -> NamedArg a
na = defaultNamedArg

label :: String -> NamedName
label s = WithOrigin UserWritten (Ranged noRange (fromString s))

named :: String -> a -> Named_ a
named s = Named (Just (label s))

arg :: Hiding -> a -> Arg a
arg h = Arg (setHiding h defaultArgInfo)

bn :: String -> C.BoundName
bn = C.mkBoundName_ . n

b :: String -> NamedArg C.Binder
b = na . C.mkBinder_ . n

tb :: C.Expr -> C.TypedBinding
tb = C.TBind noRange (L1.singleton (b "x"))

lb :: C.LamBinding
lb = C.DomainFree (b "x")

tac0, tac :: C.TacticAttribute
tac0 = C.TacticAttribute Nothing
tac = C.TacticAttribute (Just (Ranged noRange app))

sig :: C.Declaration
sig = C.TypeSig defaultArgInfo tac0 (n "f") x

lhs :: C.LHS
lhs = C.LHS p [] []

clause :: C.LamClause
clause = C.LamClause [p] (C.RHS x) noCatchall

imp :: C.ImportDirective
imp = ImportDirective noRange UseEverything [] [] Nothing

fx :: Fixity
fx = Fixity noRange (Related 20) NonAssoc

rw :: C.RewriteEqn
rw = Rewrite (L1.singleton ((), x))

inv :: C.RewriteEqn
inv = Invert () (L1.singleton (Named Nothing (p, x)))

ll :: C.RewriteEqn
ll = LeftLet (L1.singleton (p, x))

path :: AbsolutePath
path = mkAbsolute (if os == "mingw32" then "C:\\render-cases\\Example.agda" else "/render-cases/Example.agda")

rf :: RangeFile
rf = mkRangeFile path Nothing

r1, r2 :: Range
r1 = intervalToRange (Strict.Just rf) (ival () (Pn () 1 1 1) (Pn () 3 1 3))
r2 = intervalToRange (Strict.Just rf) (ival () (Pn () 5 2 1) (Pn () 8 2 4))

kw :: KwRange
kw = kwRange (noRange :: Range)

aName :: A.Name
aName = A.Name (NameId 1 (ModuleNameHash 0)) (n "f") (n "f") noRange noFixity' False

#if MIN_VERSION_Agda(2,9,0)
asp :: Asp.Aspects
asp = mempty { Asp.aspect = Just (Asp.Name (Just Asp.Function) True) }

#else
#endif
aq :: A.QName
aq = A.QName (A.MName []) aName

#if MIN_VERSION_Agda(2,8,0)
amb :: Set1.Set1 A.Name
amb = Set1.singleton aName
#else
amb :: Set.Set A.Name
amb = Set.singleton aName
#endif

opArg :: C.Expr -> NamedArg (MaybePlaceholder (C.OpApp C.Expr))
opArg = na . NoPlaceholder Strict.Nothing . C.Ordinary

oc :: OutputConstraint C.Expr C.Expr
oc = OfType x y

modInfo :: Modality -> ArgInfo
modInfo m = setModality m defaultArgInfo

-- Version helpers: one per constructor or field whose shape differs between
-- the Agda versions, so that a tree using it is written once for all of them.

#if MIN_VERSION_Agda(2,8,0)
type CatchallFlag = Catchall
type PolarityFlag = PolarityModality
#else
type CatchallFlag = Bool
type PolarityFlag = ()
#endif

#if MIN_VERSION_Agda(2,9,0)
knownAsp :: Asp.Aspects
#else
knownAsp :: Asp.NameKind
#endif
#if MIN_VERSION_Agda(2,9,0)
knownAsp = asp
#else
knownAsp = Asp.Function
#endif

doBlock :: L1.List1 C.DoStmt -> C.Expr
#if MIN_VERSION_Agda(2,9,0)
doBlock = C.DoBlock kw Nothing
#else
doBlock = C.DoBlock noRange
#endif

idiom :: [C.Expr] -> C.Expr
#if MIN_VERSION_Agda(2,9,0)
idiom = C.IdiomBrackets noRange Nothing
#else
idiom = C.IdiomBrackets noRange
#endif

dotP :: C.Expr -> C.Pattern
#if MIN_VERSION_Agda(2,9,0)
dotP = C.DotP kw noRange C.CouldBeProjectionPattern
#elif MIN_VERSION_Agda(2,8,0) && !MIN_VERSION_Agda(2,9,0)
dotP = C.DotP kw noRange
#else
dotP = C.DotP noRange
#endif

rewriteAnn :: ArgInfo -> ArgInfo
#if MIN_VERSION_Agda(2,9,0)
rewriteAnn = setRewriteAnn (IsRewrite noRange)
#else
rewriteAnn = id
#endif

funClause :: ArgInfo -> C.LHS -> C.RHS -> C.WhereClause -> CatchallFlag -> C.Declaration
#if MIN_VERSION_Agda(2,9,0)
funClause = C.FunClause
#else
funClause _ = C.FunClause
#endif

open_ :: C.QName -> C.ImportDirective -> C.Declaration
#if MIN_VERSION_Agda(2,9,0)
open_ = C.Open kw
#else
open_ = C.Open noRange
#endif

doOpen :: C.OpenShortHand
#if MIN_VERSION_Agda(2,9,0)
doOpen = C.DoOpen kw
#else
doOpen = C.DoOpen
#endif

#if MIN_VERSION_Agda(2,8,0)
ne :: [a] -> L1.List1 a
ne = L1.fromList
#else
ne :: [a] -> [a]
ne = id
#endif

noCatchall, yesCatchall :: CatchallFlag
#if MIN_VERSION_Agda(2,8,0)
noCatchall = NoCatchall
yesCatchall = YesCatchall noRange
#else
noCatchall = False
yesCatchall = True
#endif

relevantI, irrelevantI, shapeIrrI, irrelevantDot, irrel :: Relevance
#if MIN_VERSION_Agda(2,8,0)
relevantI = Relevant ORelInferred
irrelevantI = Irrelevant OIrrInferred
shapeIrrI = ShapeIrrelevant OShIrrInferred
irrelevantDot = Irrelevant (OIrrIrr noRange)
irrel = irrelevant
#else
relevantI = Relevant
irrelevantI = Irrelevant
shapeIrrI = NonStrict
irrelevantDot = Irrelevant
irrel = Irrelevant
#endif

modality :: Relevance -> Quantity -> Cohesion -> PolarityFlag -> Modality
#if MIN_VERSION_Agda(2,8,0)
modality = Modality
#else
modality r q c _ = Modality r q c
#endif

polMixed, polNeg, polPos, polSPos, polUnused :: PolarityFlag
#if MIN_VERSION_Agda(2,8,0)
polMixed = withStandardLock MixedPolarity
polNeg = withStandardLock Negative
polPos = withStandardLock Positive
polSPos = withStandardLock StrictlyPositive
polUnused = withStandardLock UnusedPolarity
#else
polMixed = ()
polNeg = ()
polPos = ()
polSPos = ()
polUnused = ()
#endif

#if MIN_VERSION_Agda(2,8,0)
setPol :: LensModalPolarity a => PolarityFlag -> a -> a
setPol = setModalPolarity
#else
setPol :: PolarityFlag -> a -> a
setPol _ = id
#endif

recE :: Range -> C.RecordAssignments -> C.Expr
#if MIN_VERSION_Agda(2,8,0)
recE = C.Rec kw
#else
recE = C.Rec
#endif

recUpd :: Range -> C.Expr -> [C.FieldAssignment] -> C.Expr
#if MIN_VERSION_Agda(2,8,0)
recUpd = C.RecUpdate kw
#else
recUpd = C.RecUpdate
#endif

recP :: Range -> [C.FieldAssignment' C.Pattern] -> C.Pattern
#if MIN_VERSION_Agda(2,8,0)
recP = C.RecP kw
#else
recP = C.RecP
#endif

dotE, ddotE :: C.Expr -> C.Expr
#if MIN_VERSION_Agda(2,8,0)
dotE = C.Dot kw
ddotE = C.DoubleDot kw
#else
dotE = C.Dot noRange
ddotE = C.DoubleDot noRange
#endif

binder :: Maybe C.Pattern -> C.BoundName -> C.Binder
#if MIN_VERSION_Agda(2,8,0)
binder mp = C.Binder mp UserBinderName
#else
binder = C.Binder
#endif

sectionApp :: C.Telescope -> C.QName -> [C.Expr] -> C.ModuleApplication
#if MIN_VERSION_Agda(2,8,0)
sectionApp = C.SectionApp noRange
#else
sectionApp tel m es = C.SectionApp noRange tel (foldl (\f e -> C.App noRange f (na e)) (C.Ident m) es)
#endif

#if MIN_VERSION_Agda(2,8,0)
occ :: Occurrence -> Ranged Occurrence
occ = Ranged noRange
#else
occ :: Occurrence -> Occurrence
occ = id
#endif

ignoredErr :: TCErr
#if MIN_VERSION_Agda(2,8,0)
ignoredErr = GenericException "ignored"
#else
ignoredErr = Exception noRange (PP.text "ignored")
#endif

ival :: a -> Position' () -> Position' () -> Interval' a
#if MIN_VERSION_Agda(2,8,0)
ival = Interval
#else
ival f s e = Interval (f <$ s) (f <$ e)
#endif

-- This list is the complete runtime collection. Helpers only abbreviate trees.
cases :: [Case]
cases = common
#if MIN_VERSION_Agda(2,9,0)
  ++ only29
#endif
#if MIN_VERSION_Agda(2,8,0)
  ++ from28
#endif
#if !MIN_VERSION_Agda(2,9,0)
  ++ before29
#endif
#if !MIN_VERSION_Agda(2,8,0)
  ++ only27
#endif

-- | Trees for every supported Agda version.
common :: [Case]
common =
  [ Case "expr-ident"
      "Ident / unqualified name; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:127 | 2.7: Agda/Syntax/Concrete/Pretty.hs:203"
      (x)
  , Case "expr-lit"
      "Lit forwards Literal; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:129 | 2.7: Agda/Syntax/Concrete/Pretty.hs:205"
      (C.Lit noRange (LitNat 0))
  , Case "expr-question-none"
      "QuestionMark Nothing and noRange; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:130 | 2.7: Agda/Syntax/Concrete/Pretty.hs:206"
      (C.QuestionMark noRange Nothing)
  , Case "expr-question-range"
      "QuestionMark with real range; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:130 | 2.7: Agda/Syntax/Concrete/Pretty.hs:206"
      (C.QuestionMark r1 Nothing)
  , Case "expr-question-index"
      "QuestionMark Just index; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:130 | 2.7: Agda/Syntax/Concrete/Pretty.hs:206"
      (C.QuestionMark r1 (Just 17))
  , Case "expr-underscore"
      "Underscore Nothing; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.7: Agda/Syntax/Concrete/Pretty.hs:207"
      (meta)
  , Case "expr-underscore-named"
      "Underscore Just nonempty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.7: Agda/Syntax/Concrete/Pretty.hs:207"
      (C.Underscore r1 (Just "_A_5"))
  , Case "expr-underscore-empty"
      "Underscore Just empty text; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.7: Agda/Syntax/Concrete/Pretty.hs:207"
      (C.Underscore noRange (Just ""))
  , Case "expr-app"
      "App one argument / appView terminal; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:132; Agda/Syntax/Concrete.hs:720 | 2.7: Agda/Syntax/Concrete/Pretty.hs:208; Agda/Syntax/Concrete.hs:696"
      (app)
  , Case "expr-app-chain"
      "appView flattens nested App; hidden/named and instance boundaries; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:132; Agda/Syntax/Concrete.hs:720 | 2.7: Agda/Syntax/Concrete/Pretty.hs:208; Agda/Syntax/Concrete.hs:696"
      (C.App noRange (C.App noRange app (arg Hidden (named "a" x))) (arg (Instance NoOverlap) (Named Nothing y)))
  , Case "expr-app-raw"
      "appView RawApp converts hidden/instance/ordinary arguments; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:132; Agda/Syntax/Concrete.hs:720; Agda/Syntax/Concrete.hs:730 | 2.7: Agda/Syntax/Concrete/Pretty.hs:208; Agda/Syntax/Concrete.hs:696; Agda/Syntax/Concrete.hs:710"
      (C.App noRange (C.RawApp noRange (L2.List2 x (C.HiddenArg noRange (named "a" y)) [C.InstanceArg noRange (Named Nothing z), x])) (na z))
  , Case "expr-app-nested"
      "App does not insert parentheses around compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:132 | 2.7: Agda/Syntax/Concrete/Pretty.hs:208"
      (C.App noRange (C.Fun noRange (defaultArg x) y) (na app))
  , Case "expr-rawapp-two"
      "RawApp minimum List2; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:139 | 2.7: Agda/Syntax/Concrete/Pretty.hs:215"
      (C.RawApp noRange (L2.List2 x y []))
  , Case "expr-rawapp-many"
      "RawApp several; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:139 | 2.7: Agda/Syntax/Concrete/Pretty.hs:215"
      (C.RawApp noRange (L2.List2 x app [C.Paren noRange app]))
  , Case "expr-opapp"
      "qualified operator with ordinary arguments; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:640; Agda/Syntax/Concrete/Pretty.hs:657 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:734; Agda/Syntax/Concrete/Pretty.hs:751"
      (C.OpApp noRange op amb (ne [opArg x, opArg app]))
  , Case "expr-knownop-aspect"
      "KnownOpApp with nonempty highlighting; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:141 | 2.7: Agda/Syntax/Concrete/Pretty.hs:217"
      (C.KnownOpApp knownAsp noRange op amb (ne [opArg x, opArg y]))
  , Case "expr-with-one"
      "WithApp one; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:143 | 2.7: Agda/Syntax/Concrete/Pretty.hs:219"
      (C.WithApp noRange app (ne [x]))
  , Case "expr-with-many"
      "WithApp several, compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:143 | 2.7: Agda/Syntax/Concrete/Pretty.hs:219"
      (C.WithApp noRange x (ne [app,y]))
  , Case "expr-hidden"
      "HiddenArg unnamed; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:146 | 2.7: Agda/Syntax/Concrete/Pretty.hs:222"
      (C.HiddenArg noRange (Named Nothing app))
  , Case "expr-hidden-label"
      "HiddenArg labeled; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:146 | 2.7: Agda/Syntax/Concrete/Pretty.hs:222"
      (C.HiddenArg noRange (named "a" app))
  , Case "expr-instance"
      "InstanceArg unnamed; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:147 | 2.7: Agda/Syntax/Concrete/Pretty.hs:223"
      (C.InstanceArg noRange (Named Nothing app))
  , Case "expr-instance-label"
      "InstanceArg labeled; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:147 | 2.7: Agda/Syntax/Concrete/Pretty.hs:223"
      (C.InstanceArg noRange (named "a" app))
  , Case "expr-lam"
      "Lam normal body / singleton binding; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:149 | 2.7: Agda/Syntax/Concrete/Pretty.hs:225"
      (C.Lam noRange (L1.singleton lb) app)
  , Case "expr-lam-many"
      "Lam several bindings / nested lambda body; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:149 | 2.7: Agda/Syntax/Concrete/Pretty.hs:225"
      (C.Lam noRange (L1.fromList [lb, C.DomainFull (tb x)]) (C.Lam noRange (L1.singleton lb) x))
  , Case "expr-extended"
      "ExtendedLam one clause / default erasure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:154 | 2.7: Agda/Syntax/Concrete/Pretty.hs:230"
      (C.ExtendedLam noRange defaultErased (L1.singleton clause))
  , Case "expr-extended-erased"
      "ExtendedLam erasure printed only by Agda / multiple clauses; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:154 | 2.7: Agda/Syntax/Concrete/Pretty.hs:230"
      (C.ExtendedLam noRange (Erased Q0Inferred) (L1.fromList [clause,C.LamClause [] C.AbsurdRHS noCatchall]))
  , Case "expr-fun"
      "Fun default modality / compound left and nested right; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:157 | 2.7: Agda/Syntax/Concrete/Pretty.hs:233"
      (C.Fun noRange (defaultArg app) (C.Fun noRange (defaultArg x) y))
  , Case "expr-fun-modality"
      "Fun full modality printed before hidden domain; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:157 | 2.7: Agda/Syntax/Concrete/Pretty.hs:233"
      (C.Fun noRange (Arg (setHiding Hidden (modInfo (modality irrel (Quantity0 Q0Inferred) Flat polPos))) app) y)
  , Case "expr-pi"
      "Pi one typed domain; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:161; Agda/Syntax/Concrete/Pretty.hs:307 | 2.7: Agda/Syntax/Concrete/Pretty.hs:237; Agda/Syntax/Concrete/Pretty.hs:376"
      (C.Pi (L1.singleton (tb x)) y)
  , Case "expr-let-none"
      "Let one declaration / Nothing body; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:165; Agda/Syntax/Concrete/Pretty.hs:167 | 2.7: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:243"
      (C.Let noRange (L1.singleton sig) Nothing)
  , Case "expr-let-just"
      "Let multiple declarations / Just body; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:165; Agda/Syntax/Concrete/Pretty.hs:167 | 2.7: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:243"
      (C.Let noRange (L1.fromList [sig,sig]) (Just app))
  , Case "expr-paren"
      "Paren explicit compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:169 | 2.7: Agda/Syntax/Concrete/Pretty.hs:245"
      (C.Paren noRange app)
  , Case "expr-do"
      "DoBlock unqualified one statement; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:175 | 2.7: Agda/Syntax/Concrete/Pretty.hs:251"
      (doBlock (L1.singleton (C.DoThen x)))
  , Case "expr-as"
      "As punctuation against compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:176 | 2.7: Agda/Syntax/Concrete/Pretty.hs:252"
      (C.As noRange (n "a") app)
  , Case "expr-dot"
      "Dot compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:177 | 2.7: Agda/Syntax/Concrete/Pretty.hs:253"
      (dotE app)
  , Case "expr-doubledot"
      "DoubleDot compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:178 | 2.7: Agda/Syntax/Concrete/Pretty.hs:254"
      (ddotE app)
  , Case "expr-absurd"
      "Absurd; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:179 | 2.7: Agda/Syntax/Concrete/Pretty.hs:255"
      (C.Absurd noRange)
  , Case "expr-rec-empty"
      "Rec empty braces; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:180; Agda/Syntax/Concrete/Pretty.hs:66 | 2.7: Agda/Syntax/Concrete/Pretty.hs:256; Agda/Syntax/Concrete/Pretty.hs:68"
      (recE noRange [])
  , Case "expr-rec-one"
      "Rec single field / Left assignment; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:180; Agda/Syntax/Concrete/Pretty.hs:66 | 2.7: Agda/Syntax/Concrete/Pretty.hs:256; Agda/Syntax/Concrete/Pretty.hs:68"
      (recE noRange [Left (C.FieldAssignment (n "f") app)])
  , Case "expr-rec-many"
      "Rec several mixed assignments / Right assignment; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:180; Agda/Syntax/Concrete/Pretty.hs:66 | 2.7: Agda/Syntax/Concrete/Pretty.hs:256; Agda/Syntax/Concrete/Pretty.hs:68"
      (recE noRange [Left (C.FieldAssignment (n "f") x),Right (C.ModuleAssignment (q "M") [app,y] imp)])
  , Case "expr-update-empty"
      "RecUpdate empty fields; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:182; Agda/Syntax/Concrete/Pretty.hs:66 | 2.7: Agda/Syntax/Concrete/Pretty.hs:257; Agda/Syntax/Concrete/Pretty.hs:68"
      (recUpd noRange app [])
  , Case "expr-update-one"
      "RecUpdate singleton field; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:182 | 2.7: Agda/Syntax/Concrete/Pretty.hs:257"
      (recUpd noRange x [C.FieldAssignment (n "f") app])
  , Case "expr-update-many"
      "RecUpdate several fields; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:182 | 2.7: Agda/Syntax/Concrete/Pretty.hs:257"
      (recUpd noRange app [C.FieldAssignment (n "f") x,C.FieldAssignment (n "g") y])
  , Case "expr-quote"
      "Quote; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:184 | 2.7: Agda/Syntax/Concrete/Pretty.hs:259"
      (C.Quote noRange)
  , Case "expr-quoteterm"
      "QuoteTerm; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:185 | 2.7: Agda/Syntax/Concrete/Pretty.hs:260"
      (C.QuoteTerm noRange)
  , Case "expr-unquote"
      "Unquote; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:186 | 2.7: Agda/Syntax/Concrete/Pretty.hs:261"
      (C.Unquote noRange)
  , Case "expr-tactic"
      "Tactic compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:187 | 2.7: Agda/Syntax/Concrete/Pretty.hs:262"
      (C.Tactic noRange app)
  , Case "expr-dontcare"
      "DontCare explicit parentheses; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:189 | 2.7: Agda/Syntax/Concrete/Pretty.hs:264"
      (C.DontCare app)
  , Case "expr-equal"
      "Equal compound children; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:190 | 2.7: Agda/Syntax/Concrete/Pretty.hs:265"
      (C.Equal noRange app (C.Fun noRange (defaultArg x) y))
  , Case "expr-ellipsis"
      "Ellipsis; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:191 | 2.7: Agda/Syntax/Concrete/Pretty.hs:266"
      (C.Ellipsis noRange)
  , Case "expr-generalized"
      "Generalized; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:192 | 2.7: Agda/Syntax/Concrete/Pretty.hs:267"
      (C.Generalized app)
  , Case "expr-absurdlam-visible"
      "AbsurdLam visible; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:153; Agda/Syntax/Concrete/Pretty.hs:194 | 2.7: Agda/Syntax/Concrete/Pretty.hs:229; Agda/Syntax/Concrete/Pretty.hs:269"
      (C.AbsurdLam noRange NotHidden)
  , Case "expr-lam-absurd-visible"
      "Lam special absurd body visible; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:148; Agda/Syntax/Concrete/Pretty.hs:194 | 2.7: Agda/Syntax/Concrete/Pretty.hs:224; Agda/Syntax/Concrete/Pretty.hs:269"
      (C.Lam noRange (L1.singleton lb) (C.AbsurdLam noRange NotHidden))
  , Case "expr-absurdlam-hidden"
      "AbsurdLam hidden; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:153; Agda/Syntax/Concrete/Pretty.hs:196 | 2.7: Agda/Syntax/Concrete/Pretty.hs:229; Agda/Syntax/Concrete/Pretty.hs:271"
      (C.AbsurdLam noRange Hidden)
  , Case "expr-lam-absurd-hidden"
      "Lam special absurd body hidden; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:148; Agda/Syntax/Concrete/Pretty.hs:196 | 2.7: Agda/Syntax/Concrete/Pretty.hs:224; Agda/Syntax/Concrete/Pretty.hs:271"
      (C.Lam noRange (L1.singleton lb) (C.AbsurdLam noRange Hidden))
  , Case "expr-absurdlam-instance"
      "AbsurdLam instance; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:153; Agda/Syntax/Concrete/Pretty.hs:195 | 2.7: Agda/Syntax/Concrete/Pretty.hs:229; Agda/Syntax/Concrete/Pretty.hs:270"
      (C.AbsurdLam noRange (Instance NoOverlap))
  , Case "expr-lam-absurd-instance"
      "Lam special absurd body instance; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:148; Agda/Syntax/Concrete/Pretty.hs:195 | 2.7: Agda/Syntax/Concrete/Pretty.hs:224; Agda/Syntax/Concrete/Pretty.hs:270"
      (C.Lam noRange (L1.singleton lb) (C.AbsurdLam noRange (Instance NoOverlap)))
  , Case "expr-idiom-empty-plain"
      "IdiomBrackets empty / plain; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:170; Agda/Syntax/Concrete/Pretty.hs:172 | 2.7: Agda/Syntax/Concrete/Pretty.hs:246; Agda/Syntax/Concrete/Pretty.hs:248"
      (idiom [])
  , Case "expr-idiom-one-plain"
      "IdiomBrackets one / plain; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:170; Agda/Syntax/Concrete/Pretty.hs:173 | 2.7: Agda/Syntax/Concrete/Pretty.hs:246; Agda/Syntax/Concrete/Pretty.hs:249"
      (idiom [app])
  , Case "expr-idiom-many-plain"
      "IdiomBrackets many / plain; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:170; Agda/Syntax/Concrete/Pretty.hs:174 | 2.7: Agda/Syntax/Concrete/Pretty.hs:246; Agda/Syntax/Concrete/Pretty.hs:250"
      (idiom [app,x,y])
  , Case "expr-section-beginning"
      "prettyOpApp/prOp/merge beginning; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:639; Agda/Syntax/Concrete/Pretty.hs:658; Agda/Syntax/Concrete/Pretty.hs:664 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:733; Agda/Syntax/Concrete/Pretty.hs:752; Agda/Syntax/Concrete/Pretty.hs:758"
      (C.OpApp noRange op amb (ne [na (Placeholder Beginning),opArg y]))
  , Case "expr-section-end"
      "prettyOpApp/prOp/merge end; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:656; Agda/Syntax/Concrete/Pretty.hs:659; Agda/Syntax/Concrete/Pretty.hs:670 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:750; Agda/Syntax/Concrete/Pretty.hs:753; Agda/Syntax/Concrete/Pretty.hs:764"
      (C.OpApp noRange op amb (ne [opArg x,na (Placeholder End)]))
  , Case "expr-section-middle"
      "prettyOpApp/prOp/merge middle; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:661 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:755"
      (C.OpApp noRange op amb (ne [na (Placeholder Middle),opArg y]))
  , Case "expr-section-both"
      "prettyOpApp/prOp/merge both; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216"
      (C.OpApp noRange op amb (ne [na (Placeholder Beginning),na (Placeholder End)]))
  , Case "expr-section-end-left-empty"
      "prettyOpApp/prOp/merge end-left-empty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:659; Agda/Syntax/Concrete/Pretty.hs:670 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:753; Agda/Syntax/Concrete/Pretty.hs:764"
      (C.OpApp noRange (C.QName (parts [C.Hole])) amb (ne [na (Placeholder End)]))
  , Case "expr-section-middle-both-empty"
      "prettyOpApp/prOp/merge middle-both-empty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:661 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:755"
      (C.OpApp noRange (C.QName (parts [C.Hole])) amb (ne [na (Placeholder Middle)]))
  , Case "expr-section-beginning-right-empty"
      "prettyOpApp/prOp/merge beginning-right-empty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:664 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:758"
      (C.OpApp noRange (C.QName (parts [C.Hole])) amb (ne [na (Placeholder Beginning)]))
  , Case "expr-section-middle-left-nonempty"
      "prettyOpApp/prOp/merge middle-left-nonempty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:661; Agda/Syntax/Concrete/Pretty.hs:670 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:755; Agda/Syntax/Concrete/Pretty.hs:764"
      (C.OpApp noRange (C.QName (parts [C.Id "if",C.Hole,C.Id "then"])) amb (ne [na (Placeholder Middle)]))
  , Case "expr-section-extra-args"
      "prettyOpApp/prOp/merge extra-args; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:649 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:743"
      (C.OpApp noRange (q "f") amb (ne [opArg x,opArg app]))
  , Case "expr-section-syntax-lambda"
      "prettyOpApp/prOp/merge syntax-lambda; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216"
      (C.OpApp noRange (C.QName (parts [C.Id "bind",C.Hole])) amb (ne [na (NoPlaceholder Strict.Nothing (C.SyntaxBindingLambda noRange (L1.singleton lb) app))]))
  , Case "expr-section-hidden-hole"
      "prettyOpApp/prOp/merge hidden-hole; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216"
      (C.OpApp noRange op amb (ne [arg Hidden (named "a" (NoPlaceholder Strict.Nothing (C.Ordinary app))),opArg y]))
  , Case "pattern-ident"
      "IdentP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:607 | 2.7: Agda/Syntax/Concrete/Pretty.hs:701"
      (p)
  , Case "pattern-app"
      "AppP with named hidden compound argument; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:608 | 2.7: Agda/Syntax/Concrete/Pretty.hs:702"
      (C.AppP p (arg Hidden (named "a" (C.AppP p (na p)))))
  , Case "pattern-raw-two"
      "RawAppP minimum; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:609 | 2.7: Agda/Syntax/Concrete/Pretty.hs:703"
      (C.RawAppP noRange (L2.List2 p p []))
  , Case "pattern-raw-many"
      "RawAppP several; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:609 | 2.7: Agda/Syntax/Concrete/Pretty.hs:703"
      (C.RawAppP noRange (L2.List2 p p [p]))
  , Case "pattern-op"
      "OpAppP and ordinary-only renderOpApp; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:610; Agda/Syntax/Concrete/Pretty.hs:640; Agda/Syntax/Concrete/Pretty.hs:643; Agda/Syntax/Concrete/Pretty.hs:649; Agda/Syntax/Concrete/Pretty.hs:656; Agda/Syntax/Concrete/Pretty.hs:657 | 2.7: Agda/Syntax/Concrete/Pretty.hs:704; Agda/Syntax/Concrete/Pretty.hs:734; Agda/Syntax/Concrete/Pretty.hs:737; Agda/Syntax/Concrete/Pretty.hs:743; Agda/Syntax/Concrete/Pretty.hs:750; Agda/Syntax/Concrete/Pretty.hs:751"
      (C.OpAppP noRange op amb (ne [na p,na (C.ParenP noRange p)]))
  , Case "pattern-hidden"
      "HiddenP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:611 | 2.7: Agda/Syntax/Concrete/Pretty.hs:705"
      (C.HiddenP noRange (Named Nothing p))
  , Case "pattern-instance"
      "InstanceP labeled; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:612 | 2.7: Agda/Syntax/Concrete/Pretty.hs:706"
      (C.InstanceP noRange (named "a" p))
  , Case "pattern-paren"
      "ParenP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:707"
      (C.ParenP noRange (C.AppP p (na p)))
  , Case "pattern-wild"
      "WildP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:614 | 2.7: Agda/Syntax/Concrete/Pretty.hs:708"
      (C.WildP noRange)
  , Case "pattern-as"
      "AsP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:615 | 2.7: Agda/Syntax/Concrete/Pretty.hs:709"
      (C.AsP noRange (n "a") (C.AppP p (na p)))
  , Case "pattern-dot"
      "DotP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:616 | 2.7: Agda/Syntax/Concrete/Pretty.hs:710"
      (dotP app)
  , Case "pattern-absurd"
      "AbsurdP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:617 | 2.7: Agda/Syntax/Concrete/Pretty.hs:711"
      (C.AbsurdP noRange)
  , Case "pattern-lit"
      "LitP negative literal; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:618 | 2.7: Agda/Syntax/Concrete/Pretty.hs:712"
      (C.LitP noRange (LitNat (-1)))
  , Case "pattern-quote"
      "QuoteP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:619 | 2.7: Agda/Syntax/Concrete/Pretty.hs:713"
      (C.QuoteP noRange)
  , Case "pattern-rec-empty"
      "RecP empty; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:620; Agda/Syntax/Concrete/Pretty.hs:66 | 2.7: Agda/Syntax/Concrete/Pretty.hs:714; Agda/Syntax/Concrete/Pretty.hs:68"
      (recP noRange [])
  , Case "pattern-rec-one"
      "RecP one; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:620 | 2.7: Agda/Syntax/Concrete/Pretty.hs:714"
      (recP noRange [C.FieldAssignment (n "f") p])
  , Case "pattern-rec-many"
      "RecP several; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:620; Agda/Syntax/Concrete/Pretty.hs:66 | 2.7: Agda/Syntax/Concrete/Pretty.hs:714; Agda/Syntax/Concrete/Pretty.hs:68"
      (recP noRange [C.FieldAssignment (n "f") p,C.FieldAssignment (n "g") (C.AppP p (na p))])
  , Case "pattern-equal-one"
      "EqualP one equation; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:621 | 2.7: Agda/Syntax/Concrete/Pretty.hs:715"
      (C.EqualP noRange (ne [(x,y)]))
  , Case "pattern-equal-many"
      "EqualP several compound equations; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:621 | 2.7: Agda/Syntax/Concrete/Pretty.hs:715"
      (C.EqualP noRange (ne [(app,x),(y,app)]))
  , Case "pattern-ellipsis-none"
      "EllipsisP Nothing; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:622 | 2.7: Agda/Syntax/Concrete/Pretty.hs:716"
      (C.EllipsisP noRange Nothing)
  , Case "pattern-ellipsis-just"
      "EllipsisP Just ignored expansion; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:622 | 2.7: Agda/Syntax/Concrete/Pretty.hs:716"
      (C.EllipsisP noRange (Just p))
  , Case "pattern-with"
      "WithP compound child; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601 | 2.8: Agda/Syntax/Concrete/Pretty.hs:623 | 2.7: Agda/Syntax/Concrete/Pretty.hs:717"
      (C.WithP noRange (C.AppP p (na p)))
  , Case "relevance-rel-inferred"
      "Relevance origin/fallback rel-inferred; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910 | 2.8: Agda/Syntax/Common.hs:1734 | 2.7: Agda/Syntax/Concrete/Pretty.hs:127"
      relevantI
  , Case "relevance-irr-inferred"
      "Relevance origin/fallback irr-inferred; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910 | 2.8: Agda/Syntax/Common.hs:1735; Agda/Syntax/Common.hs:1059 | 2.7: Agda/Syntax/Concrete/Pretty.hs:128"
      irrelevantI
  , Case "relevance-shape-inferred"
      "Relevance origin/fallback shape-inferred; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910 | 2.8: Agda/Syntax/Common.hs:1736; Agda/Syntax/Common.hs:1059 | 2.7: Agda/Syntax/Concrete/Pretty.hs:129"
      shapeIrrI
  , Case "quantity-zero-inferred"
      "Quantity origin/fallback zero-inferred; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229 | 2.8: Agda/Syntax/Common.hs:1059 | 2.7: Agda/Syntax/Common.hs:923"
      (Quantity0 Q0Inferred)
  , Case "quantity-zero"
      "Quantity origin/fallback zero; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229 | 2.8: Agda/Syntax/Common.hs:1059 | 2.7: Agda/Syntax/Common.hs:923"
      (Quantity0 (Q0 noRange))
  , Case "quantity-erased"
      "Quantity origin/fallback erased; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229 | 2.8: Agda/Syntax/Common.hs:1059 | 2.7: Agda/Syntax/Common.hs:923"
      (Quantity0 (Q0Erased noRange))
  , Case "quantity-one-inferred"
      "Quantity origin/fallback one-inferred; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229 | 2.8: Agda/Syntax/Common.hs:1060; Agda/Syntax/Common.hs:1059 | 2.7: Agda/Syntax/Common.hs:923; Agda/Syntax/Common.hs:923"
      (Quantity1 Q1Inferred)
  , Case "quantity-one"
      "Quantity origin/fallback one; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229 | 2.8: Agda/Syntax/Common.hs:1060; Agda/Syntax/Common.hs:1059 | 2.7: Agda/Syntax/Common.hs:923; Agda/Syntax/Common.hs:923"
      (Quantity1 (Q1 noRange))
  , Case "quantity-linear"
      "Quantity origin/fallback linear; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229 | 2.8: Agda/Syntax/Common.hs:1060; Agda/Syntax/Common.hs:1059 | 2.7: Agda/Syntax/Common.hs:923; Agda/Syntax/Common.hs:923"
      (Quantity1 (Q1Linear noRange))
  , Case "quantity-omega-inferred"
      "Quantity origin/fallback omega-inferred; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229 | 2.8: Agda/Syntax/Common.hs:1061 | 2.7: Agda/Syntax/Common.hs:923"
      (Quantityω QωInferred)
  , Case "quantity-omega"
      "Quantity origin/fallback omega; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229 | 2.8: Agda/Syntax/Common.hs:1061 | 2.7: Agda/Syntax/Common.hs:923"
      (Quantityω (Qω noRange))
  , Case "quantity-plenty"
      "Quantity origin/fallback plenty; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229 | 2.8: Agda/Syntax/Common.hs:1061 | 2.7: Agda/Syntax/Common.hs:923"
      (Quantityω (QωPlenty noRange))
  , Case "cohesion-flat"
      "Cohesion flat; src/Render/Common.hs:129; Agda/Syntax/Common.hs:2146 | 2.8: Agda/Syntax/Common.hs:1882 | 2.7: Agda/Syntax/Common.hs:1480"
      (Flat)
  , Case "cohesion-continuous"
      "Cohesion continuous; src/Render/Common.hs:129; Agda/Syntax/Common.hs:2146 | 2.8: Agda/Syntax/Common.hs:1883 | 2.7: Agda/Syntax/Common.hs:1480"
      (Continuous)
  , Case "cohesion-squash"
      "Cohesion squash; src/Render/Common.hs:129; Agda/Syntax/Common.hs:2146 | 2.8: Agda/Syntax/Common.hs:1884 | 2.7: Agda/Syntax/Common.hs:1480"
      (Squash)
  , Case "q0origin-inferred"
      "constructor inferred; src/Render/Common.hs:103; Agda/Syntax/Common.hs:1061 | 2.8: Agda/Syntax/Common.hs:891 | 2.7: Agda/Syntax/Common.hs:772"
      (Q0Inferred)
  , Case "q0origin-zero"
      "constructor zero; src/Render/Common.hs:103; Agda/Syntax/Common.hs:1061 | 2.8: Agda/Syntax/Common.hs:892 | 2.7: Agda/Syntax/Common.hs:772"
      (Q0 r1)
  , Case "q0origin-erased"
      "constructor erased; src/Render/Common.hs:103; Agda/Syntax/Common.hs:1061 | 2.8: Agda/Syntax/Common.hs:893 | 2.7: Agda/Syntax/Common.hs:772"
      (Q0Erased r1)
  , Case "q1origin-inferred"
      "constructor inferred; src/Render/Common.hs:109; Agda/Syntax/Common.hs:1108 | 2.8: Agda/Syntax/Common.hs:938 | 2.7: Agda/Syntax/Common.hs:814"
      (Q1Inferred)
  , Case "q1origin-one"
      "constructor one; src/Render/Common.hs:109; Agda/Syntax/Common.hs:1108 | 2.8: Agda/Syntax/Common.hs:939 | 2.7: Agda/Syntax/Common.hs:814"
      (Q1 r1)
  , Case "q1origin-linear"
      "constructor linear; src/Render/Common.hs:109; Agda/Syntax/Common.hs:1108 | 2.8: Agda/Syntax/Common.hs:940 | 2.7: Agda/Syntax/Common.hs:814"
      (Q1Linear r1)
  , Case "qωorigin-inferred"
      "constructor inferred; src/Render/Common.hs:123; Agda/Syntax/Common.hs:1156 | 2.8: Agda/Syntax/Common.hs:986 | 2.7: Agda/Syntax/Common.hs:855"
      (QωInferred)
  , Case "qωorigin-omega"
      "constructor omega; src/Render/Common.hs:123; Agda/Syntax/Common.hs:1156 | 2.8: Agda/Syntax/Common.hs:987 | 2.7: Agda/Syntax/Common.hs:855"
      (Qω r1)
  , Case "qωorigin-plenty"
      "constructor plenty; src/Render/Common.hs:123; Agda/Syntax/Common.hs:1156 | 2.8: Agda/Syntax/Common.hs:988 | 2.7: Agda/Syntax/Common.hs:855"
      (QωPlenty r1)
  , Case "lock-none"
      "constructor none; src/Render/Common.hs:192; Agda/Syntax/Common.hs:2022 | 2.8: Agda/Syntax/Common.hs:1845 | 2.7: Agda/Syntax/Common.hs:1449"
      (IsNotLock)
  , Case "lock-lock"
      "constructor lock; src/Render/Common.hs:192; Agda/Syntax/Common.hs:2022 | 2.8: Agda/Syntax/Common.hs:1843 | 2.7: Agda/Syntax/Common.hs:1449"
      (IsLock LockOLock)
  , Case "lock-tick"
      "constructor tick; src/Render/Common.hs:192; Agda/Syntax/Common.hs:2022 | 2.8: Agda/Syntax/Common.hs:1844 | 2.7: Agda/Syntax/Common.hs:1449"
      (IsLock LockOTick)
  , Case "induction-inductive"
      "constructor inductive; src/Render/Common.hs:218; Agda/Syntax/Common.hs:437 | 2.8: Agda/Syntax/Common.hs:276 | 2.7: Agda/Syntax/Common.hs:220"
      (Inductive)
  , Case "induction-coinductive"
      "constructor coinductive; src/Render/Common.hs:218; Agda/Syntax/Common.hs:437 | 2.8: Agda/Syntax/Common.hs:277 | 2.7: Agda/Syntax/Common.hs:221"
      (CoInductive)
  , Case "overlapmode-defaultoverlap"
      "constructor defaultoverlap; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499 | 2.8: Agda/Syntax/Common.hs:344 | 2.7: Agda/Syntax/Common.hs:288"
      (DefaultOverlap)
  , Case "overlapmode-overlappable"
      "constructor overlappable; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499 | 2.8: Agda/Syntax/Common.hs:339 | 2.7: Agda/Syntax/Common.hs:283"
      (Overlappable)
  , Case "overlapmode-overlapping"
      "constructor overlapping; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499 | 2.8: Agda/Syntax/Common.hs:340 | 2.7: Agda/Syntax/Common.hs:284"
      (Overlapping)
  , Case "overlapmode-overlaps"
      "constructor overlaps; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499 | 2.8: Agda/Syntax/Common.hs:342 | 2.7: Agda/Syntax/Common.hs:286"
      (Overlaps)
  , Case "overlapmode-incoherent"
      "constructor incoherent; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499 | 2.8: Agda/Syntax/Common.hs:341 | 2.7: Agda/Syntax/Common.hs:285"
      (Incoherent)
  , Case "overlapmode-fieldoverlap"
      "constructor fieldoverlap; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499 | 2.8: Agda/Syntax/Common.hs:343 | 2.7: Agda/Syntax/Common.hs:287"
      (FieldOverlap)
  , Case "namedbinding-visible-default"
      "withHiding=True; visible; default; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:244; Agda/Syntax/Concrete/Pretty.hs:227; Agda/Syntax/Concrete/Pretty.hs:262 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312; Agda/Syntax/Concrete/Pretty.hs:315; Agda/Syntax/Concrete/Pretty.hs:302; Agda/Syntax/Concrete/Pretty.hs:331"
      (NamedBinding True (Arg (setHiding NotHidden (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-default"
      "typed domain visible; default; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Common.hs:1728; Agda/Syntax/Concrete/Pretty.hs:74; Agda/Syntax/Concrete/Pretty.hs:78 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:82; Agda/Syntax/Concrete/Pretty.hs:107; Agda/Syntax/Concrete/Pretty.hs:111"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-rel-inferred"
      "withHiding=True; visible; rel-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance relevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-rel-inferred"
      "typed domain visible; rel-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance relevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-irr-inferred"
      "withHiding=True; visible; irr-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance irrelevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-irr-inferred"
      "typed domain visible; irr-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance irrelevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-shape-inferred"
      "withHiding=True; visible; shape-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance shapeIrrI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-shape-inferred"
      "typed domain visible; shape-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance shapeIrrI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-zero-inferred"
      "withHiding=True; visible; zero-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:262 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312; Agda/Syntax/Concrete/Pretty.hs:331"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-zero-inferred"
      "typed domain visible; zero-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-zero"
      "withHiding=True; visible; zero; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-zero"
      "typed domain visible; zero; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-erased"
      "withHiding=True; visible; erased; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-erased"
      "typed domain visible; erased; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-one-inferred"
      "withHiding=True; visible; one-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-one-inferred"
      "typed domain visible; one-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-one"
      "withHiding=True; visible; one; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-one"
      "typed domain visible; one; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-linear"
      "withHiding=True; visible; linear; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-linear"
      "typed domain visible; linear; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-omega-inferred"
      "withHiding=True; visible; omega-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-omega-inferred"
      "typed domain visible; omega-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-omega"
      "withHiding=True; visible; omega; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-omega"
      "typed domain visible; omega; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-plenty"
      "withHiding=True; visible; plenty; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-plenty"
      "typed domain visible; plenty; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-flat"
      "withHiding=True; visible; flat; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:262 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312; Agda/Syntax/Concrete/Pretty.hs:331"
      (NamedBinding True (Arg (setHiding NotHidden (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-flat"
      "typed domain visible; flat; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Common.hs:2037 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Common.hs:1624"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-continuous"
      "withHiding=True; visible; continuous; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-continuous"
      "typed domain visible; continuous; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-squash"
      "withHiding=True; visible; squash; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-squash"
      "typed domain visible; squash; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-lock"
      "withHiding=True; visible; lock; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:262 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312; Agda/Syntax/Concrete/Pretty.hs:331"
      (NamedBinding True (Arg (setHiding NotHidden (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-lock"
      "typed domain visible; lock; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-tick"
      "withHiding=True; visible; tick; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding NotHidden (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-tick"
      "typed domain visible; tick; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-default"
      "withHiding=True; hidden; default; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-default"
      "typed domain hidden; default; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-rel-inferred"
      "withHiding=True; hidden; rel-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance relevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-rel-inferred"
      "typed domain hidden; rel-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance relevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-irr-inferred"
      "withHiding=True; hidden; irr-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance irrelevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-irr-inferred"
      "typed domain hidden; irr-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance irrelevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-shape-inferred"
      "withHiding=True; hidden; shape-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance shapeIrrI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-shape-inferred"
      "typed domain hidden; shape-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance shapeIrrI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-zero-inferred"
      "withHiding=True; hidden; zero-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-zero-inferred"
      "typed domain hidden; zero-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-zero"
      "withHiding=True; hidden; zero; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-zero"
      "typed domain hidden; zero; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-erased"
      "withHiding=True; hidden; erased; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-erased"
      "typed domain hidden; erased; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-one-inferred"
      "withHiding=True; hidden; one-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-one-inferred"
      "typed domain hidden; one-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-one"
      "withHiding=True; hidden; one; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-one"
      "typed domain hidden; one; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-linear"
      "withHiding=True; hidden; linear; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-linear"
      "typed domain hidden; linear; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-omega-inferred"
      "withHiding=True; hidden; omega-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-omega-inferred"
      "typed domain hidden; omega-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-omega"
      "withHiding=True; hidden; omega; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-omega"
      "typed domain hidden; omega; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-plenty"
      "withHiding=True; hidden; plenty; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-plenty"
      "typed domain hidden; plenty; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-flat"
      "withHiding=True; hidden; flat; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-flat"
      "typed domain hidden; flat; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-continuous"
      "withHiding=True; hidden; continuous; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-continuous"
      "typed domain hidden; continuous; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-squash"
      "withHiding=True; hidden; squash; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-squash"
      "typed domain hidden; squash; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-lock"
      "withHiding=True; hidden; lock; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-lock"
      "typed domain hidden; lock; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-tick"
      "withHiding=True; hidden; tick; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding Hidden (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-tick"
      "typed domain hidden; tick; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-default"
      "withHiding=True; instance; default; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-default"
      "typed domain instance; default; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-rel-inferred"
      "withHiding=True; instance; rel-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance relevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-rel-inferred"
      "typed domain instance; rel-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance relevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-irr-inferred"
      "withHiding=True; instance; irr-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance irrelevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-irr-inferred"
      "typed domain instance; irr-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance irrelevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-shape-inferred"
      "withHiding=True; instance; shape-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance shapeIrrI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-shape-inferred"
      "typed domain instance; shape-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance shapeIrrI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-zero-inferred"
      "withHiding=True; instance; zero-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-zero-inferred"
      "typed domain instance; zero-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-zero"
      "withHiding=True; instance; zero; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-zero"
      "typed domain instance; zero; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-erased"
      "withHiding=True; instance; erased; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-erased"
      "typed domain instance; erased; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-one-inferred"
      "withHiding=True; instance; one-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-one-inferred"
      "typed domain instance; one-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-one"
      "withHiding=True; instance; one; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-one"
      "typed domain instance; one; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-linear"
      "withHiding=True; instance; linear; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-linear"
      "typed domain instance; linear; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-omega-inferred"
      "withHiding=True; instance; omega-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-omega-inferred"
      "typed domain instance; omega-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-omega"
      "withHiding=True; instance; omega; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-omega"
      "typed domain instance; omega; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-plenty"
      "withHiding=True; instance; plenty; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-plenty"
      "typed domain instance; plenty; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-flat"
      "withHiding=True; instance; flat; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-flat"
      "typed domain instance; flat; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-continuous"
      "withHiding=True; instance; continuous; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-continuous"
      "typed domain instance; continuous; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-squash"
      "withHiding=True; instance; squash; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-squash"
      "typed domain instance; squash; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-lock"
      "withHiding=True; instance; lock; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-lock"
      "typed domain instance; lock; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-tick"
      "withHiding=True; instance; tick; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-tick"
      "typed domain instance; tick; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-default"
      "withHiding=True; instance-overlap; default; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-default"
      "typed domain instance-overlap; default; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-rel-inferred"
      "withHiding=True; instance-overlap; rel-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance relevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-rel-inferred"
      "typed domain instance-overlap; rel-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance relevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-irr-inferred"
      "withHiding=True; instance-overlap; irr-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance irrelevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-irr-inferred"
      "typed domain instance-overlap; irr-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance irrelevantI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-shape-inferred"
      "withHiding=True; instance-overlap; shape-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance shapeIrrI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-shape-inferred"
      "typed domain instance-overlap; shape-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance shapeIrrI defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-zero-inferred"
      "withHiding=True; instance-overlap; zero-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-zero-inferred"
      "typed domain instance-overlap; zero-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-zero"
      "withHiding=True; instance-overlap; zero; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-zero"
      "typed domain instance-overlap; zero; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-erased"
      "withHiding=True; instance-overlap; erased; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-erased"
      "typed domain instance-overlap; erased; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-one-inferred"
      "withHiding=True; instance-overlap; one-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-one-inferred"
      "typed domain instance-overlap; one-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-one"
      "withHiding=True; instance-overlap; one; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-one"
      "typed domain instance-overlap; one; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-linear"
      "withHiding=True; instance-overlap; linear; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-linear"
      "typed domain instance-overlap; linear; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-omega-inferred"
      "withHiding=True; instance-overlap; omega-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-omega-inferred"
      "typed domain instance-overlap; omega-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-omega"
      "withHiding=True; instance-overlap; omega; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-omega"
      "typed domain instance-overlap; omega; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-plenty"
      "withHiding=True; instance-overlap; plenty; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-plenty"
      "typed domain instance-overlap; plenty; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-flat"
      "withHiding=True; instance-overlap; flat; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-flat"
      "typed domain instance-overlap; flat; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-continuous"
      "withHiding=True; instance-overlap; continuous; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-continuous"
      "typed domain instance-overlap; continuous; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-squash"
      "withHiding=True; instance-overlap; squash; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-squash"
      "typed domain instance-overlap; squash; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-lock"
      "withHiding=True; instance-overlap; lock; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-lock"
      "typed domain instance-overlap; lock; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-tick"
      "withHiding=True; instance-overlap; tick; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-tick"
      "typed domain instance-overlap; tick; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-no-hiding"
      "withHiding=False suppresses all attributes, retains label; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:244 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312; Agda/Syntax/Concrete/Pretty.hs:315"
      (NamedBinding False (arg Hidden (named "label" (C.mkBinder_ (n "x")))))
  , Case "namedbinding-label-same"
      "isLabeled hidden label equals binder name; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:227 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312; Agda/Syntax/Concrete/Pretty.hs:302"
      (NamedBinding True (arg Hidden (named "x" (C.mkBinder_ (n "x")))))
  , Case "namedbinding-label-different"
      "isLabeled hidden label differs; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:227 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312; Agda/Syntax/Concrete/Pretty.hs:302"
      (NamedBinding True (arg Hidden (named "a" (C.mkBinder_ (n "x")))))
  , Case "namedbinding-label-visible"
      "isLabeled visible ignores differing label; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:227 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312; Agda/Syntax/Concrete/Pretty.hs:302"
      (NamedBinding True (arg NotHidden (named "a" (C.mkBinder_ (n "x")))))
  , Case "namedbinding-instance-label"
      "isLabeled instance label differs; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (arg (Instance NoOverlap) (named "a" (C.mkBinder_ (n "x")))))
  , Case "namedbinding-tactic"
      "tactic alone triggers visible parentheses; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:262 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312; Agda/Syntax/Concrete/Pretty.hs:331"
      (NamedBinding True (na (binder Nothing ((bn "x") { C.bnameTactic = tac }))))
  , Case "namedbinding-all"
      "composed attribute order and explicit relevance spacing; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312"
      (NamedBinding True (Arg (rewriteAnn (setLock (IsLock LockOTick) (modInfo (modality irrelevantDot (Quantity0 Q0Inferred) Flat polPos)))) (Named Nothing (binder (Just p) ((bn "x") { C.bnameTactic = tac, C.bnameIsFinite = True })))))
  , Case "tbind-meta"
      "TBind anonymous underscore takes domain-free branch; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:270 | 2.7: Agda/Syntax/Concrete/Pretty.hs:340"
      (tb meta :: C.TypedBinding)
  , Case "tbind-named-meta"
      "named underscore takes typed branch; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (tb (C.Underscore noRange (Just "_A")) :: C.TypedBinding)
  , Case "tbind-many-meta"
      "meta branch applies NamedBinding to each binder; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:270 | 2.7: Agda/Syntax/Concrete/Pretty.hs:340"
      (C.TBind noRange (L1.fromList [b "x",arg Hidden (named "a" (C.mkBinder_ (n "y")))]) meta :: C.TypedBinding)
  , Case "tbind-group-same"
      "groupBinds merges consecutive equal ArgInfo; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Concrete/Pretty.hs:285; Agda/Syntax/Concrete/Pretty.hs:288 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:354; Agda/Syntax/Concrete/Pretty.hs:357"
      (C.TBind noRange (L1.fromList [b "x",b "y",b "z"]) x :: C.TypedBinding)
  , Case "tbind-group-different"
      "groupBinds splits differing ArgInfo and continues; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Concrete/Pretty.hs:288; Agda/Syntax/Concrete/Pretty.hs:290 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:357; Agda/Syntax/Concrete/Pretty.hs:359"
      (C.TBind noRange (L1.fromList [b "x",setHiding Hidden (b "y"),b "z"]) x :: C.TypedBinding)
  , Case "tbind-group-label-first"
      "groupBinds labeled head singleton; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Concrete/Pretty.hs:287 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:356"
      (C.TBind noRange (L1.fromList [arg Hidden (named "a" (C.mkBinder_ (n "x"))),setHiding Hidden (b "y")]) x :: C.TypedBinding)
  , Case "tbind-group-label-later"
      "groupBinds span stops at labeled later binder; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Concrete/Pretty.hs:287; Agda/Syntax/Concrete/Pretty.hs:290 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:356; Agda/Syntax/Concrete/Pretty.hs:359"
      (C.TBind noRange (L1.fromList [setHiding Hidden (b "x"),arg Hidden (named "a" (C.mkBinder_ (n "y"))),setHiding Hidden (b "z")]) x :: C.TypedBinding)
  , Case "tbind-group-same-label"
      "equal hidden label is not labeled and can group; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Concrete/Pretty.hs:288; Agda/Syntax/Concrete/Pretty.hs:290 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:357; Agda/Syntax/Concrete/Pretty.hs:359"
      (C.TBind noRange (L1.fromList [arg Hidden (named "x" (C.mkBinder_ (n "x"))),setHiding Hidden (b "y")]) x :: C.TypedBinding)
  , Case "tbind-finite"
      "Agda prettyFiniteness True; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Concrete/Pretty.hs:74 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:107"
      (C.TBind noRange (L1.singleton (na (binder Nothing ((bn "x") { C.bnameIsFinite = True })))) x :: C.TypedBinding)
  , Case "tbind-tactic"
      "typed binder tactic attribute; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Concrete/Pretty.hs:78 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:111"
      (C.TBind noRange (L1.singleton (na (binder Nothing ((bn "x") { C.bnameTactic = tac })))) app :: C.TypedBinding)
  , Case "tbind-underscore-attributes"
      "quantity/cohesion helpers applied to underscore name plus colon; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342"
      (C.TBind noRange (L1.singleton (Arg (setCohesion Flat (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ anon)))) x :: C.TypedBinding)
  , Case "tbind-tlet-one"
      "TLet singleton; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:269 | 2.7: Agda/Syntax/Concrete/Pretty.hs:339"
      (C.TLet noRange (L1.singleton sig) :: C.TypedBinding)
  , Case "tbind-tlet-many"
      "TLet several; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:269 | 2.7: Agda/Syntax/Concrete/Pretty.hs:339"
      (C.TLet noRange (L1.fromList [sig,sig]) :: C.TypedBinding)
  , Case "tbind-visible-finite"
      "visible finiteness with tactic, lock, polarity, rewrite; attribute order; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Concrete/Pretty.hs:74 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:107"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (rewriteAnn (setLock (IsLock LockOLock) (setPol polNeg defaultArgInfo)))) (Named Nothing (binder Nothing ((bn "x") { C.bnameIsFinite = True, C.bnameTactic = tac }))))) app :: C.TypedBinding)
  , Case "tbind-hidden-finite"
      "hidden finiteness with tactic, lock, polarity, rewrite; attribute order; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Concrete/Pretty.hs:74 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:107"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (rewriteAnn (setLock (IsLock LockOLock) (setPol polNeg defaultArgInfo)))) (Named Nothing (binder Nothing ((bn "x") { C.bnameIsFinite = True, C.bnameTactic = tac }))))) app :: C.TypedBinding)
  , Case "tbind-instance-finite"
      "instance finiteness with tactic, lock, polarity, rewrite; attribute order; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Concrete/Pretty.hs:74 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:107"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (rewriteAnn (setLock (IsLock LockOLock) (setPol polNeg defaultArgInfo)))) (Named Nothing (binder Nothing ((bn "x") { C.bnameIsFinite = True, C.bnameTactic = tac }))))) app :: C.TypedBinding)
  , Case "tbind-instance-overlap-finite"
      "instance-overlap finiteness with tactic, lock, polarity, rewrite; attribute order; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Concrete/Pretty.hs:74 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:107"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (rewriteAnn (setLock (IsLock LockOLock) (setPol polNeg defaultArgInfo)))) (Named Nothing (binder Nothing ((bn "x") { C.bnameIsFinite = True, C.bnameTactic = tac }))))) app :: C.TypedBinding)
  , Case "binder-userbindername-none"
      "binder origin UserBinderName; none; src/Render/Concrete.hs:193; Agda/Syntax/Concrete/Pretty.hs:238 | 2.8: Agda/Syntax/Concrete/Pretty.hs:233; Agda/Syntax/Concrete/Pretty.hs:234 | 2.7: Agda/Syntax/Concrete/Pretty.hs:308; Agda/Syntax/Concrete/Pretty.hs:309"
      (binder Nothing (bn "x"))
  , Case "binder-userbindername-pattern"
      "binder origin UserBinderName; pattern; src/Render/Concrete.hs:193; Agda/Syntax/Concrete/Pretty.hs:238 | 2.8: Agda/Syntax/Concrete/Pretty.hs:233; Agda/Syntax/Concrete/Pretty.hs:234 | 2.7: Agda/Syntax/Concrete/Pretty.hs:308; Agda/Syntax/Concrete/Pretty.hs:309"
      (binder (Just (C.AppP p (na p))) (bn "x"))
  , Case "boundname"
      "BName ignores fixity/tactic/finiteness; src/Render/Concrete.hs:190; Agda/Syntax/Concrete/Pretty.hs:224 | 2.8: Agda/Syntax/Concrete/Pretty.hs:219 | 2.7: Agda/Syntax/Concrete/Pretty.hs:294"
      (C.BName (n "x") (Fixity' fx [] r1) tac True)
  , Case "lambinding-free"
      "DomainFree; src/Render/Concrete.hs:278; Agda/Syntax/Concrete/Pretty.hs:272 | 2.8: Agda/Syntax/Concrete/Pretty.hs:265 | 2.7: Agda/Syntax/Concrete/Pretty.hs:335"
      (lb)
  , Case "lambinding-full"
      "DomainFull; src/Render/Concrete.hs:278; Agda/Syntax/Concrete/Pretty.hs:272 | 2.8: Agda/Syntax/Concrete/Pretty.hs:266 | 2.7: Agda/Syntax/Concrete/Pretty.hs:336"
      (C.DomainFull (tb x))
  , Case "tactic-none"
      "Nothing -> empty; src/Render/Concrete.hs:33; Agda/Syntax/Concrete/Pretty.hs:85 | 2.8: Agda/Syntax/Concrete/Pretty.hs:81; Agda/Syntax/Concrete/Pretty.hs:82 | 2.7: Agda/Syntax/Concrete/Pretty.hs:114; Agda/Syntax/Concrete/Pretty.hs:115"
      (tac0)
  , Case "tactic-just"
      "Just nonempty -> @(tactic ...); src/Render/Concrete.hs:33; Agda/Syntax/Concrete/Pretty.hs:85 | 2.8: Agda/Syntax/Concrete/Pretty.hs:81; Agda/Syntax/Concrete/Pretty.hs:82 | 2.7: Agda/Syntax/Concrete/Pretty.hs:114; Agda/Syntax/Concrete/Pretty.hs:115"
      (tac)
  , Case "tactic-just-empty"
      "Just expression printing empty -> empty; src/Render/Concrete.hs:33; Agda/Syntax/Concrete/Pretty.hs:85 | 2.8: Agda/Syntax/Concrete/Pretty.hs:81; Agda/Syntax/Concrete/Pretty.hs:82 | 2.7: Agda/Syntax/Concrete/Pretty.hs:114; Agda/Syntax/Concrete/Pretty.hs:115"
      (C.TacticAttribute (Just (Ranged noRange (C.Underscore noRange (Just "")))))
  , Case "tel-empty"
      "no binders; no forall; src/Render/Concrete.hs:312; Agda/Syntax/Concrete/Pretty.hs:303 | 2.8: Agda/Syntax/Concrete/Pretty.hs:295; Agda/Syntax/Concrete/Pretty.hs:296 | 2.7: Agda/Syntax/Concrete/Pretty.hs:364; Agda/Syntax/Concrete/Pretty.hs:365"
      (Tel [])
  , Case "tel-one"
      "one typed binder; no forall; src/Render/Concrete.hs:312; Agda/Syntax/Concrete/Pretty.hs:303 | 2.8: Agda/Syntax/Concrete/Pretty.hs:295; Agda/Syntax/Concrete/Pretty.hs:296 | 2.7: Agda/Syntax/Concrete/Pretty.hs:364; Agda/Syntax/Concrete/Pretty.hs:365"
      (Tel [tb x])
  , Case "tel-many"
      "several including TLet; no forall; src/Render/Concrete.hs:312; Agda/Syntax/Concrete/Pretty.hs:303 | 2.8: Agda/Syntax/Concrete/Pretty.hs:295; Agda/Syntax/Concrete/Pretty.hs:296 | 2.7: Agda/Syntax/Concrete/Pretty.hs:364; Agda/Syntax/Concrete/Pretty.hs:365"
      (Tel [tb x,C.TLet noRange (L1.singleton sig),tb y])
  , Case "tel-meta"
      "anonymous meta adds forall; src/Render/Concrete.hs:312; Agda/Syntax/Concrete/Pretty.hs:303 | 2.8: Agda/Syntax/Concrete/Pretty.hs:295; Agda/Syntax/Concrete/Pretty.hs:296; Agda/Syntax/Concrete/Pretty.hs:299 | 2.7: Agda/Syntax/Concrete/Pretty.hs:364; Agda/Syntax/Concrete/Pretty.hs:365; Agda/Syntax/Concrete/Pretty.hs:368"
      (Tel [tb meta])
  , Case "tel-mixed"
      "any isMeta checks later binders, keeps typed and let bindings; src/Render/Concrete.hs:312; Agda/Syntax/Concrete/Pretty.hs:303 | 2.8: Agda/Syntax/Concrete/Pretty.hs:295; Agda/Syntax/Concrete/Pretty.hs:296 | 2.7: Agda/Syntax/Concrete/Pretty.hs:364; Agda/Syntax/Concrete/Pretty.hs:365"
      (Tel [tb x,C.TLet noRange (L1.singleton sig),tb meta])
  , Case "expr-smash-equal"
      "Pi/smashTel equal; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311 | 2.8: Agda/Syntax/Concrete/Pretty.hs:161; Agda/Syntax/Concrete/Pretty.hs:305 | 2.7: Agda/Syntax/Concrete/Pretty.hs:237; Agda/Syntax/Concrete/Pretty.hs:374"
      (C.Pi (L1.fromList [tb x,tb x,tb x]) y)
  , Case "expr-smash-different"
      "Pi/smashTel different; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311 | 2.8: Agda/Syntax/Concrete/Pretty.hs:161; Agda/Syntax/Concrete/Pretty.hs:306 | 2.7: Agda/Syntax/Concrete/Pretty.hs:237; Agda/Syntax/Concrete/Pretty.hs:375"
      (C.Pi (L1.fromList [tb x,tb y]) y)
  , Case "expr-smash-range-different"
      "Pi/smashTel range-different; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311 | 2.8: Agda/Syntax/Concrete/Pretty.hs:161; Agda/Syntax/Concrete/Pretty.hs:305 | 2.7: Agda/Syntax/Concrete/Pretty.hs:237; Agda/Syntax/Concrete/Pretty.hs:374"
      (C.Pi (L1.fromList [tb (C.Ident (C.QName (setRange r1 (n "A")))),tb (C.Ident (C.QName (setRange r2 (n "A"))))]) y)
  , Case "expr-smash-range-none-real"
      "Pi/smashTel range-none-real; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311 | 2.8: Agda/Syntax/Concrete/Pretty.hs:161; Agda/Syntax/Concrete/Pretty.hs:305 | 2.7: Agda/Syntax/Concrete/Pretty.hs:237; Agda/Syntax/Concrete/Pretty.hs:374"
      (C.Pi (L1.fromList [tb (C.Ident (q "A")),tb (C.Ident (C.QName (setRange r1 (n "A"))))]) y)
  , Case "expr-smash-same-text-structure"
      "Pi/smashTel same-text-structure; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311 | 2.8: Agda/Syntax/Concrete/Pretty.hs:161; Agda/Syntax/Concrete/Pretty.hs:305 | 2.7: Agda/Syntax/Concrete/Pretty.hs:237; Agda/Syntax/Concrete/Pretty.hs:374"
      (C.Pi (L1.fromList [tb x,tb (C.Generalized x)]) y)
  , Case "expr-smash-intervening-let"
      "Pi/smashTel intervening-let; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311 | 2.8: Agda/Syntax/Concrete/Pretty.hs:161; Agda/Syntax/Concrete/Pretty.hs:306 | 2.7: Agda/Syntax/Concrete/Pretty.hs:237; Agda/Syntax/Concrete/Pretty.hs:375"
      (C.Pi (L1.fromList [tb x,C.TLet noRange (L1.singleton sig),tb x]) y)
  , Case "expr-smash-meta-merge"
      "Pi/smashTel meta-merge; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311 | 2.8: Agda/Syntax/Concrete/Pretty.hs:161; Agda/Syntax/Concrete/Pretty.hs:305 | 2.7: Agda/Syntax/Concrete/Pretty.hs:237; Agda/Syntax/Concrete/Pretty.hs:374"
      (C.Pi (L1.fromList [tb meta,tb meta]) y)
  , Case "expr-smash-meta-range"
      "Pi/smashTel meta-range; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311 | 2.8: Agda/Syntax/Concrete/Pretty.hs:161; Agda/Syntax/Concrete/Pretty.hs:305 | 2.7: Agda/Syntax/Concrete/Pretty.hs:237; Agda/Syntax/Concrete/Pretty.hs:374"
      (C.Pi (L1.fromList [tb meta,tb (C.Underscore r1 Nothing)]) y)
  , Case "expr-smash-named-meta-no-forall"
      "Pi/smashTel named-meta-no-forall; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311 | 2.8: Agda/Syntax/Concrete/Pretty.hs:161; Agda/Syntax/Concrete/Pretty.hs:299 | 2.7: Agda/Syntax/Concrete/Pretty.hs:237; Agda/Syntax/Concrete/Pretty.hs:368"
      (C.Pi (L1.fromList [tb (C.Underscore noRange (Just "_A"))]) y)
  , Case "arg-visible-userwritten-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin UserWritten (setHiding NotHidden defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-visible-userwritten-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin UserWritten (setHiding NotHidden defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-visible-substitution-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin Substitution (setHiding NotHidden defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-visible-substitution-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin Substitution (setHiding NotHidden defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-hidden-userwritten-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin UserWritten (setHiding Hidden defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-hidden-userwritten-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin UserWritten (setHiding Hidden defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-hidden-substitution-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin Substitution (setHiding Hidden defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-hidden-substitution-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin Substitution (setHiding Hidden defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-userwritten-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin UserWritten (setHiding (Instance NoOverlap) defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-userwritten-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin UserWritten (setHiding (Instance NoOverlap) defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-substitution-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin Substitution (setHiding (Instance NoOverlap) defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-substitution-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin Substitution (setHiding (Instance NoOverlap) defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-overlap-userwritten-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin UserWritten (setHiding (Instance YesOverlap) defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-overlap-userwritten-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin UserWritten (setHiding (Instance YesOverlap) defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-overlap-substitution-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin Substitution (setHiding (Instance YesOverlap) defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-overlap-substitution-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965 | 2.8: Agda/Syntax/Common.hs:2675; Agda/Syntax/Common.hs:2676; Agda/Syntax/Common.hs:2678 | 2.7: Agda/Syntax/Concrete/Pretty.hs:687; Agda/Syntax/Concrete/Pretty.hs:688; Agda/Syntax/Concrete/Pretty.hs:690"
      (Arg (setOrigin Substitution (setHiding (Instance YesOverlap) defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "named-none"
      "Named at precedence zero; none; src/Render/Concrete.hs:760; Agda/Syntax/Common.hs:3190 | 2.8: Agda/Syntax/Common.hs:2899; Agda/Syntax/Common.hs:2900 | 2.7: Agda/Syntax/Concrete/Pretty.hs:694; Agda/Syntax/Concrete/Pretty.hs:695"
      (Named Nothing app :: Named_ C.Expr)
  , Case "named-just"
      "Named at precedence zero; just; src/Render/Concrete.hs:760; Agda/Syntax/Common.hs:3190 | 2.8: Agda/Syntax/Common.hs:2898; Agda/Syntax/Common.hs:2900 | 2.7: Agda/Syntax/Concrete/Pretty.hs:693; Agda/Syntax/Concrete/Pretty.hs:695"
      (named "a" app)
  , Case "named-empty-label"
      "Named at precedence zero; empty-label; src/Render/Concrete.hs:760; Agda/Syntax/Common.hs:3190 | 2.8: Agda/Syntax/Common.hs:2898; Agda/Syntax/Common.hs:2900 | 2.7: Agda/Syntax/Concrete/Pretty.hs:693; Agda/Syntax/Concrete/Pretty.hs:695"
      (named "" x)
  , Case "withhiding-visible"
      "WithHiding visible; src/Render/Concrete.hs:40; Agda/Syntax/Common.hs:705 | 2.8: Agda/Syntax/Common.hs:543; Agda/Syntax/Common.hs:541 | 2.7: Agda/Syntax/Concrete/Pretty.hs:123; Agda/Syntax/Concrete/Pretty.hs:79"
      (WithHiding NotHidden app)
  , Case "withhiding-hidden"
      "WithHiding hidden; src/Render/Concrete.hs:40; Agda/Syntax/Common.hs:705 | 2.8: Agda/Syntax/Common.hs:543; Agda/Syntax/Common.hs:539 | 2.7: Agda/Syntax/Concrete/Pretty.hs:123; Agda/Syntax/Concrete/Pretty.hs:77"
      (WithHiding Hidden app)
  , Case "withhiding-instance"
      "WithHiding instance; src/Render/Concrete.hs:40; Agda/Syntax/Common.hs:705 | 2.8: Agda/Syntax/Common.hs:543; Agda/Syntax/Common.hs:540 | 2.7: Agda/Syntax/Concrete/Pretty.hs:123; Agda/Syntax/Concrete/Pretty.hs:78"
      (WithHiding (Instance NoOverlap) app)
  , Case "withhiding-instance-overlap"
      "WithHiding instance-overlap; src/Render/Concrete.hs:40; Agda/Syntax/Common.hs:705 | 2.8: Agda/Syntax/Common.hs:543; Agda/Syntax/Common.hs:540 | 2.7: Agda/Syntax/Concrete/Pretty.hs:123; Agda/Syntax/Concrete/Pretty.hs:78"
      (WithHiding (Instance YesOverlap) app)
  , Case "ranged-none"
      "Ranged ignores none range; src/Render/Concrete.hs:37; Agda/Syntax/Common.hs:3250 | 2.8: Agda/Syntax/Common.hs:2958 | 2.7: Agda/Syntax/Common.hs:2263"
      (Ranged noRange x)
  , Case "ranged-real"
      "Ranged ignores real range; src/Render/Concrete.hs:37; Agda/Syntax/Common.hs:3250 | 2.8: Agda/Syntax/Common.hs:2958 | 2.7: Agda/Syntax/Common.hs:2263"
      (Ranged r1 app)
  , Case "placeholder-beginning"
      "Placeholder position Beginning ignored outside OpApp; src/Render/Concrete.hs:60; Agda/Syntax/Concrete/Pretty.hs:127 | 2.8: Agda/Syntax/Concrete/Pretty.hs:122 | 2.7: Agda/Syntax/Concrete/Pretty.hs:197"
      (Placeholder Beginning :: MaybePlaceholder C.Expr)
  , Case "placeholder-middle"
      "Placeholder position Middle ignored outside OpApp; src/Render/Concrete.hs:60; Agda/Syntax/Concrete/Pretty.hs:127 | 2.8: Agda/Syntax/Concrete/Pretty.hs:122 | 2.7: Agda/Syntax/Concrete/Pretty.hs:197"
      (Placeholder Middle :: MaybePlaceholder C.Expr)
  , Case "placeholder-end"
      "Placeholder position End ignored outside OpApp; src/Render/Concrete.hs:60; Agda/Syntax/Concrete/Pretty.hs:127 | 2.8: Agda/Syntax/Concrete/Pretty.hs:122 | 2.7: Agda/Syntax/Concrete/Pretty.hs:197"
      (Placeholder End :: MaybePlaceholder C.Expr)
  , Case "no-placeholder-none"
      "NoPlaceholder optional position ignored; src/Render/Concrete.hs:60; Agda/Syntax/Concrete/Pretty.hs:127 | 2.8: Agda/Syntax/Concrete/Pretty.hs:123 | 2.7: Agda/Syntax/Concrete/Pretty.hs:198"
      (NoPlaceholder Strict.Nothing app)
  , Case "no-placeholder-just"
      "NoPlaceholder optional position ignored; src/Render/Concrete.hs:60; Agda/Syntax/Concrete/Pretty.hs:127 | 2.8: Agda/Syntax/Concrete/Pretty.hs:123 | 2.7: Agda/Syntax/Concrete/Pretty.hs:198"
      (NoPlaceholder (Strict.Just Beginning) app)
  , Case "opapp-ordinary"
      "Ordinary; src/Render/Concrete.hs:55; Agda/Syntax/Concrete/Pretty.hs:123 | 2.8: Agda/Syntax/Concrete/Pretty.hs:118 | 2.7: Agda/Syntax/Concrete/Pretty.hs:193"
      (C.Ordinary app)
  , Case "opapp-lambda"
      "SyntaxBindingLambda; src/Render/Concrete.hs:55; Agda/Syntax/Concrete/Pretty.hs:123 | 2.8: Agda/Syntax/Concrete/Pretty.hs:119 | 2.7: Agda/Syntax/Concrete/Pretty.hs:194"
      (C.SyntaxBindingLambda noRange (L1.singleton lb) app)
  , Case "expr-braces-empty"
      "braces' empty/nonempty and dash boundary empty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/RichText.hs:333; Agda/Syntax/Concrete/Glyph.hs:119 | 2.8: Agda/Syntax/Concrete/Pretty.hs:146; Agda/Syntax/Concrete/Glyph.hs:105 | 2.7: Agda/Syntax/Concrete/Pretty.hs:222; Agda/Syntax/Concrete/Glyph.hs:105"
      (C.HiddenArg noRange (Named Nothing (C.Underscore noRange (Just ""))))
  , Case "expr-braces-dash"
      "braces' empty/nonempty and dash boundary dash; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/RichText.hs:333; Agda/Syntax/Concrete/Glyph.hs:119 | 2.8: Agda/Syntax/Concrete/Pretty.hs:146; Agda/Syntax/Concrete/Glyph.hs:105 | 2.7: Agda/Syntax/Concrete/Pretty.hs:222; Agda/Syntax/Concrete/Glyph.hs:105"
      (C.HiddenArg noRange (Named Nothing (C.Ident (q "-"))))
  , Case "expr-braces-starts-dash"
      "braces' empty/nonempty and dash boundary starts-dash; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/RichText.hs:333; Agda/Syntax/Concrete/Glyph.hs:119 | 2.8: Agda/Syntax/Concrete/Pretty.hs:146; Agda/Syntax/Concrete/Glyph.hs:105 | 2.7: Agda/Syntax/Concrete/Pretty.hs:222; Agda/Syntax/Concrete/Glyph.hs:105"
      (C.HiddenArg noRange (Named Nothing (C.Ident (q "-x"))))
  , Case "expr-braces-ends-dash"
      "braces' empty/nonempty and dash boundary ends-dash; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/RichText.hs:333; Agda/Syntax/Concrete/Glyph.hs:119 | 2.8: Agda/Syntax/Concrete/Pretty.hs:146; Agda/Syntax/Concrete/Glyph.hs:105 | 2.7: Agda/Syntax/Concrete/Pretty.hs:222; Agda/Syntax/Concrete/Glyph.hs:105"
      (C.HiddenArg noRange (Named Nothing (C.Ident (q "x-"))))
  , Case "expr-braces-no-dash"
      "braces' empty/nonempty and dash boundary no-dash; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/RichText.hs:333; Agda/Syntax/Concrete/Glyph.hs:119 | 2.8: Agda/Syntax/Concrete/Pretty.hs:146; Agda/Syntax/Concrete/Glyph.hs:105 | 2.7: Agda/Syntax/Concrete/Pretty.hs:222; Agda/Syntax/Concrete/Glyph.hs:105"
      (C.HiddenArg noRange (Named Nothing (x)))
  , Case "decl-typesig"
      "TypeSig default; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (sig)
  , Case "decl-typesig-all"
      "TypeSig tactic, relevance/cohesion/quantity/polarity; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (modInfo (modality irrelevantDot (Quantity0 Q0Inferred) Flat polPos)) tac (n "f") app)
  , Case "decl-typesig-dot"
      "TypeSig relevance ending in dot attaches to name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setRelevance irrel defaultArgInfo) tac0 (n "f") x)
  , Case "decl-field-default"
      "FieldSig not instance, no overlap; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:379; Agda/Syntax/Concrete/Pretty.hs:385; Agda/Syntax/Concrete/Pretty.hs:388 | 2.7: Agda/Syntax/Concrete/Pretty.hs:444; Agda/Syntax/Concrete/Pretty.hs:449; Agda/Syntax/Concrete/Pretty.hs:452"
      (C.FieldSig NotInstanceDef tac0 (n "f") (defaultArg x))
  , Case "decl-field-instance"
      "FieldSig instance and overlap, hidden relevance attributes; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:379; Agda/Syntax/Concrete/Pretty.hs:385; Agda/Syntax/Concrete/Pretty.hs:388 | 2.7: Agda/Syntax/Concrete/Pretty.hs:444; Agda/Syntax/Concrete/Pretty.hs:449; Agda/Syntax/Concrete/Pretty.hs:452"
      (C.FieldSig (InstanceDef kw) tac (n "f") (Arg (setHiding (Instance YesOverlap) (modInfo (modality irrel (Quantity0 Q0Inferred) Flat polNeg))) app))
  , Case "decl-field-hidden"
      "FieldSig hidden relevance cleared in nested TypeSig; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:379 | 2.7: Agda/Syntax/Concrete/Pretty.hs:444"
      (C.FieldSig NotInstanceDef tac0 (n "f") (arg Hidden x))
  , Case "decl-fun-default"
      "FunClause default empty modality; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:394 | 2.7: Agda/Syntax/Concrete/Pretty.hs:458"
      (funClause defaultArgInfo lhs (C.RHS x) C.NoWhere noCatchall)
  , Case "decl-record"
      "Record pType Just, erased, several directives/parameters/declarations; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:436; Agda/Syntax/Concrete/Pretty.hs:536 | 2.7: Agda/Syntax/Concrete/Pretty.hs:500; Agda/Syntax/Concrete/Pretty.hs:600"
      (C.Record noRange (Erased Q0Inferred) (n "R") [C.Induction (Ranged noRange Inductive),C.Constructor (n "c") NotInstanceDef] [lb,C.DomainFull (tb x)] app [sig,sig])
  , Case "decl-recorddef"
      "RecordDef pType Nothing; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:438; Agda/Syntax/Concrete/Pretty.hs:536 | 2.7: Agda/Syntax/Concrete/Pretty.hs:502; Agda/Syntax/Concrete/Pretty.hs:600"
      (C.RecordDef noRange (n "R") [] [] [])
  , Case "decl-infix-one"
      "Infix one name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:440 | 2.7: Agda/Syntax/Concrete/Pretty.hs:504"
      (C.Infix fx (L1.singleton (n "f")))
  , Case "decl-infix-many"
      "Infix comma-separated names; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:440 | 2.7: Agda/Syntax/Concrete/Pretty.hs:504"
      (C.Infix fx (L1.fromList [n "f",n "g"]))
  , Case "decl-syntax"
      "Syntax notation ignored; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:442 | 2.7: Agda/Syntax/Concrete/Pretty.hs:506"
      (C.Syntax (n "f") [IdPart (Ranged noRange "a"),HolePart noRange (na (Ranged noRange 0))])
  , Case "decl-open"
      "Open directive; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:478 | 2.7: Agda/Syntax/Concrete/Pretty.hs:542"
      (open_ (q "M") imp)
  , Case "decl-import-as"
      "Import Left AsName; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:479; Agda/Syntax/Concrete/Pretty.hs:482; Agda/Syntax/Concrete/Pretty.hs:199 | 2.7: Agda/Syntax/Concrete/Pretty.hs:543; Agda/Syntax/Concrete/Pretty.hs:546; Agda/Syntax/Concrete/Pretty.hs:274"
#if MIN_VERSION_Agda(2,9,0)
      (C.Import doOpen kw (q "M") (Left (C.AsName (n "N") r1)) imp)
#else
      (C.Import noRange (q "M") (Just (C.AsName (Right (n "N")) r1)) doOpen imp)
#endif
  , Case "decl-modulemacro-anon"
      "ModuleMacro special anonymous nonerased open section branch; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:463; Agda/Syntax/Concrete/Pretty.hs:464 | 2.7: Agda/Syntax/Concrete/Pretty.hs:527; Agda/Syntax/Concrete/Pretty.hs:528"
      (C.ModuleMacro noRange defaultErased anon (sectionApp [] (q "M") [x]) doOpen imp)
  , Case "decl-modulemacro-erased-anon"
      "ModuleMacro erased anonymous bypasses special branch; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:469 | 2.7: Agda/Syntax/Concrete/Pretty.hs:533"
      (C.ModuleMacro noRange (Erased Q0Inferred) anon (sectionApp [] (q "M") []) doOpen imp)
  , Case "decl-modulemacro-named"
      "ModuleMacro ordinary section branch with telescope/args; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:469 | 2.7: Agda/Syntax/Concrete/Pretty.hs:533"
      (C.ModuleMacro noRange (NotErased (Qω noRange)) (n "N") (sectionApp [tb x,tb y] (q "M") [app,y]) C.DontOpen imp)
  , Case "decl-modulemacro-closed-anon"
      "ModuleMacro DontOpen anonymous bypasses special branch; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:469 | 2.7: Agda/Syntax/Concrete/Pretty.hs:533"
      (C.ModuleMacro noRange defaultErased anon (sectionApp [] (q "M") []) C.DontOpen imp)
  , Case "decl-modulemacro-record"
      "ModuleMacro RecordModuleInstance ignores import directive; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:474 | 2.7: Agda/Syntax/Concrete/Pretty.hs:538"
      (C.ModuleMacro noRange (Erased (Q0Erased noRange)) (n "R") (C.RecordModuleInstance noRange (q "M")) doOpen (imp { publicOpen = Just (kwRange r1) }))
  , Case "decl-pragma"
      "Pragma delimiters; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:490 | 2.7: Agda/Syntax/Concrete/Pretty.hs:554"
      (C.Pragma (C.OptionsPragma noRange []))
  , Case "decl-typesig-default"
      "TypeSig attribute default; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-rel-inferred"
      "TypeSig attribute rel-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setRelevance relevantI defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-irr-inferred"
      "TypeSig attribute irr-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setRelevance irrelevantI defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-shape-inferred"
      "TypeSig attribute shape-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setRelevance shapeIrrI defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-zero-inferred"
      "TypeSig attribute zero-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setQuantity (Quantity0 Q0Inferred) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-zero"
      "TypeSig attribute zero; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-erased"
      "TypeSig attribute erased; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-one-inferred"
      "TypeSig attribute one-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setQuantity (Quantity1 Q1Inferred) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-one"
      "TypeSig attribute one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-linear"
      "TypeSig attribute linear; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-omega-inferred"
      "TypeSig attribute omega-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setQuantity (Quantityω QωInferred) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-omega"
      "TypeSig attribute omega; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setQuantity (Quantityω (Qω noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-plenty"
      "TypeSig attribute plenty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-flat"
      "TypeSig attribute flat; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375; Agda/Syntax/Common.hs:2037 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440; Agda/Syntax/Common.hs:1624"
      (C.TypeSig (setCohesion Flat defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-continuous"
      "TypeSig attribute continuous; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setCohesion Continuous defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-squash"
      "TypeSig attribute squash; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setCohesion Squash defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-lock"
      "TypeSig attribute lock; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setLock (IsLock LockOLock) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-tick"
      "TypeSig attribute tick; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375 | 2.7: Agda/Syntax/Concrete/Pretty.hs:440"
      (C.TypeSig (setLock (IsLock LockOTick) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-field-empty"
      "Field block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:390 | 2.7: Agda/Syntax/Concrete/Pretty.hs:454"
      (C.Field kw [])
  , Case "decl-field-one"
      "Field block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:390 | 2.7: Agda/Syntax/Concrete/Pretty.hs:454"
      (C.Field kw [sig])
  , Case "decl-field-many"
      "Field block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:390 | 2.7: Agda/Syntax/Concrete/Pretty.hs:454"
      (C.Field kw [sig,sig])
  , Case "decl-mutual-empty"
      "Mutual block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:445 | 2.7: Agda/Syntax/Concrete/Pretty.hs:509"
      (C.Mutual kw [])
  , Case "decl-mutual-one"
      "Mutual block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:445 | 2.7: Agda/Syntax/Concrete/Pretty.hs:509"
      (C.Mutual kw [sig])
  , Case "decl-mutual-many"
      "Mutual block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:445 | 2.7: Agda/Syntax/Concrete/Pretty.hs:509"
      (C.Mutual kw [sig,sig])
  , Case "decl-interleavedmutual-empty"
      "InterleavedMutual block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:446 | 2.7: Agda/Syntax/Concrete/Pretty.hs:510"
      (C.InterleavedMutual kw [])
  , Case "decl-interleavedmutual-one"
      "InterleavedMutual block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:446 | 2.7: Agda/Syntax/Concrete/Pretty.hs:510"
      (C.InterleavedMutual kw [sig])
  , Case "decl-interleavedmutual-many"
      "InterleavedMutual block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:446 | 2.7: Agda/Syntax/Concrete/Pretty.hs:510"
      (C.InterleavedMutual kw [sig,sig])
  , Case "decl-loneconstructor-empty"
      "LoneConstructor block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:447 | 2.7: Agda/Syntax/Concrete/Pretty.hs:511"
      (C.LoneConstructor kw [])
  , Case "decl-loneconstructor-one"
      "LoneConstructor block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:447 | 2.7: Agda/Syntax/Concrete/Pretty.hs:511"
      (C.LoneConstructor kw [sig])
  , Case "decl-loneconstructor-many"
      "LoneConstructor block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:447 | 2.7: Agda/Syntax/Concrete/Pretty.hs:511"
      (C.LoneConstructor kw [sig,sig])
  , Case "decl-abstract-empty"
      "Abstract block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:448 | 2.7: Agda/Syntax/Concrete/Pretty.hs:512"
      (C.Abstract kw [])
  , Case "decl-abstract-one"
      "Abstract block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:448 | 2.7: Agda/Syntax/Concrete/Pretty.hs:512"
      (C.Abstract kw [sig])
  , Case "decl-abstract-many"
      "Abstract block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:448 | 2.7: Agda/Syntax/Concrete/Pretty.hs:512"
      (C.Abstract kw [sig,sig])
  , Case "decl-private-empty"
      "Private block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:449 | 2.7: Agda/Syntax/Concrete/Pretty.hs:513"
      (C.Private kw UserWritten [])
  , Case "decl-private-one"
      "Private block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:449 | 2.7: Agda/Syntax/Concrete/Pretty.hs:513"
      (C.Private kw UserWritten [sig])
  , Case "decl-private-many"
      "Private block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:449 | 2.7: Agda/Syntax/Concrete/Pretty.hs:513"
      (C.Private kw UserWritten [sig,sig])
  , Case "decl-instanceb-empty"
      "InstanceB block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:450 | 2.7: Agda/Syntax/Concrete/Pretty.hs:514"
      (C.InstanceB kw [])
  , Case "decl-instanceb-one"
      "InstanceB block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:450 | 2.7: Agda/Syntax/Concrete/Pretty.hs:514"
      (C.InstanceB kw [sig])
  , Case "decl-instanceb-many"
      "InstanceB block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:450 | 2.7: Agda/Syntax/Concrete/Pretty.hs:514"
      (C.InstanceB kw [sig,sig])
  , Case "decl-macro-empty"
      "Macro block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:451 | 2.7: Agda/Syntax/Concrete/Pretty.hs:515"
      (C.Macro kw [])
  , Case "decl-macro-one"
      "Macro block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:451 | 2.7: Agda/Syntax/Concrete/Pretty.hs:515"
      (C.Macro kw [sig])
  , Case "decl-macro-many"
      "Macro block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:451 | 2.7: Agda/Syntax/Concrete/Pretty.hs:515"
      (C.Macro kw [sig,sig])
  , Case "decl-postulate-empty"
      "Postulate block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:452 | 2.7: Agda/Syntax/Concrete/Pretty.hs:516"
      (C.Postulate kw [])
  , Case "decl-postulate-one"
      "Postulate block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:452 | 2.7: Agda/Syntax/Concrete/Pretty.hs:516"
      (C.Postulate kw [sig])
  , Case "decl-postulate-many"
      "Postulate block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:452 | 2.7: Agda/Syntax/Concrete/Pretty.hs:516"
      (C.Postulate kw [sig,sig])
  , Case "decl-primitive-empty"
      "Primitive block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:453 | 2.7: Agda/Syntax/Concrete/Pretty.hs:517"
      (C.Primitive kw [])
  , Case "decl-primitive-one"
      "Primitive block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:453 | 2.7: Agda/Syntax/Concrete/Pretty.hs:517"
      (C.Primitive kw [sig])
  , Case "decl-primitive-many"
      "Primitive block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:453 | 2.7: Agda/Syntax/Concrete/Pretty.hs:517"
      (C.Primitive kw [sig,sig])
  , Case "decl-generalize-empty"
      "Generalize block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:454 | 2.7: Agda/Syntax/Concrete/Pretty.hs:518"
      (C.Generalize kw [])
  , Case "decl-generalize-one"
      "Generalize block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:454 | 2.7: Agda/Syntax/Concrete/Pretty.hs:518"
      (C.Generalize kw [sig])
  , Case "decl-generalize-many"
      "Generalize block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:454 | 2.7: Agda/Syntax/Concrete/Pretty.hs:518"
      (C.Generalize kw [sig,sig])
  , Case "decl-opaque-empty"
      "Opaque block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:455 | 2.7: Agda/Syntax/Concrete/Pretty.hs:519"
      (C.Opaque kw [])
  , Case "decl-opaque-one"
      "Opaque block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:455 | 2.7: Agda/Syntax/Concrete/Pretty.hs:519"
      (C.Opaque kw [sig])
  , Case "decl-opaque-many"
      "Opaque block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:455 | 2.7: Agda/Syntax/Concrete/Pretty.hs:519"
      (C.Opaque kw [sig,sig])
  , Case "decl-datasig-empty"
      "DataSig parameters empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:398 | 2.7: Agda/Syntax/Concrete/Pretty.hs:462"
      (C.DataSig noRange defaultErased (n "D") [] x)
  , Case "decl-datasig-one"
      "DataSig parameters one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:398 | 2.7: Agda/Syntax/Concrete/Pretty.hs:462"
      (C.DataSig noRange defaultErased (n "D") [lb] x)
  , Case "decl-datasig-many"
      "DataSig parameters many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:398 | 2.7: Agda/Syntax/Concrete/Pretty.hs:462"
      (C.DataSig noRange defaultErased (n "D") [lb,C.DomainFull (tb x)] x)
  , Case "decl-datasig-erased"
      "DataSig erased name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:398 | 2.7: Agda/Syntax/Concrete/Pretty.hs:462"
      (C.DataSig noRange (Erased Q0Inferred) (n "D") [] x)
  , Case "decl-datasig-omega"
      "DataSig explicit omega annotation; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:398 | 2.7: Agda/Syntax/Concrete/Pretty.hs:462"
      (C.DataSig noRange (NotErased (Qω noRange)) (n "D") [] x)
  , Case "decl-recordsig-empty"
      "RecordSig parameters empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:426 | 2.7: Agda/Syntax/Concrete/Pretty.hs:490"
      (C.RecordSig noRange defaultErased (n "D") [] x)
  , Case "decl-recordsig-one"
      "RecordSig parameters one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:426 | 2.7: Agda/Syntax/Concrete/Pretty.hs:490"
      (C.RecordSig noRange defaultErased (n "D") [lb] x)
  , Case "decl-recordsig-many"
      "RecordSig parameters many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:426 | 2.7: Agda/Syntax/Concrete/Pretty.hs:490"
      (C.RecordSig noRange defaultErased (n "D") [lb,C.DomainFull (tb x)] x)
  , Case "decl-recordsig-erased"
      "RecordSig erased name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:426 | 2.7: Agda/Syntax/Concrete/Pretty.hs:490"
      (C.RecordSig noRange (Erased Q0Inferred) (n "D") [] x)
  , Case "decl-recordsig-omega"
      "RecordSig explicit omega annotation; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:426 | 2.7: Agda/Syntax/Concrete/Pretty.hs:490"
      (C.RecordSig noRange (NotErased (Qω noRange)) (n "D") [] x)
  , Case "decl-data-empty"
      "Data parameters/constructors empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:408 | 2.7: Agda/Syntax/Concrete/Pretty.hs:472"
      (C.Data noRange defaultErased (n "D") [] x [])
  , Case "decl-data-one"
      "Data parameters/constructors one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:408 | 2.7: Agda/Syntax/Concrete/Pretty.hs:472"
      (C.Data noRange defaultErased (n "D") [lb] x [sig])
  , Case "decl-data-many"
      "Data parameters/constructors many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:408 | 2.7: Agda/Syntax/Concrete/Pretty.hs:472"
      (C.Data noRange defaultErased (n "D") [lb,C.DomainFull (tb x)] x [sig,sig])
  , Case "decl-datadef-empty"
      "DataDef parameters/constructors empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:419 | 2.7: Agda/Syntax/Concrete/Pretty.hs:483"
      (C.DataDef noRange (n "D") [] [])
  , Case "decl-datadef-one"
      "DataDef parameters/constructors one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:419 | 2.7: Agda/Syntax/Concrete/Pretty.hs:483"
      (C.DataDef noRange (n "D") [lb] [sig])
  , Case "decl-datadef-many"
      "DataDef parameters/constructors many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:419 | 2.7: Agda/Syntax/Concrete/Pretty.hs:483"
      (C.DataDef noRange (n "D") [lb,C.DomainFull (tb x)] [sig,sig])
  , Case "decl-data-erased"
      "Data erased name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:408 | 2.7: Agda/Syntax/Concrete/Pretty.hs:472"
      (C.Data noRange (Erased Q0Inferred) (n "D") [] x [])
  , Case "decl-record-empty"
      "Record directives/parameters/declarations empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:436 | 2.7: Agda/Syntax/Concrete/Pretty.hs:500"
      (C.Record noRange defaultErased (n "R") [] [] x [])
  , Case "decl-record-one"
      "Record directives/parameters/declarations one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:436 | 2.7: Agda/Syntax/Concrete/Pretty.hs:500"
      (C.Record noRange defaultErased (n "R") [C.Constructor (n "c") NotInstanceDef] [lb] x [sig])
  , Case "decl-record-many"
      "Record directives/parameters/declarations many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:436 | 2.7: Agda/Syntax/Concrete/Pretty.hs:500"
      (C.Record noRange defaultErased (n "R") [C.Eta (Ranged noRange YesEta),C.PatternOrCopattern noRange] [lb,lb] x [sig,sig])
  , Case "decl-recorddef-empty"
      "RecordDef directives/parameters/declarations empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:438 | 2.7: Agda/Syntax/Concrete/Pretty.hs:502"
      (C.RecordDef noRange (n "R") [] [] [])
  , Case "decl-recorddef-one"
      "RecordDef directives/parameters/declarations one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:438 | 2.7: Agda/Syntax/Concrete/Pretty.hs:502"
      (C.RecordDef noRange (n "R") [C.Constructor (n "c") NotInstanceDef] [lb] [sig])
  , Case "decl-recorddef-many"
      "RecordDef directives/parameters/declarations many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:438 | 2.7: Agda/Syntax/Concrete/Pretty.hs:502"
      (C.RecordDef noRange (n "R") [C.Eta (Ranged noRange YesEta),C.PatternOrCopattern noRange] [lb,lb] [sig,sig])
  , Case "decl-module-empty"
      "Module telescope/body empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:457 | 2.7: Agda/Syntax/Concrete/Pretty.hs:521"
      (C.Module noRange defaultErased (q "M") [] [])
  , Case "decl-module-one"
      "Module telescope/body one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:457 | 2.7: Agda/Syntax/Concrete/Pretty.hs:521"
      (C.Module noRange defaultErased (q "M") [tb x] [sig])
  , Case "decl-module-many"
      "Module telescope/body many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:457 | 2.7: Agda/Syntax/Concrete/Pretty.hs:521"
      (C.Module noRange defaultErased (q "M") [tb x,tb y] [sig,sig])
  , Case "decl-module-erased"
      "Module erased name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:457 | 2.7: Agda/Syntax/Concrete/Pretty.hs:521"
      (C.Module noRange (Erased Q0Inferred) (q "M") [] [])
  , Case "decl-unquotedecl-empty"
      "UnquoteDecl names empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:484 | 2.7: Agda/Syntax/Concrete/Pretty.hs:548"
      (C.UnquoteDecl noRange [] app)
  , Case "decl-unquotedecl-one"
      "UnquoteDecl names one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:484 | 2.7: Agda/Syntax/Concrete/Pretty.hs:548"
      (C.UnquoteDecl noRange [n "f"] app)
  , Case "decl-unquotedecl-many"
      "UnquoteDecl names many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:484 | 2.7: Agda/Syntax/Concrete/Pretty.hs:548"
      (C.UnquoteDecl noRange [n "f",n "g"] app)
  , Case "decl-unquotedef-empty"
      "UnquoteDef names empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:486 | 2.7: Agda/Syntax/Concrete/Pretty.hs:550"
      (C.UnquoteDef noRange [] app)
  , Case "decl-unquotedef-one"
      "UnquoteDef names one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:486 | 2.7: Agda/Syntax/Concrete/Pretty.hs:550"
      (C.UnquoteDef noRange [n "f"] app)
  , Case "decl-unquotedef-many"
      "UnquoteDef names many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:486 | 2.7: Agda/Syntax/Concrete/Pretty.hs:550"
      (C.UnquoteDef noRange [n "f",n "g"] app)
  , Case "decl-unquotedata-empty"
      "UnquoteData constructors empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:488 | 2.7: Agda/Syntax/Concrete/Pretty.hs:552"
      (C.UnquoteData noRange (n "D") [] app)
  , Case "decl-unquotedata-one"
      "UnquoteData constructors one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:488 | 2.7: Agda/Syntax/Concrete/Pretty.hs:552"
      (C.UnquoteData noRange (n "D") [n "c"] app)
  , Case "decl-unquotedata-many"
      "UnquoteData constructors many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:488 | 2.7: Agda/Syntax/Concrete/Pretty.hs:552"
      (C.UnquoteData noRange (n "D") [n "c",n "d"] app)
  , Case "decl-unfolding-empty"
      "Unfolding braces/semicolons empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:456 | 2.7: Agda/Syntax/Concrete/Pretty.hs:520"
      (C.Unfolding kw [])
  , Case "decl-unfolding-one"
      "Unfolding braces/semicolons one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:456 | 2.7: Agda/Syntax/Concrete/Pretty.hs:520"
      (C.Unfolding kw [q "f"])
  , Case "decl-unfolding-many"
      "Unfolding braces/semicolons many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:456 | 2.7: Agda/Syntax/Concrete/Pretty.hs:520"
      (C.Unfolding kw [q "f",q "g"])
  , Case "decl-patternsyn-empty"
      "PatternSyn arguments empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:443 | 2.7: Agda/Syntax/Concrete/Pretty.hs:507"
      (C.PatternSyn noRange (n "P") [] p)
  , Case "decl-patternsyn-one"
      "PatternSyn arguments one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:443 | 2.7: Agda/Syntax/Concrete/Pretty.hs:507"
      (C.PatternSyn noRange (n "P") [WithHiding Hidden (n "x")] p)
  , Case "decl-patternsyn-many"
      "PatternSyn arguments many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:443 | 2.7: Agda/Syntax/Concrete/Pretty.hs:507"
      (C.PatternSyn noRange (n "P") [WithHiding NotHidden (n "x"),WithHiding (Instance NoOverlap) (n "y")] p)
  , Case "rhs-normal"
      "RHS equals; src/Render/Concrete.hs:330; Agda/Syntax/Concrete/Pretty.hs:319 | 2.8: Agda/Syntax/Concrete/Pretty.hs:311 | 2.7: Agda/Syntax/Concrete/Pretty.hs:380"
      (C.RHS app)
  , Case "rhs-absurd"
      "AbsurdRHS empty; src/Render/Concrete.hs:330; Agda/Syntax/Concrete/Pretty.hs:319 | 2.8: Agda/Syntax/Concrete/Pretty.hs:312 | 2.7: Agda/Syntax/Concrete/Pretty.hs:381"
      (C.AbsurdRHS :: C.RHS)
  , Case "lamclause-empty-normal"
      "LamClause patterns empty / normal RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213 | 2.8: Agda/Syntax/Concrete/Pretty.hs:208; Agda/Syntax/Concrete/Pretty.hs:213 | 2.7: Agda/Syntax/Concrete/Pretty.hs:283; Agda/Syntax/Concrete/Pretty.hs:288"
      (C.LamClause [] (C.RHS app) noCatchall)
  , Case "lamclause-empty-absurd"
      "LamClause patterns empty / absurd RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213 | 2.8: Agda/Syntax/Concrete/Pretty.hs:208; Agda/Syntax/Concrete/Pretty.hs:213 | 2.7: Agda/Syntax/Concrete/Pretty.hs:283; Agda/Syntax/Concrete/Pretty.hs:288"
      (C.LamClause [] C.AbsurdRHS noCatchall)
  , Case "lamclause-one-normal"
      "LamClause patterns one / normal RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213 | 2.8: Agda/Syntax/Concrete/Pretty.hs:208; Agda/Syntax/Concrete/Pretty.hs:213 | 2.7: Agda/Syntax/Concrete/Pretty.hs:283; Agda/Syntax/Concrete/Pretty.hs:288"
      (C.LamClause [p] (C.RHS app) noCatchall)
  , Case "lamclause-one-absurd"
      "LamClause patterns one / absurd RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213 | 2.8: Agda/Syntax/Concrete/Pretty.hs:208; Agda/Syntax/Concrete/Pretty.hs:213 | 2.7: Agda/Syntax/Concrete/Pretty.hs:283; Agda/Syntax/Concrete/Pretty.hs:288"
      (C.LamClause [p] C.AbsurdRHS noCatchall)
  , Case "lamclause-many-normal"
      "LamClause patterns many / normal RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213 | 2.8: Agda/Syntax/Concrete/Pretty.hs:208; Agda/Syntax/Concrete/Pretty.hs:213 | 2.7: Agda/Syntax/Concrete/Pretty.hs:283; Agda/Syntax/Concrete/Pretty.hs:288"
      (C.LamClause [p,C.AppP p (na p)] (C.RHS app) noCatchall)
  , Case "lamclause-many-absurd"
      "LamClause patterns many / absurd RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213 | 2.8: Agda/Syntax/Concrete/Pretty.hs:208; Agda/Syntax/Concrete/Pretty.hs:213 | 2.7: Agda/Syntax/Concrete/Pretty.hs:283; Agda/Syntax/Concrete/Pretty.hs:288"
      (C.LamClause [p,C.AppP p (na p)] C.AbsurdRHS noCatchall)
  , Case "do-bind-empty"
      "DoBind where alternatives empty; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372 | 2.8: Agda/Syntax/Concrete/Pretty.hs:364; Agda/Syntax/Concrete/Pretty.hs:367 | 2.7: Agda/Syntax/Concrete/Pretty.hs:429; Agda/Syntax/Concrete/Pretty.hs:432"
      (C.DoBind noRange p app [])
  , Case "do-bind-one"
      "DoBind where alternatives one; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372 | 2.8: Agda/Syntax/Concrete/Pretty.hs:364; Agda/Syntax/Concrete/Pretty.hs:367 | 2.7: Agda/Syntax/Concrete/Pretty.hs:429; Agda/Syntax/Concrete/Pretty.hs:432"
      (C.DoBind noRange p app [clause])
  , Case "do-bind-many"
      "DoBind where alternatives many; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372 | 2.8: Agda/Syntax/Concrete/Pretty.hs:364; Agda/Syntax/Concrete/Pretty.hs:367 | 2.7: Agda/Syntax/Concrete/Pretty.hs:429; Agda/Syntax/Concrete/Pretty.hs:432"
      (C.DoBind noRange p app [clause,clause])
  , Case "do-then"
      "DoThen; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372 | 2.8: Agda/Syntax/Concrete/Pretty.hs:369 | 2.7: Agda/Syntax/Concrete/Pretty.hs:434"
      (C.DoThen app)
  , Case "do-let-one"
      "DoLet one declaration; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372 | 2.8: Agda/Syntax/Concrete/Pretty.hs:370 | 2.7: Agda/Syntax/Concrete/Pretty.hs:435"
      (C.DoLet noRange (L1.singleton sig))
  , Case "do-let-many"
      "DoLet several declarations; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372 | 2.8: Agda/Syntax/Concrete/Pretty.hs:370 | 2.7: Agda/Syntax/Concrete/Pretty.hs:435"
      (C.DoLet noRange (L1.fromList [sig,sig]))
  , Case "where-none"
      "NoWhere; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323 | 2.8: Agda/Syntax/Concrete/Pretty.hs:315 | 2.7: Agda/Syntax/Concrete/Pretty.hs:384"
      (C.NoWhere :: C.WhereClause)
  , Case "where-empty"
      "AnyWhere empty; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323 | 2.8: Agda/Syntax/Concrete/Pretty.hs:316 | 2.7: Agda/Syntax/Concrete/Pretty.hs:385"
      (C.AnyWhere noRange [] :: C.WhereClause)
  , Case "where-one"
      "AnyWhere one; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323 | 2.8: Agda/Syntax/Concrete/Pretty.hs:316 | 2.7: Agda/Syntax/Concrete/Pretty.hs:385"
      (C.AnyWhere noRange [sig] :: C.WhereClause)
  , Case "where-many"
      "AnyWhere several; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323 | 2.8: Agda/Syntax/Concrete/Pretty.hs:316 | 2.7: Agda/Syntax/Concrete/Pretty.hs:385"
      (C.AnyWhere noRange [sig,sig] :: C.WhereClause)
  , Case "where-anon-module"
      "AnyWhere special anonymous module; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323 | 2.8: Agda/Syntax/Concrete/Pretty.hs:316; Agda/Syntax/Concrete/Pretty.hs:317 | 2.7: Agda/Syntax/Concrete/Pretty.hs:385; Agda/Syntax/Concrete/Pretty.hs:386"
      (C.AnyWhere noRange [C.Module noRange defaultErased (C.QName anon) [] [sig]] :: C.WhereClause)
  , Case "where-anon-erased"
      "AnyWhere erased anonymous module: special only in ALS; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323 | 2.8: Agda/Syntax/Concrete/Pretty.hs:316; Agda/Syntax/Concrete/Pretty.hs:317 | 2.7: Agda/Syntax/Concrete/Pretty.hs:385; Agda/Syntax/Concrete/Pretty.hs:386"
      (C.AnyWhere noRange [C.Module noRange (Erased Q0Inferred) (C.QName anon) [] [sig]] :: C.WhereClause)
  , Case "where-named-module"
      "AnyWhere named module does not unwrap; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323 | 2.8: Agda/Syntax/Concrete/Pretty.hs:316; Agda/Syntax/Concrete/Pretty.hs:317 | 2.7: Agda/Syntax/Concrete/Pretty.hs:385; Agda/Syntax/Concrete/Pretty.hs:386"
      (C.AnyWhere noRange [C.Module noRange defaultErased (q "M") [] [sig]] :: C.WhereClause)
  , Case "where-anon-tel"
      "AnyWhere anonymous module with telescope does not unwrap; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323 | 2.8: Agda/Syntax/Concrete/Pretty.hs:316; Agda/Syntax/Concrete/Pretty.hs:317 | 2.7: Agda/Syntax/Concrete/Pretty.hs:385; Agda/Syntax/Concrete/Pretty.hs:386"
      (C.AnyWhere noRange [C.Module noRange defaultErased (C.QName anon) [tb x] [sig]] :: C.WhereClause)
  , Case "where-private"
      "SomeWhere private user-written / erased; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323 | 2.8: Agda/Syntax/Concrete/Pretty.hs:320; Agda/Syntax/Concrete/Pretty.hs:327 | 2.7: Agda/Syntax/Concrete/Pretty.hs:389; Agda/Syntax/Concrete/Pretty.hs:396"
      (C.SomeWhere noRange (Erased Q0Inferred) (n "M") (PrivateAccess (kwRange r1) UserWritten) [sig] :: C.WhereClause)
  , Case "where-inserted-private"
      "SomeWhere private inserted / several declarations; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323 | 2.8: Agda/Syntax/Concrete/Pretty.hs:320; Agda/Syntax/Concrete/Pretty.hs:327 | 2.7: Agda/Syntax/Concrete/Pretty.hs:389; Agda/Syntax/Concrete/Pretty.hs:396"
      (C.SomeWhere noRange defaultErased (n "M") (PrivateAccess (kwRange r1) Inserted) [sig,sig] :: C.WhereClause)
  , Case "where-public"
      "SomeWhere public / empty declarations; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323 | 2.8: Agda/Syntax/Concrete/Pretty.hs:320; Agda/Syntax/Concrete/Pretty.hs:327 | 2.7: Agda/Syntax/Concrete/Pretty.hs:389; Agda/Syntax/Concrete/Pretty.hs:396"
      (C.SomeWhere noRange defaultErased (n "M") PublicAccess [] :: C.WhereClause)
  , Case "lhs-empty"
      "LHS rewrite equations/with expressions empty; with expression Nothing/Just label; src/Render/Concrete.hs:353; Agda/Syntax/Concrete/Pretty.hs:339 | 2.8: Agda/Syntax/Concrete/Pretty.hs:331; Agda/Syntax/Concrete/Pretty.hs:333; Agda/Syntax/Common/Pretty.hs:284 | 2.7: Agda/Syntax/Concrete/Pretty.hs:400; Agda/Syntax/Concrete/Pretty.hs:402; Agda/Syntax/Common/Pretty.hs:264"
      (C.LHS p [] [])
  , Case "lhs-one"
      "LHS rewrite equations/with expressions one; with expression Nothing/Just label; src/Render/Concrete.hs:353; Agda/Syntax/Concrete/Pretty.hs:339 | 2.8: Agda/Syntax/Concrete/Pretty.hs:331; Agda/Syntax/Concrete/Pretty.hs:333; Agda/Syntax/Concrete/Pretty.hs:341; Agda/Syntax/Common/Pretty.hs:284 | 2.7: Agda/Syntax/Concrete/Pretty.hs:400; Agda/Syntax/Concrete/Pretty.hs:402; Agda/Syntax/Concrete/Pretty.hs:410; Agda/Syntax/Common/Pretty.hs:264"
      (C.LHS p [rw] [Named Nothing (defaultArg app)])
  , Case "lhs-many"
      "LHS rewrite equations/with expressions many; with expression Nothing/Just label; src/Render/Concrete.hs:353; Agda/Syntax/Concrete/Pretty.hs:339 | 2.8: Agda/Syntax/Concrete/Pretty.hs:331; Agda/Syntax/Concrete/Pretty.hs:333; Agda/Syntax/Concrete/Pretty.hs:341; Agda/Syntax/Common/Pretty.hs:284 | 2.7: Agda/Syntax/Concrete/Pretty.hs:400; Agda/Syntax/Concrete/Pretty.hs:402; Agda/Syntax/Concrete/Pretty.hs:410; Agda/Syntax/Common/Pretty.hs:264"
      (C.LHS p [rw,inv,ll] [Named Nothing (defaultArg x),Named (Just (n "eq")) (arg Hidden app)])
  , Case "lhscore-head-empty"
      "LHSHead no patterns; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353 | 2.8: Agda/Syntax/Concrete/Pretty.hs:345 | 2.7: Agda/Syntax/Concrete/Pretty.hs:414"
      (C.LHSHead (q "f") [])
  , Case "lhscore-head-one"
      "LHSHead one parenthesized pattern; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353 | 2.8: Agda/Syntax/Concrete/Pretty.hs:345 | 2.7: Agda/Syntax/Concrete/Pretty.hs:414"
      (C.LHSHead (q "f") [na p])
  , Case "lhscore-head-many"
      "LHSHead several parenthesized patterns; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353 | 2.8: Agda/Syntax/Concrete/Pretty.hs:345 | 2.7: Agda/Syntax/Concrete/Pretty.hs:414"
      (C.LHSHead (q "f") [na p,arg Hidden (named "a" p)])
  , Case "lhscore-proj-empty"
      "LHSProj empty left/right patterns; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353 | 2.8: Agda/Syntax/Concrete/Pretty.hs:346 | 2.7: Agda/Syntax/Concrete/Pretty.hs:415"
      (C.LHSProj (q "d") [] (na (C.LHSHead (q "f") [])) [])
  , Case "lhscore-proj-one"
      "LHSProj one left/right pattern, hidden focus; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353 | 2.8: Agda/Syntax/Concrete/Pretty.hs:346 | 2.7: Agda/Syntax/Concrete/Pretty.hs:415"
      (C.LHSProj (q "d") [na p] (arg Hidden (Named Nothing (C.LHSHead (q "f") []))) [na p])
  , Case "lhscore-proj-many"
      "LHSProj several left/right patterns; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353 | 2.8: Agda/Syntax/Concrete/Pretty.hs:346 | 2.7: Agda/Syntax/Concrete/Pretty.hs:415"
      (C.LHSProj (q "d") [na p,na p] (na (C.LHSHead (q "f") [])) [na p,na p])
  , Case "lhscore-with"
      "LHSWith no trailing patterns, one with pattern; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353 | 2.8: Agda/Syntax/Concrete/Pretty.hs:349 | 2.7: Agda/Syntax/Concrete/Pretty.hs:418"
      (C.LHSWith (C.LHSHead (q "f") []) (ne [p]) [])
  , Case "lhscore-with-one"
      "LHSWith trailing pattern parenthesizes head; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353 | 2.8: Agda/Syntax/Concrete/Pretty.hs:349 | 2.7: Agda/Syntax/Concrete/Pretty.hs:418"
      (C.LHSWith (C.LHSHead (q "f") []) (ne [p]) [na p])
  , Case "lhscore-with-many"
      "LHSWith several with and trailing patterns; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353 | 2.8: Agda/Syntax/Concrete/Pretty.hs:349 | 2.7: Agda/Syntax/Concrete/Pretty.hs:418"
      (C.LHSWith (C.LHSHead (q "f") []) (ne [p,p]) [na p,na p])
  , Case "lhscore-ellipsis"
      "LHSEllipsis ignores expanded core; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353 | 2.7: Agda/Syntax/Concrete/Pretty.hs:422"
      (C.LHSEllipsis noRange (C.LHSHead (q "f") []))
  , Case "rewrite-one"
      "rewrite singleton; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223 | 2.8: Agda/Syntax/Common.hs:3870; Agda/Syntax/Common/Pretty.hs:284 | 2.7: Agda/Syntax/Common.hs:3091; Agda/Syntax/Common/Pretty.hs:264"
      (rw)
  , Case "invert-one"
      "invert singleton; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223 | 2.8: Agda/Syntax/Common.hs:3872; Agda/Syntax/Common.hs:3878 | 2.7: Agda/Syntax/Common.hs:3093; Agda/Syntax/Common.hs:3099"
      (inv)
  , Case "leftlet-one"
      "leftlet singleton; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223 | 2.8: Agda/Syntax/Common.hs:3871 | 2.7: Agda/Syntax/Common.hs:3092"
      (ll)
  , Case "rewrite-many"
      "Rewrite several pipe-separated; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223 | 2.8: Agda/Syntax/Common.hs:3870; Agda/Syntax/Common/Pretty.hs:284 | 2.7: Agda/Syntax/Common.hs:3091; Agda/Syntax/Common/Pretty.hs:264"
      (Rewrite (L1.fromList [((),x),((),app)]) :: C.RewriteEqn)
  , Case "invert-named"
      "Invert Just name printed by Agda, ignored by ALS; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223 | 2.8: Agda/Syntax/Common.hs:3872; Agda/Syntax/Common.hs:3878 | 2.7: Agda/Syntax/Common.hs:3093; Agda/Syntax/Common.hs:3099"
      (Invert () (L1.singleton (Named (Just (n "eq")) (p,app))) :: C.RewriteEqn)
  , Case "invert-many"
      "Invert several, both named and unnamed; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223 | 2.8: Agda/Syntax/Common.hs:3872; Agda/Syntax/Common/Pretty.hs:284; Agda/Syntax/Common.hs:3878 | 2.7: Agda/Syntax/Common.hs:3093; Agda/Syntax/Common/Pretty.hs:264; Agda/Syntax/Common.hs:3099"
      (Invert () (L1.fromList [Named Nothing (p,x),Named (Just (n "eq")) (p,app)]) :: C.RewriteEqn)
  , Case "leftlet-many"
      "LeftLet several; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223 | 2.8: Agda/Syntax/Common.hs:3871; Agda/Syntax/Common/Pretty.hs:284 | 2.7: Agda/Syntax/Common.hs:3092; Agda/Syntax/Common/Pretty.hs:264"
      (LeftLet (L1.fromList [(p,x),(p,app)]) :: C.RewriteEqn)
  , Case "moduleapp-section-empty"
      "SectionApp telescope/arguments empty; src/Render/Concrete.hs:384; Agda/Syntax/Concrete/Pretty.hs:364 | 2.8: Agda/Syntax/Concrete/Pretty.hs:356 | 2.7: Agda/Syntax/Concrete/Pretty.hs:425"
      (sectionApp [] (q "M") [])
  , Case "moduleapp-section-one"
      "SectionApp telescope/arguments one; src/Render/Concrete.hs:384; Agda/Syntax/Concrete/Pretty.hs:364 | 2.8: Agda/Syntax/Concrete/Pretty.hs:356 | 2.7: Agda/Syntax/Concrete/Pretty.hs:425"
      (sectionApp [tb x] (q "M") [app])
  , Case "moduleapp-section-many"
      "SectionApp telescope/arguments many; src/Render/Concrete.hs:384; Agda/Syntax/Concrete/Pretty.hs:364 | 2.8: Agda/Syntax/Concrete/Pretty.hs:356 | 2.7: Agda/Syntax/Concrete/Pretty.hs:425"
      (sectionApp [tb x,tb y] (q "M") [app,y])
  , Case "moduleapp-record"
      "RecordModuleInstance; src/Render/Concrete.hs:384; Agda/Syntax/Concrete/Pretty.hs:364 | 2.8: Agda/Syntax/Concrete/Pretty.hs:361 | 2.7: Agda/Syntax/Concrete/Pretty.hs:426"
      (C.RecordModuleInstance noRange (q "M"))
  , Case "moduleassignment-empty"
      "ModuleAssignment expressions empty; src/Render/Concrete.hs:177; Agda/Syntax/Concrete/Pretty.hs:210 | 2.8: Agda/Syntax/Concrete/Pretty.hs:205 | 2.7: Agda/Syntax/Concrete/Pretty.hs:280"
      (C.ModuleAssignment (q "M") [] imp)
  , Case "moduleassignment-one"
      "ModuleAssignment expressions one; src/Render/Concrete.hs:177; Agda/Syntax/Concrete/Pretty.hs:210 | 2.8: Agda/Syntax/Concrete/Pretty.hs:205 | 2.7: Agda/Syntax/Concrete/Pretty.hs:280"
      (C.ModuleAssignment (q "M") [app] imp)
  , Case "moduleassignment-many"
      "ModuleAssignment expressions many; src/Render/Concrete.hs:177; Agda/Syntax/Concrete/Pretty.hs:210 | 2.8: Agda/Syntax/Concrete/Pretty.hs:205 | 2.7: Agda/Syntax/Concrete/Pretty.hs:280"
      (C.ModuleAssignment (q "M") [app,y] imp)
  , Case "fieldassignment-expr"
      "field equals expression; src/Render/Concrete.hs:174; Agda/Syntax/Concrete/Pretty.hs:207 | 2.8: Agda/Syntax/Concrete/Pretty.hs:202 | 2.7: Agda/Syntax/Concrete/Pretty.hs:277"
      (C.FieldAssignment (n "f") app)
  , Case "fieldassignment-pattern"
      "field equals pattern; src/Render/Concrete.hs:174; Agda/Syntax/Concrete/Pretty.hs:207 | 2.8: Agda/Syntax/Concrete/Pretty.hs:202 | 2.7: Agda/Syntax/Concrete/Pretty.hs:277"
      (C.FieldAssignment (n "f") (C.AppP p (na p)))
  , Case "recorddirective-inductive"
      "directive inductive; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513 | 2.8: Agda/Syntax/Concrete/Pretty.hs:502 | 2.7: Agda/Syntax/Concrete/Pretty.hs:566"
      (C.Induction (Ranged noRange Inductive))
  , Case "recorddirective-coinductive"
      "directive coinductive; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513 | 2.8: Agda/Syntax/Concrete/Pretty.hs:502 | 2.7: Agda/Syntax/Concrete/Pretty.hs:566"
      (C.Induction (Ranged r1 CoInductive))
  , Case "recorddirective-constructor"
      "directive constructor; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513 | 2.8: Agda/Syntax/Concrete/Pretty.hs:502; Agda/Syntax/Concrete/Pretty.hs:510 | 2.7: Agda/Syntax/Concrete/Pretty.hs:566; Agda/Syntax/Concrete/Pretty.hs:574"
      (C.Constructor (n "c") NotInstanceDef)
  , Case "recorddirective-instance-constructor"
      "directive instance-constructor; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513 | 2.8: Agda/Syntax/Concrete/Pretty.hs:502; Agda/Syntax/Concrete/Pretty.hs:510 | 2.7: Agda/Syntax/Concrete/Pretty.hs:566; Agda/Syntax/Concrete/Pretty.hs:574"
      (C.Constructor (n "c") (InstanceDef (kwRange r1)))
  , Case "recorddirective-eta"
      "directive eta; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513 | 2.8: Agda/Syntax/Concrete/Pretty.hs:502; Agda/Syntax/Concrete/Pretty.hs:499 | 2.7: Agda/Syntax/Concrete/Pretty.hs:566; Agda/Syntax/Concrete/Pretty.hs:563"
      (C.Eta (Ranged noRange YesEta))
  , Case "recorddirective-no-eta"
      "directive no-eta; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513 | 2.8: Agda/Syntax/Concrete/Pretty.hs:502; Agda/Syntax/Concrete/Pretty.hs:499 | 2.7: Agda/Syntax/Concrete/Pretty.hs:566; Agda/Syntax/Concrete/Pretty.hs:563"
      (C.Eta (Ranged r1 (NoEta ())))
  , Case "recorddirective-pattern"
      "directive pattern; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513 | 2.8: Agda/Syntax/Concrete/Pretty.hs:502 | 2.7: Agda/Syntax/Concrete/Pretty.hs:566"
      (C.PatternOrCopattern r1)
  , Case "open-short"
      "DoOpen; src/Render/Concrete.hs:666; Agda/Syntax/Concrete/Pretty.hs:551 | 2.8: Agda/Syntax/Concrete/Pretty.hs:545 | 2.7: Agda/Syntax/Concrete/Pretty.hs:609"
      doOpen
  , Case "dont-open"
      "DontOpen; src/Render/Concrete.hs:666; Agda/Syntax/Concrete/Pretty.hs:551 | 2.8: Agda/Syntax/Concrete/Pretty.hs:546 | 2.7: Agda/Syntax/Concrete/Pretty.hs:610"
      (C.DontOpen)
  , Case "importdirective-empty"
      "public Nothing/Just; using/hiding/renaming empty; src/Render/Concrete.hs:919; Agda/Syntax/Common.hs:3992 | 2.8: Agda/Syntax/Common.hs:3672; Agda/Syntax/Common.hs:3680; Agda/Syntax/Common.hs:3683; Agda/Syntax/Common.hs:3686 | 2.7: Agda/Syntax/Concrete/Pretty.hs:768; Agda/Syntax/Concrete/Pretty.hs:776; Agda/Syntax/Concrete/Pretty.hs:779; Agda/Syntax/Concrete/Pretty.hs:782"
      (ImportDirective noRange (UseEverything) [] [] (Nothing) :: C.ImportDirective)
  , Case "importdirective-one"
      "public Nothing/Just; using/hiding/renaming one; src/Render/Concrete.hs:919; Agda/Syntax/Common.hs:3992 | 2.8: Agda/Syntax/Common.hs:3672; Agda/Syntax/Common.hs:3680; Agda/Syntax/Common.hs:3683; Agda/Syntax/Common.hs:3686 | 2.7: Agda/Syntax/Concrete/Pretty.hs:768; Agda/Syntax/Concrete/Pretty.hs:776; Agda/Syntax/Concrete/Pretty.hs:779; Agda/Syntax/Concrete/Pretty.hs:782"
      (ImportDirective noRange (Using [ImportedName (n "f")]) [ImportedModule (n "M")] [Renaming (ImportedName (n "f")) (ImportedName (n "g")) Nothing noRange] (Just (kwRange r1)) :: C.ImportDirective)
  , Case "importdirective-many"
      "public Nothing/Just; using/hiding/renaming many; src/Render/Concrete.hs:919; Agda/Syntax/Common.hs:3992 | 2.8: Agda/Syntax/Common.hs:3672; Agda/Syntax/Common.hs:3680; Agda/Syntax/Common.hs:3683; Agda/Syntax/Common.hs:3686 | 2.7: Agda/Syntax/Concrete/Pretty.hs:768; Agda/Syntax/Concrete/Pretty.hs:776; Agda/Syntax/Concrete/Pretty.hs:779; Agda/Syntax/Concrete/Pretty.hs:782"
      (ImportDirective noRange (Using [ImportedName (n "f"),ImportedModule (n "M")]) [ImportedName (n "g"),ImportedModule (n "N")] [Renaming (ImportedModule (n "M")) (ImportedModule (n "N")) (Just fx) noRange,Renaming (ImportedName (n "f")) (ImportedName (n "g")) Nothing noRange] (Nothing) :: C.ImportDirective)
  , Case "using-everything"
      "Using everything; src/Render/Concrete.hs:941; Agda/Syntax/Common.hs:4011 | 2.8: Agda/Syntax/Common.hs:3692 | 2.7: Agda/Syntax/Concrete/Pretty.hs:788"
      (UseEverything :: C.Using)
  , Case "using-empty"
      "Using empty; src/Render/Concrete.hs:941; Agda/Syntax/Common.hs:4011 | 2.8: Agda/Syntax/Common.hs:3693 | 2.7: Agda/Syntax/Concrete/Pretty.hs:789"
      (Using [] :: C.Using)
  , Case "using-one"
      "Using one; src/Render/Concrete.hs:941; Agda/Syntax/Common.hs:4011 | 2.8: Agda/Syntax/Common.hs:3693 | 2.7: Agda/Syntax/Concrete/Pretty.hs:789"
      (Using [ImportedName (n "f")] :: C.Using)
  , Case "using-many"
      "Using many; src/Render/Concrete.hs:941; Agda/Syntax/Common.hs:4011 | 2.8: Agda/Syntax/Common.hs:3693 | 2.7: Agda/Syntax/Concrete/Pretty.hs:789"
      (Using [ImportedName (n "f"),ImportedModule (n "M")] :: C.Using)
  , Case "renaming-name"
      "Renaming target name; optional fixity; src/Render/Concrete.hs:946; Agda/Syntax/Common.hs:4020 | 2.8: Agda/Syntax/Common.hs:3701; Agda/Syntax/Common.hs:3704 | 2.7: Agda/Syntax/Concrete/Pretty.hs:793; Agda/Syntax/Concrete/Pretty.hs:796"
      (Renaming (ImportedName (n "f")) (ImportedName (n "g")) (Nothing) noRange :: C.Renaming)
  , Case "renaming-module"
      "Renaming target module; optional fixity; src/Render/Concrete.hs:946; Agda/Syntax/Common.hs:4020 | 2.8: Agda/Syntax/Common.hs:3701; Agda/Syntax/Common.hs:3704 | 2.7: Agda/Syntax/Concrete/Pretty.hs:793; Agda/Syntax/Concrete/Pretty.hs:796"
      (Renaming (ImportedModule (n "M")) (ImportedModule (n "N")) (Just fx) noRange :: C.Renaming)
  , Case "renaming-cross"
      "Renaming target cross; optional fixity; src/Render/Concrete.hs:946; Agda/Syntax/Common.hs:4020 | 2.8: Agda/Syntax/Common.hs:3701; Agda/Syntax/Common.hs:3704 | 2.7: Agda/Syntax/Concrete/Pretty.hs:793; Agda/Syntax/Concrete/Pretty.hs:796"
      (Renaming (ImportedModule (n "M")) (ImportedName (n "g")) (Nothing) noRange :: C.Renaming)
  , Case "imported-name"
      "ImportedName constructor name; src/Render/Concrete.hs:957; Agda/Syntax/Common.hs:4016 | 2.8: Agda/Syntax/Common.hs:3697 | 2.7: Agda/Syntax/Concrete/Pretty.hs:803"
      (ImportedName (n "f") :: C.ImportedName)
  , Case "imported-module"
      "ImportedName constructor module; src/Render/Concrete.hs:957; Agda/Syntax/Common.hs:4016 | 2.8: Agda/Syntax/Common.hs:3698 | 2.7: Agda/Syntax/Concrete/Pretty.hs:804"
      (ImportedModule (n "M") :: C.ImportedName)
  , Case "fixity-unrelated"
      "Fixity unrelated; Unrelated is printable by Agda but impossible in ALS; src/Render/Concrete.hs:727; Agda/Syntax/Common.hs:3769 | 2.8: Agda/Syntax/Common.hs:3462 | 2.7: Agda/Syntax/Concrete/Pretty.hs:668"
      (noFixity)
  , Case "fixity-left"
      "Fixity left; Unrelated is printable by Agda but impossible in ALS; src/Render/Concrete.hs:727; Agda/Syntax/Common.hs:3769 | 2.8: Agda/Syntax/Common.hs:3463; Agda/Syntax/Common.hs:3419; Agda/Syntax/Common.hs:3410 | 2.7: Agda/Syntax/Concrete/Pretty.hs:669; Agda/Syntax/Concrete/Pretty.hs:657; Agda/Syntax/Concrete/Pretty.hs:664"
      (Fixity r1 (Related 0) LeftAssoc)
  , Case "fixity-right"
      "Fixity right; Unrelated is printable by Agda but impossible in ALS; src/Render/Concrete.hs:727; Agda/Syntax/Common.hs:3769 | 2.8: Agda/Syntax/Common.hs:3463; Agda/Syntax/Common.hs:3419; Agda/Syntax/Common.hs:3410 | 2.7: Agda/Syntax/Concrete/Pretty.hs:669; Agda/Syntax/Concrete/Pretty.hs:657; Agda/Syntax/Concrete/Pretty.hs:664"
      (Fixity noRange (Related 10.5) RightAssoc)
  , Case "fixity-nonassoc"
      "Fixity nonassoc; Unrelated is printable by Agda but impossible in ALS; src/Render/Concrete.hs:727; Agda/Syntax/Common.hs:3769 | 2.8: Agda/Syntax/Common.hs:3463; Agda/Syntax/Common.hs:3419; Agda/Syntax/Common.hs:3410 | 2.7: Agda/Syntax/Concrete/Pretty.hs:669; Agda/Syntax/Concrete/Pretty.hs:657; Agda/Syntax/Concrete/Pretty.hs:664"
      (fx)
  , Case "fixity-negative"
      "Fixity negative; Unrelated is printable by Agda but impossible in ALS; src/Render/Concrete.hs:727; Agda/Syntax/Common.hs:3769 | 2.8: Agda/Syntax/Common.hs:3463; Agda/Syntax/Common.hs:3410 | 2.7: Agda/Syntax/Concrete/Pretty.hs:669; Agda/Syntax/Concrete/Pretty.hs:664"
      (Fixity noRange (Related (-2)) NonAssoc)
  , Case "notation-id"
      "NotationPart id; src/Render/Concrete.hs:736; Agda/Syntax/Common.hs:4379 | 2.8: Agda/Syntax/Concrete/Pretty.hs:592 | 2.7: Agda/Syntax/Concrete/Pretty.hs:672"
      (IdPart (Ranged noRange "if"))
  , Case "notation-hole"
      "NotationPart hole; src/Render/Concrete.hs:736; Agda/Syntax/Common.hs:4379 | 2.8: Agda/Syntax/Concrete/Pretty.hs:593 | 2.7: Agda/Syntax/Concrete/Pretty.hs:673"
      (HolePart noRange (na (Ranged r1 0)))
  , Case "notation-var"
      "NotationPart var; src/Render/Concrete.hs:736; Agda/Syntax/Common.hs:4379 | 2.8: Agda/Syntax/Concrete/Pretty.hs:594 | 2.7: Agda/Syntax/Concrete/Pretty.hs:674"
      (VarPart noRange (Ranged r1 (BoundVariablePosition 0 1)))
  , Case "notation-wild"
      "NotationPart wild; src/Render/Concrete.hs:736; Agda/Syntax/Common.hs:4379 | 2.8: Agda/Syntax/Concrete/Pretty.hs:595 | 2.7: Agda/Syntax/Concrete/Pretty.hs:675"
      (WildPart (Ranged noRange (BoundVariablePosition 1 0)))
  , Case "fixityprime-none"
      "no notation uses fixity; src/Render/Concrete.hs:743; Agda/Syntax/Common.hs:3809 | 2.8: Agda/Syntax/Concrete/Pretty.hs:600; Agda/Syntax/Concrete/Pretty.hs:601 | 2.7: Agda/Syntax/Concrete/Pretty.hs:680; Agda/Syntax/Concrete/Pretty.hs:681"
      (Fixity' fx [] noRange)
  , Case "fixityprime-one"
      "singleton notation; src/Render/Concrete.hs:743; Agda/Syntax/Common.hs:3809 | 2.8: Agda/Syntax/Concrete/Pretty.hs:600; Agda/Syntax/Concrete/Pretty.hs:601 | 2.7: Agda/Syntax/Concrete/Pretty.hs:680; Agda/Syntax/Concrete/Pretty.hs:681"
      (Fixity' fx [IdPart (Ranged noRange "if")] noRange)
  , Case "fixityprime-many"
      "notation list concatenates in Agda; Render generic list brackets/commas; src/Render/Concrete.hs:743; Agda/Syntax/Common.hs:3809 | 2.8: Agda/Syntax/Concrete/Pretty.hs:600; Agda/Syntax/Concrete/Pretty.hs:601 | 2.7: Agda/Syntax/Concrete/Pretty.hs:680; Agda/Syntax/Concrete/Pretty.hs:681"
      (Fixity' fx [IdPart (Ranged noRange "if"),HolePart noRange (na (Ranged noRange 0))] noRange)
  , Case "fixityprime-unrelated"
      "no notation and unrelated fixity; src/Render/Concrete.hs:743; Agda/Syntax/Common.hs:3809 | 2.8: Agda/Syntax/Concrete/Pretty.hs:600; Agda/Syntax/Concrete/Pretty.hs:601 | 2.7: Agda/Syntax/Concrete/Pretty.hs:680; Agda/Syntax/Concrete/Pretty.hs:681"
      (noFixity')
  , Case "pragma-staticpragma"
      "StaticPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:557 | 2.7: Agda/Syntax/Concrete/Pretty.hs:621"
      (C.StaticPragma noRange (q "f"))
  , Case "pragma-injectivepragma"
      "InjectivePragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:559 | 2.7: Agda/Syntax/Concrete/Pretty.hs:623"
      (C.InjectivePragma noRange (q "f"))
  , Case "pragma-injectiveforinferencepragma"
      "InjectiveForInferencePragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:561 | 2.7: Agda/Syntax/Concrete/Pretty.hs:625"
      (C.InjectiveForInferencePragma noRange (q "f"))
  , Case "pragma-etapragma"
      "EtaPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:571 | 2.7: Agda/Syntax/Concrete/Pretty.hs:635"
      (C.EtaPragma noRange (q "R"))
  , Case "pragma-nocoveragecheckpragma"
      "NoCoverageCheckPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:580 | 2.7: Agda/Syntax/Concrete/Pretty.hs:644"
      (C.NoCoverageCheckPragma noRange )
  , Case "pragma-catchallpragma"
      "CatchallPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:583 | 2.7: Agda/Syntax/Concrete/Pretty.hs:647"
      (C.CatchallPragma noRange )
  , Case "pragma-nopositivitycheckpragma"
      "NoPositivityCheckPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:585 | 2.7: Agda/Syntax/Concrete/Pretty.hs:649"
      (C.NoPositivityCheckPragma noRange )
  , Case "pragma-nouniversecheckpragma"
      "NoUniverseCheckPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:588 | 2.7: Agda/Syntax/Concrete/Pretty.hs:652"
      (C.NoUniverseCheckPragma noRange )
  , Case "pragma-notprojectionlikepragma"
      "NotProjectionLikePragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:565 | 2.7: Agda/Syntax/Concrete/Pretty.hs:629"
      (C.NotProjectionLikePragma noRange (q "f"))
  , Case "pragma-options-empty"
      "OptionsPragma empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:549 | 2.7: Agda/Syntax/Concrete/Pretty.hs:613"
      (C.OptionsPragma noRange [])
  , Case "pragma-options-one"
      "OptionsPragma one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:549 | 2.7: Agda/Syntax/Concrete/Pretty.hs:613"
      (C.OptionsPragma noRange ["--safe"])
  , Case "pragma-options-many"
      "OptionsPragma many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:549 | 2.7: Agda/Syntax/Concrete/Pretty.hs:613"
      (C.OptionsPragma noRange ["--safe","--without-K"])
  , Case "pragma-builtin"
      "BuiltinPragma RString; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:550 | 2.7: Agda/Syntax/Concrete/Pretty.hs:614"
      (C.BuiltinPragma noRange (Ranged r1 "NATURAL") (q "Nat"))
  , Case "pragma-rewrite-empty"
      "RewritePragma names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:551 | 2.7: Agda/Syntax/Concrete/Pretty.hs:615"
      (C.RewritePragma noRange r1 [])
  , Case "pragma-overlap-defaultoverlap-empty"
      "OverlapPragma DefaultOverlap / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [] DefaultOverlap)
  , Case "pragma-overlap-overlappable-empty"
      "OverlapPragma Overlappable / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [] Overlappable)
  , Case "pragma-overlap-overlapping-empty"
      "OverlapPragma Overlapping / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [] Overlapping)
  , Case "pragma-overlap-overlaps-empty"
      "OverlapPragma Overlaps / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [] Overlaps)
  , Case "pragma-overlap-incoherent-empty"
      "OverlapPragma Incoherent / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [] Incoherent)
  , Case "pragma-overlap-fieldoverlap-empty"
      "OverlapPragma FieldOverlap / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [] FieldOverlap)
  , Case "pragma-rewrite-one"
      "RewritePragma names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:551 | 2.7: Agda/Syntax/Concrete/Pretty.hs:615"
      (C.RewritePragma noRange r1 [q "f"])
  , Case "pragma-overlap-defaultoverlap-one"
      "OverlapPragma DefaultOverlap / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f"] DefaultOverlap)
  , Case "pragma-overlap-overlappable-one"
      "OverlapPragma Overlappable / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f"] Overlappable)
  , Case "pragma-overlap-overlapping-one"
      "OverlapPragma Overlapping / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f"] Overlapping)
  , Case "pragma-overlap-overlaps-one"
      "OverlapPragma Overlaps / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f"] Overlaps)
  , Case "pragma-overlap-incoherent-one"
      "OverlapPragma Incoherent / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f"] Incoherent)
  , Case "pragma-overlap-fieldoverlap-one"
      "OverlapPragma FieldOverlap / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f"] FieldOverlap)
  , Case "pragma-rewrite-many"
      "RewritePragma names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:551 | 2.7: Agda/Syntax/Concrete/Pretty.hs:615"
      (C.RewritePragma noRange r1 [q "f",q "g"])
  , Case "pragma-overlap-defaultoverlap-many"
      "OverlapPragma DefaultOverlap / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f",q "g"] DefaultOverlap)
  , Case "pragma-overlap-overlappable-many"
      "OverlapPragma Overlappable / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f",q "g"] Overlappable)
  , Case "pragma-overlap-overlapping-many"
      "OverlapPragma Overlapping / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f",q "g"] Overlapping)
  , Case "pragma-overlap-overlaps-many"
      "OverlapPragma Overlaps / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f",q "g"] Overlaps)
  , Case "pragma-overlap-incoherent-many"
      "OverlapPragma Incoherent / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f",q "g"] Incoherent)
  , Case "pragma-overlap-fieldoverlap-many"
      "OverlapPragma FieldOverlap / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:589 | 2.7: Agda/Syntax/Concrete/Pretty.hs:653"
      (C.OverlapPragma noRange [q "f",q "g"] FieldOverlap)
  , Case "pragma-foreign-empty"
      "ForeignPragma lines empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:555 | 2.7: Agda/Syntax/Concrete/Pretty.hs:619"
      (C.ForeignPragma noRange (Ranged r1 "GHC") "")
  , Case "pragma-foreign-one"
      "ForeignPragma lines one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:555 | 2.7: Agda/Syntax/Concrete/Pretty.hs:619"
      (C.ForeignPragma noRange (Ranged r1 "GHC") "x = 0")
  , Case "pragma-foreign-multiline"
      "ForeignPragma lines multiline; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:555 | 2.7: Agda/Syntax/Concrete/Pretty.hs:619"
      (C.ForeignPragma noRange (Ranged r1 "GHC") "x = 0\ny = 1\n")
  , Case "pragma-compile-empty"
      "CompilePragma textNonEmpty empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:553 | 2.7: Agda/Syntax/Concrete/Pretty.hs:617"
      (C.CompilePragma noRange (Ranged r1 "GHC") (q "T") "")
  , Case "pragma-compile-nonempty"
      "CompilePragma textNonEmpty nonempty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:553 | 2.7: Agda/Syntax/Concrete/Pretty.hs:617"
      (C.CompilePragma noRange (Ranged r1 "GHC") (q "T") "type T = Int")
  , Case "pragma-inline-true"
      "InlinePragma True; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:563 | 2.7: Agda/Syntax/Concrete/Pretty.hs:627"
      (C.InlinePragma noRange True (q "f"))
  , Case "pragma-inline-false"
      "InlinePragma False; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:567 | 2.7: Agda/Syntax/Concrete/Pretty.hs:631"
      (C.InlinePragma noRange False (q "f"))
  , Case "pragma-impossible-empty"
      "ImpossiblePragma strings empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:569 | 2.7: Agda/Syntax/Concrete/Pretty.hs:633"
      (C.ImpossiblePragma noRange [])
  , Case "pragma-impossible-one"
      "ImpossiblePragma strings one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:569 | 2.7: Agda/Syntax/Concrete/Pretty.hs:633"
      (C.ImpossiblePragma noRange ["here"])
  , Case "pragma-impossible-many"
      "ImpossiblePragma strings many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:569 | 2.7: Agda/Syntax/Concrete/Pretty.hs:633"
      (C.ImpossiblePragma noRange ["here","there"])
  , Case "pragma-termination-nocheck"
      "TerminationCheckPragma nocheck; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:573; Agda/Syntax/Concrete/Pretty.hs:576 | 2.7: Agda/Syntax/Concrete/Pretty.hs:637; Agda/Syntax/Concrete/Pretty.hs:640"
      (C.TerminationCheckPragma noRange (NoTerminationCheck))
  , Case "pragma-termination-nonterminating"
      "TerminationCheckPragma nonterminating; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:573; Agda/Syntax/Concrete/Pretty.hs:577 | 2.7: Agda/Syntax/Concrete/Pretty.hs:637; Agda/Syntax/Concrete/Pretty.hs:641"
      (C.TerminationCheckPragma noRange (NonTerminating))
  , Case "pragma-termination-terminating"
      "TerminationCheckPragma terminating; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:573; Agda/Syntax/Concrete/Pretty.hs:578 | 2.7: Agda/Syntax/Concrete/Pretty.hs:637; Agda/Syntax/Concrete/Pretty.hs:642"
      (C.TerminationCheckPragma noRange (Terminating))
  , Case "pragma-termination-measure"
      "TerminationCheckPragma measure; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:573; Agda/Syntax/Concrete/Pretty.hs:579 | 2.7: Agda/Syntax/Concrete/Pretty.hs:637; Agda/Syntax/Concrete/Pretty.hs:643"
      (C.TerminationCheckPragma noRange (TerminationMeasure r1 (n "n")))
  , Case "pragma-warningonusage-empty"
      "WarningOnUsage text quoting empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:581 | 2.7: Agda/Syntax/Concrete/Pretty.hs:645"
      (C.WarningOnUsage noRange (q "f") "")
  , Case "pragma-warningonusage-space"
      "WarningOnUsage text quoting space; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:581 | 2.7: Agda/Syntax/Concrete/Pretty.hs:645"
      (C.WarningOnUsage noRange (q "f") "use f instead")
  , Case "pragma-warningonusage-escape"
      "WarningOnUsage text quoting escape; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:581 | 2.7: Agda/Syntax/Concrete/Pretty.hs:645"
      (C.WarningOnUsage noRange (q "f") "quote \" and newline\n")
  , Case "pragma-warningonimport-empty"
      "WarningOnImport text quoting empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:582 | 2.7: Agda/Syntax/Concrete/Pretty.hs:646"
      (C.WarningOnImport noRange "")
  , Case "pragma-warningonimport-space"
      "WarningOnImport text quoting space; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:582 | 2.7: Agda/Syntax/Concrete/Pretty.hs:646"
      (C.WarningOnImport noRange "use f instead")
  , Case "pragma-warningonimport-escape"
      "WarningOnImport text quoting escape; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:582 | 2.7: Agda/Syntax/Concrete/Pretty.hs:646"
      (C.WarningOnImport noRange "quote \" and newline\n")
  , Case "pragma-display"
      "DisplayPragma pattern/expression boundary; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:584 | 2.7: Agda/Syntax/Concrete/Pretty.hs:648"
      (C.DisplayPragma noRange (C.AppP p (na p)) app)
  , Case "pragma-polarity-empty"
      "PolarityPragma occurrences empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:586 | 2.7: Agda/Syntax/Concrete/Pretty.hs:650"
      (C.PolarityPragma noRange (n "f") [])
  , Case "pragma-polarity-one"
      "PolarityPragma occurrences one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:586 | 2.7: Agda/Syntax/Concrete/Pretty.hs:650"
      (C.PolarityPragma noRange (n "f") [occ Unused])
  , Case "pragma-polarity-many"
      "PolarityPragma occurrences many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556 | 2.8: Agda/Syntax/Concrete/Pretty.hs:586 | 2.7: Agda/Syntax/Concrete/Pretty.hs:650"
      (C.PolarityPragma noRange (n "f") [occ Mixed,occ JustNeg,occ JustPos,occ StrictPos,occ GuardPos])
  , Case "name-plain"
      "Name one Id; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433 | 2.8: Agda/Syntax/Concrete/Name.hs:408 | 2.7: Agda/Syntax/Concrete/Name.hs:408"
      (n "x")
  , Case "name-operator"
      "Name holes at ends; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433 | 2.8: Agda/Syntax/Concrete/Name.hs:408 | 2.7: Agda/Syntax/Concrete/Name.hs:408"
      (parts [C.Hole,C.Id "+",C.Hole])
  , Case "name-mixfix"
      "Name interior holes; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433 | 2.8: Agda/Syntax/Concrete/Name.hs:408 | 2.7: Agda/Syntax/Concrete/Name.hs:408"
      (parts [C.Id "if",C.Hole,C.Id "then",C.Hole,C.Id "else",C.Hole])
  , Case "name-hole"
      "Name sole Hole; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433 | 2.8: Agda/Syntax/Concrete/Name.hs:408 | 2.7: Agda/Syntax/Concrete/Name.hs:408"
      (parts [C.Hole])
  , Case "name-noname"
      "NoName; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433 | 2.8: Agda/Syntax/Concrete/Name.hs:409 | 2.7: Agda/Syntax/Concrete/Name.hs:409"
      (anon)
  , Case "name-range"
      "Name actual range; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433 | 2.8: Agda/Syntax/Concrete/Name.hs:407 | 2.7: Agda/Syntax/Concrete/Name.hs:407"
      (setRange r1 (n "x"))
  , Case "name-out-of-scope"
      "Name scope metadata ignored; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433 | 2.8: Agda/Syntax/Concrete/Name.hs:408 | 2.7: Agda/Syntax/Concrete/Name.hs:408"
      (C.Name noRange C.NotInScope (L1.singleton (C.Id "x")))
  , Case "qname-simple"
      "QName; src/Render/Name.hs:22; Agda/Syntax/Concrete/Name.hs:441 | 2.8: Agda/Syntax/Concrete/Name.hs:419; Agda/Syntax/Concrete/Name.hs:417 | 2.7: Agda/Syntax/Concrete/Name.hs:419; Agda/Syntax/Concrete/Name.hs:417"
      (q "x")
  , Case "qname-qualified"
      "Qual named; src/Render/Name.hs:22; Agda/Syntax/Concrete/Name.hs:441 | 2.8: Agda/Syntax/Concrete/Name.hs:416; Agda/Syntax/Concrete/Name.hs:417 | 2.7: Agda/Syntax/Concrete/Name.hs:416; Agda/Syntax/Concrete/Name.hs:417"
      (C.Qual (n "M") (C.Qual (n "N") (q "x")))
  , Case "qname-anonymous"
      "Qual NoName omitted; src/Render/Name.hs:22; Agda/Syntax/Concrete/Name.hs:441 | 2.8: Agda/Syntax/Concrete/Name.hs:416; Agda/Syntax/Concrete/Name.hs:417 | 2.7: Agda/Syntax/Concrete/Name.hs:416; Agda/Syntax/Concrete/Name.hs:417"
      (C.Qual anon (q "x"))
  , Case "qname-hole-module"
      "Qual underscore Name omitted; src/Render/Name.hs:22; Agda/Syntax/Concrete/Name.hs:441 | 2.8: Agda/Syntax/Concrete/Name.hs:416; Agda/Syntax/Concrete/Name.hs:417 | 2.7: Agda/Syntax/Concrete/Name.hs:416; Agda/Syntax/Concrete/Name.hs:417"
      (C.Qual (parts [C.Hole]) (q "x"))
  , Case "qname-raw-underscore"
      "Qual raw Id underscore omitted; src/Render/Name.hs:22; Agda/Syntax/Concrete/Name.hs:441 | 2.8: Agda/Syntax/Concrete/Name.hs:416; Agda/Syntax/Concrete/Name.hs:417 | 2.7: Agda/Syntax/Concrete/Name.hs:416; Agda/Syntax/Concrete/Name.hs:417"
      (C.Qual (n "_") (q "x"))
  , Case "namepart-hole"
      "Hole; src/Render/Name.hs:13; Agda/Syntax/Concrete/Name.hs:437 | 2.8: Agda/Syntax/Concrete/Name.hs:412 | 2.7: Agda/Syntax/Concrete/Name.hs:412"
      (C.Hole)
  , Case "namepart-id"
      "Id; src/Render/Name.hs:13; Agda/Syntax/Concrete/Name.hs:437 | 2.8: Agda/Syntax/Concrete/Name.hs:413 | 2.7: Agda/Syntax/Concrete/Name.hs:413"
      (C.Id "x")
  , Case "literal-zero"
      "Literal zero; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:31 | 2.7: Agda/Syntax/Literal.hs:31"
      (LitNat 0)
  , Case "literal-negative"
      "Literal negative; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:31 | 2.7: Agda/Syntax/Literal.hs:31"
      (LitNat (-1))
  , Case "literal-large"
      "Literal large; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:31 | 2.7: Agda/Syntax/Literal.hs:31"
      (LitNat 1234567890123456789012345678901234567890)
  , Case "literal-word-zero"
      "Literal word-zero; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitWord64 0)
  , Case "literal-word-max"
      "Literal word-max; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitWord64 18446744073709551615)
  , Case "literal-float-zero"
      "Literal float-zero; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241 | 2.7: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241"
      (LitFloat 0)
  , Case "literal-float-negative-zero"
      "Literal float-negative-zero; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241 | 2.7: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241"
      (LitFloat (-0.0))
  , Case "literal-float-integral"
      "Literal float-integral; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241 | 2.7: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241"
      (LitFloat 42)
  , Case "literal-float-fraction"
      "Literal float-fraction; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241 | 2.7: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241"
      (LitFloat 1.25)
  , Case "literal-float-negative"
      "Literal float-negative; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241 | 2.7: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241"
      (LitFloat (-1.25))
  , Case "literal-float-small"
      "Literal float-small; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241 | 2.7: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241"
      (LitFloat 1e-100)
  , Case "literal-float-large"
      "Literal float-large; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241 | 2.7: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241"
      (LitFloat 1e100)
  , Case "literal-float-infinity"
      "Literal float-infinity; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241 | 2.7: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241"
      (LitFloat (1/0))
  , Case "literal-float-negative-infinity"
      "Literal float-negative-infinity; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241 | 2.7: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241"
      (LitFloat (-1/0))
  , Case "literal-float-nan"
      "Literal float-nan; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241 | 2.7: Agda/Syntax/Literal.hs:33; Agda/Utils/Float.hs:241"
      (LitFloat (0/0))
  , Case "literal-string-empty"
      "Literal string-empty; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:34; Agda/Syntax/Literal.hs:45 | 2.7: Agda/Syntax/Literal.hs:34; Agda/Syntax/Literal.hs:45"
      (LitString "")
  , Case "literal-string-space"
      "Literal string-space; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:34; Agda/Syntax/Literal.hs:45 | 2.7: Agda/Syntax/Literal.hs:34; Agda/Syntax/Literal.hs:45"
      (LitString "a b")
  , Case "literal-string-escape"
      "Literal string-escape; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:34; Agda/Syntax/Literal.hs:45 | 2.7: Agda/Syntax/Literal.hs:34; Agda/Syntax/Literal.hs:45"
      (LitString "quote \" slash \\ newline\n tab\t nul\NUL")
  , Case "literal-string-unicode"
      "Literal string-unicode; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:34; Agda/Syntax/Literal.hs:45 | 2.7: Agda/Syntax/Literal.hs:34; Agda/Syntax/Literal.hs:45"
      (LitString "λ→♭")
  , Case "literal-char-quote"
      "Literal char-quote; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:35; Agda/Syntax/Literal.hs:45 | 2.7: Agda/Syntax/Literal.hs:35; Agda/Syntax/Literal.hs:45"
      (LitChar '\'')
  , Case "literal-char-doublequote"
      "Literal char-doublequote; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:35; Agda/Syntax/Literal.hs:45 | 2.7: Agda/Syntax/Literal.hs:35; Agda/Syntax/Literal.hs:45"
      (LitChar '"' )
  , Case "literal-char-backslash"
      "Literal char-backslash; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:35; Agda/Syntax/Literal.hs:45 | 2.7: Agda/Syntax/Literal.hs:35; Agda/Syntax/Literal.hs:45"
      (LitChar '\\')
  , Case "literal-char-control"
      "Literal char-control; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:35; Agda/Syntax/Literal.hs:45 | 2.7: Agda/Syntax/Literal.hs:35; Agda/Syntax/Literal.hs:45"
      (LitChar '\n')
  , Case "literal-char-print"
      "Literal char-print; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:35; Agda/Syntax/Literal.hs:45 | 2.7: Agda/Syntax/Literal.hs:35; Agda/Syntax/Literal.hs:45"
      (LitChar 'λ')
  , Case "literal-qname"
      "Literal qname; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:36 | 2.7: Agda/Syntax/Literal.hs:36"
      (LitQName aq)
  , Case "literal-qname-renamed"
      "Literal qname-renamed; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:36 | 2.7: Agda/Syntax/Literal.hs:36"
      (LitQName (A.QName (A.MName []) (aName { A.nameConcrete = n "renamed" })))
  , Case "literal-qname-qualified"
      "Literal qname-qualified; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:36 | 2.7: Agda/Syntax/Literal.hs:36"
      (LitQName (A.QName (A.MName [aName,aName]) aName))
  , Case "literal-qname-anon-module"
      "Literal qname-anon-module; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:36 | 2.7: Agda/Syntax/Literal.hs:36"
      (LitQName (A.QName (A.MName [aName { A.nameConcrete = anon }]) aName))
  , Case "literal-meta"
      "Literal meta; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32 | 2.8: Agda/Syntax/Literal.hs:37 | 2.7: Agda/Syntax/Literal.hs:37"
#if MIN_VERSION_Agda(2,8,0)
      (LitMeta (TopLevelModuleName noRange (ModuleNameHash 0) (L1.singleton "M") False) (MetaId 3 (ModuleNameHash 7)))
#else
      (LitMeta (TopLevelModuleName noRange (ModuleNameHash 0) (L1.singleton "M")) (MetaId 3 (ModuleNameHash 7)))
#endif
  , Case "constraint-oftype"
      "OutputConstraint oftype; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:515 | 2.7: Agda/Interaction/BasicOps.hs:533"
      (OfType x app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-justtype"
      "OutputConstraint justtype; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:516 | 2.7: Agda/Interaction/BasicOps.hs:534"
      (JustType app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-justsort"
      "OutputConstraint justsort; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:517 | 2.7: Agda/Interaction/BasicOps.hs:535"
      (JustSort app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-assign"
      "OutputConstraint assign; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:524 | 2.7: Agda/Interaction/BasicOps.hs:542"
      (Assign x app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-typedassign"
      "OutputConstraint typedassign; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:525 | 2.7: Agda/Interaction/BasicOps.hs:543"
      (TypedAssign x app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-emptytype"
      "OutputConstraint emptytype; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:529 | 2.7: Agda/Interaction/BasicOps.hs:547"
      (IsEmptyType app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-sizeltsat"
      "OutputConstraint sizeltsat; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:530 | 2.7: Agda/Interaction/BasicOps.hs:548"
      (SizeLtSat app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-resolveinstance"
      "OutputConstraint resolveinstance; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:535 | 2.7: Agda/Interaction/BasicOps.hs:553"
      (ResolveInstanceOF aq :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-pts"
      "OutputConstraint pts; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:537 | 2.7: Agda/Interaction/BasicOps.hs:555"
      (PTSInstance app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkfundef"
      "OutputConstraint checkfundef; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:538 | 2.7: Agda/Interaction/BasicOps.hs:556"
      (PostponedCheckFunDef aq app ignoredErr :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checklock"
      "OutputConstraint checklock; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:542 | 2.7: Agda/Interaction/BasicOps.hs:560"
      (CheckLock app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-datasort"
      "OutputConstraint datasort; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:541 | 2.7: Agda/Interaction/BasicOps.hs:559"
      (DataSort aq app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpintype-cmpeq"
      "CmpInType comparison CmpEq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:518 | 2.7: Agda/Interaction/BasicOps.hs:536"
      (CmpInType CmpEq app x y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpintype-cmpleq"
      "CmpInType comparison CmpLeq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:518 | 2.7: Agda/Interaction/BasicOps.hs:536"
      (CmpInType CmpLeq app x y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmptypes-cmpeq"
      "CmpTypes comparison CmpEq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:520 | 2.7: Agda/Interaction/BasicOps.hs:538"
      (CmpTypes CmpEq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmptypes-cmpleq"
      "CmpTypes comparison CmpLeq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:520 | 2.7: Agda/Interaction/BasicOps.hs:538"
      (CmpTypes CmpLeq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmplevels-cmpeq"
      "CmpLevels comparison CmpEq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:521 | 2.7: Agda/Interaction/BasicOps.hs:539"
      (CmpLevels CmpEq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmplevels-cmpleq"
      "CmpLevels comparison CmpLeq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:521 | 2.7: Agda/Interaction/BasicOps.hs:539"
      (CmpLevels CmpLeq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpteles-cmpeq"
      "CmpTeles comparison CmpEq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:522"
      (CmpTeles CmpEq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpteles-cmpleq"
      "CmpTeles comparison CmpLeq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:522"
      (CmpTeles CmpLeq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpsorts-cmpeq"
      "CmpSorts comparison CmpEq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:523 | 2.7: Agda/Interaction/BasicOps.hs:541"
      (CmpSorts CmpEq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpsorts-cmpleq"
      "CmpSorts comparison CmpLeq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:523 | 2.7: Agda/Interaction/BasicOps.hs:541"
      (CmpSorts CmpLeq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpelim-empty"
      "CmpElim polarity and elimination lists empty; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:519 | 2.7: Agda/Interaction/BasicOps.hs:537"
      (CmpElim [] x [] [] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpelim-one"
      "CmpElim polarity and elimination lists one; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:519 | 2.7: Agda/Interaction/BasicOps.hs:537"
      (CmpElim [Covariant] x [x] [y] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpelim-many"
      "CmpElim polarity and elimination lists many; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:519 | 2.7: Agda/Interaction/BasicOps.hs:537"
      (CmpElim [Covariant,Contravariant,Invariant,Nonvariant] x [app,x] [y,app] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkargs-empty"
      "PostponedCheckArgs mparens: empty; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:526; Agda/Interaction/BasicOps.hs:528 | 2.7: Agda/Interaction/BasicOps.hs:544; Agda/Interaction/BasicOps.hs:546"
      (PostponedCheckArgs x [] y z :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkargs-one"
      "PostponedCheckArgs mparens: one; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:526; Agda/Interaction/BasicOps.hs:528 | 2.7: Agda/Interaction/BasicOps.hs:544; Agda/Interaction/BasicOps.hs:546"
      (PostponedCheckArgs x [x] y z :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkargs-many"
      "PostponedCheckArgs mparens: many; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:526; Agda/Interaction/BasicOps.hs:528 | 2.7: Agda/Interaction/BasicOps.hs:544; Agda/Interaction/BasicOps.hs:546"
      (PostponedCheckArgs x [x,app,C.Lit noRange (LitString "a b")] y z :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkargs-newline"
      "PostponedCheckArgs mparens: newline; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:526; Agda/Interaction/BasicOps.hs:528 | 2.7: Agda/Interaction/BasicOps.hs:544; Agda/Interaction/BasicOps.hs:546"
      (PostponedCheckArgs x [C.Underscore noRange (Just "a\nb")] y z :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkargs-tab"
      "PostponedCheckArgs mparens: tab; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:526; Agda/Interaction/BasicOps.hs:528 | 2.7: Agda/Interaction/BasicOps.hs:544; Agda/Interaction/BasicOps.hs:546"
      (PostponedCheckArgs x [C.Underscore noRange (Just "a\tb")] y z :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-findinstance-empty"
      "FindInstanceOF candidates empty; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:531 | 2.7: Agda/Interaction/BasicOps.hs:549"
      (FindInstanceOF x y [] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-findinstance-one"
      "FindInstanceOF candidates one; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:531 | 2.7: Agda/Interaction/BasicOps.hs:549"
      (FindInstanceOF x y [(x,app,y)] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-findinstance-many"
      "FindInstanceOF candidates many; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540 | 2.8: Agda/Interaction/BasicOps.hs:531 | 2.7: Agda/Interaction/BasicOps.hs:549"
      (FindInstanceOF x y [(x,app,y),(y,x,app)] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-usable-default"
      "UsableAtMod verbalize modality default; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2191; Agda/TypeChecking/Errors.hs:2194 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1955; Agda/TypeChecking/Errors.hs:1957"
      (UsableAtMod (defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-default"
      "Modality component composition default; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (defaultModality)
  , Case "constraint-usable-all"
      "UsableAtMod verbalize modality all; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2191 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1955"
#if MIN_VERSION_Agda(2,9,0)
      (UsableAtMod (modality irrel (Quantity0 Q0Inferred) Sharp polNeg) app :: OutputConstraint C.Expr C.Expr)
#else
      (UsableAtMod (modality irrel (Quantity0 Q0Inferred) Flat polNeg) app :: OutputConstraint C.Expr C.Expr)
#endif
  , Case "modality-all"
      "Modality component composition all; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:614 | 2.7: Agda/Syntax/Concrete/Pretty.hs:164"
#if MIN_VERSION_Agda(2,9,0)
      (modality irrel (Quantity0 Q0Inferred) Sharp polNeg)
#else
      (modality irrel (Quantity0 Q0Inferred) Flat polNeg)
#endif
  , Case "constraint-usable-rel-rel-inferred"
      "UsableAtMod verbalize modality rel-rel-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2161 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1934"
      (UsableAtMod (setRelevance relevantI defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-rel-inferred"
      "Modality component composition rel-rel-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setRelevance relevantI defaultModality)
  , Case "constraint-usable-rel-irr-inferred"
      "UsableAtMod verbalize modality rel-irr-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2161; Agda/TypeChecking/Errors.hs:2194 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1934; Agda/TypeChecking/Errors.hs:1957"
      (UsableAtMod (setRelevance irrelevantI defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-irr-inferred"
      "Modality component composition rel-irr-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setRelevance irrelevantI defaultModality)
  , Case "constraint-usable-rel-shape-inferred"
      "UsableAtMod verbalize modality rel-shape-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2161; Agda/TypeChecking/Errors.hs:2194 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1934; Agda/TypeChecking/Errors.hs:1957"
      (UsableAtMod (setRelevance shapeIrrI defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-shape-inferred"
      "Modality component composition rel-shape-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setRelevance shapeIrrI defaultModality)
  , Case "constraint-usable-q-zero-inferred"
      "UsableAtMod verbalize modality q-zero-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2167; Agda/TypeChecking/Errors.hs:2194 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1941; Agda/TypeChecking/Errors.hs:1957"
      (UsableAtMod (setQuantity (Quantity0 Q0Inferred) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-zero-inferred"
      "Modality component composition q-zero-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setQuantity (Quantity0 Q0Inferred) defaultModality)
  , Case "constraint-usable-q-zero"
      "UsableAtMod verbalize modality q-zero; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2167 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1941"
      (UsableAtMod (setQuantity (Quantity0 (Q0 noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-zero"
      "Modality component composition q-zero; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setQuantity (Quantity0 (Q0 noRange)) defaultModality)
  , Case "constraint-usable-q-erased"
      "UsableAtMod verbalize modality q-erased; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2167 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1941"
      (UsableAtMod (setQuantity (Quantity0 (Q0Erased noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-erased"
      "Modality component composition q-erased; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setQuantity (Quantity0 (Q0Erased noRange)) defaultModality)
  , Case "constraint-usable-q-one-inferred"
      "UsableAtMod verbalize modality q-one-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2167; Agda/TypeChecking/Errors.hs:2194 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1941; Agda/TypeChecking/Errors.hs:1957"
      (UsableAtMod (setQuantity (Quantity1 Q1Inferred) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-one-inferred"
      "Modality component composition q-one-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setQuantity (Quantity1 Q1Inferred) defaultModality)
  , Case "constraint-usable-q-one"
      "UsableAtMod verbalize modality q-one; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2167 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1941"
      (UsableAtMod (setQuantity (Quantity1 (Q1 noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-one"
      "Modality component composition q-one; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setQuantity (Quantity1 (Q1 noRange)) defaultModality)
  , Case "constraint-usable-q-linear"
      "UsableAtMod verbalize modality q-linear; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2167 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1941"
      (UsableAtMod (setQuantity (Quantity1 (Q1Linear noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-linear"
      "Modality component composition q-linear; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setQuantity (Quantity1 (Q1Linear noRange)) defaultModality)
  , Case "constraint-usable-q-omega-inferred"
      "UsableAtMod verbalize modality q-omega-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2167 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1941"
      (UsableAtMod (setQuantity (Quantityω QωInferred) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-omega-inferred"
      "Modality component composition q-omega-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setQuantity (Quantityω QωInferred) defaultModality)
  , Case "constraint-usable-q-omega"
      "UsableAtMod verbalize modality q-omega; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2167 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1941"
      (UsableAtMod (setQuantity (Quantityω (Qω noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-omega"
      "Modality component composition q-omega; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setQuantity (Quantityω (Qω noRange)) defaultModality)
  , Case "constraint-usable-q-plenty"
      "UsableAtMod verbalize modality q-plenty; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2167 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1941"
      (UsableAtMod (setQuantity (Quantityω (QωPlenty noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-plenty"
      "Modality component composition q-plenty; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setQuantity (Quantityω (QωPlenty noRange)) defaultModality)
  , Case "constraint-usable-coh-flat"
      "UsableAtMod verbalize modality coh-flat; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2173; Agda/TypeChecking/Errors.hs:2194 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1947; Agda/TypeChecking/Errors.hs:1957"
      (UsableAtMod (setCohesion Flat defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-coh-flat"
      "Modality component composition coh-flat; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setCohesion Flat defaultModality)
  , Case "constraint-usable-coh-continuous"
      "UsableAtMod verbalize modality coh-continuous; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2173 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1947"
      (UsableAtMod (setCohesion Continuous defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-coh-continuous"
      "Modality component composition coh-continuous; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setCohesion Continuous defaultModality)
  , Case "constraint-usable-coh-squash"
      "UsableAtMod verbalize modality coh-squash; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2173; Agda/TypeChecking/Errors.hs:2194 | 2.7: Agda/Interaction/BasicOps.hs:561; Agda/TypeChecking/Errors.hs:1947; Agda/TypeChecking/Errors.hs:1957"
      (UsableAtMod (setCohesion Squash defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-coh-squash"
      "Modality component composition coh-squash; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613 | 2.7: Agda/Syntax/Concrete/Pretty.hs:163"
      (setCohesion Squash defaultModality)
  , Case "outputform-unblocked-none-norange"
      "OutputForm unblocked; problem ids none; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:497; Agda/Syntax/Common/Pretty.hs:242; Agda/Interaction/BasicOps.hs:504; Agda/Interaction/BasicOps.hs:508 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:515; Agda/Syntax/Common/Pretty.hs:231; Agda/Interaction/BasicOps.hs:522; Agda/Interaction/BasicOps.hs:526"
      (OutputForm noRange [] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-unblocked-none-range"
      "OutputForm unblocked; problem ids none; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:497; Agda/Interaction/BasicOps.hs:508 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:515; Agda/Interaction/BasicOps.hs:526"
      (OutputForm r1 [] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-unblocked-one-norange"
      "OutputForm unblocked; problem ids one; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:497; Agda/Syntax/Common/Pretty.hs:242 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:515; Agda/Syntax/Common/Pretty.hs:231"
      (OutputForm noRange [ProblemId 1] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-unblocked-one-range"
      "OutputForm unblocked; problem ids one; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:497 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:515"
      (OutputForm r1 [ProblemId 1] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-unblocked-many-norange"
      "OutputForm unblocked; problem ids many; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:497 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:515"
      (OutputForm noRange [ProblemId 1,ProblemId 2] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-unblocked-many-range"
      "OutputForm unblocked; problem ids many; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:497 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:515"
      (OutputForm r1 [ProblemId 1,ProblemId 2] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-none-norange"
      "OutputForm stuck; problem ids none; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Syntax/Common/Pretty.hs:242; Agda/Interaction/BasicOps.hs:504 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Syntax/Common/Pretty.hs:231; Agda/Interaction/BasicOps.hs:522"
      (OutputForm noRange [] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-none-range"
      "OutputForm stuck; problem ids none; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:501 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:519"
      (OutputForm r1 [] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-one-norange"
      "OutputForm stuck; problem ids one; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493 | 2.7: Agda/Interaction/BasicOps.hs:511"
      (OutputForm noRange [ProblemId 1] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-one-range"
      "OutputForm stuck; problem ids one; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:501 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:519"
      (OutputForm r1 [ProblemId 1] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-many-norange"
      "OutputForm stuck; problem ids many; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493 | 2.7: Agda/Interaction/BasicOps.hs:511"
      (OutputForm noRange [ProblemId 1,ProblemId 2] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-many-range"
      "OutputForm stuck; problem ids many; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493 | 2.7: Agda/Interaction/BasicOps.hs:511"
      (OutputForm r1 [ProblemId 1,ProblemId 2] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-none-norange"
      "OutputForm blocked; problem ids none; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:504; Agda/Syntax/Internal/Blockers.hs:172 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:522; Agda/Syntax/Internal/Blockers.hs:172"
      (OutputForm noRange [] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-none-range"
      "OutputForm blocked; problem ids none; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493 | 2.7: Agda/Interaction/BasicOps.hs:511"
      (OutputForm r1 [] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-one-norange"
      "OutputForm blocked; problem ids one; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493 | 2.7: Agda/Interaction/BasicOps.hs:511"
      (OutputForm noRange [ProblemId 1] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-one-range"
      "OutputForm blocked; problem ids one; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493 | 2.7: Agda/Interaction/BasicOps.hs:511"
      (OutputForm r1 [ProblemId 1] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-many-norange"
      "OutputForm blocked; problem ids many; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493 | 2.7: Agda/Interaction/BasicOps.hs:511"
      (OutputForm noRange [ProblemId 1,ProblemId 2] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-many-range"
      "OutputForm blocked; problem ids many; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:501 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:519"
      (OutputForm r1 [ProblemId 1,ProblemId 2] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocker-all"
      "nonempty all blocker forwarded to internal renderer (not an Internal root); src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:504; Agda/Syntax/Internal/Blockers.hs:170; Agda/Syntax/Internal/Blockers.hs:173 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:522; Agda/Syntax/Internal/Blockers.hs:170; Agda/Syntax/Internal/Blockers.hs:173"
      (OutputForm r2 [ProblemId 3] (UnblockOnAll (Set.fromList [UnblockOnMeta (MetaId 1 (ModuleNameHash 0)),UnblockOnProblem (ProblemId 2)])) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocker-any"
      "nonempty any blocker forwarded to internal renderer (not an Internal root); src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520 | 2.8: Agda/Interaction/BasicOps.hs:493; Agda/Interaction/BasicOps.hs:504; Agda/Syntax/Internal/Blockers.hs:171; Agda/Syntax/Internal/Blockers.hs:174 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Interaction/BasicOps.hs:522; Agda/Syntax/Internal/Blockers.hs:171; Agda/Syntax/Internal/Blockers.hs:174"
      (OutputForm r2 [ProblemId 3] (UnblockOnAny (Set.singleton (UnblockOnDef aq))) oc :: OutputForm C.Expr C.Expr)
  , Case "ipface-empty"
      "IPFace equations comma-separated empty; src/Render/Interaction.hs:129; Agda/Interaction/BasicOps.hs:633 | 2.8: Agda/Interaction/BasicOps.hs:606 | 2.7: Agda/Interaction/BasicOps.hs:624"
      (IPFace' [] app)
  , Case "ipface-one"
      "IPFace equations comma-separated one; src/Render/Interaction.hs:129; Agda/Interaction/BasicOps.hs:633 | 2.8: Agda/Interaction/BasicOps.hs:606 | 2.7: Agda/Interaction/BasicOps.hs:624"
      (IPFace' [(x,y)] app)
  , Case "ipface-many"
      "IPFace equations comma-separated many; src/Render/Interaction.hs:129; Agda/Interaction/BasicOps.hs:633 | 2.8: Agda/Interaction/BasicOps.hs:606 | 2.7: Agda/Interaction/BasicOps.hs:624"
      (IPFace' [(x,y),(app,z)] app)
  , Case "position-withoutfile"
      "Position withoutfile line/column separator; src/Render/Position.hs:20; Agda/Syntax/Common/Pretty.hs:161 | 2.8: Agda/Syntax/Common/Pretty.hs:144 | 2.7: Agda/Syntax/Common/Pretty.hs:135"
      (Pn Strict.Nothing 8 2 4 :: Position)
  , Case "position-withfile"
      "Position withfile line/column separator; src/Render/Position.hs:20; Agda/Syntax/Common/Pretty.hs:161 | 2.8: Agda/Syntax/Common/Pretty.hs:144 | 2.7: Agda/Syntax/Common/Pretty.hs:135"
      (Pn (Strict.Just rf) 8 2 4)
  , Case "position-unit"
      "PositionWithoutFile line/column separator; src/Render/Position.hs:25; Agda/Syntax/Common/Pretty.hs:166 | 2.8: Agda/Syntax/Common/Pretty.hs:149 | 2.7: Agda/Syntax/Common/Pretty.hs:140"
      (Pn () 8 2 4)
  , Case "interval-unit-empty"
      "prettyInterval empty; src/Render/Position.hs:28; Agda/Syntax/Common/Pretty.hs:169 | 2.8: Agda/Syntax/Common/Pretty.hs:153; Agda/Syntax/Common/Pretty.hs:154 | 2.7: Agda/Syntax/Common/Pretty.hs:144; Agda/Syntax/Common/Pretty.hs:144"
      (ival () (Pn () 1 1 1) (Pn () 1 1 1))
  , Case "interval-none-empty"
      "interval file prefix none / empty; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186 | 2.8: Agda/Syntax/Common/Pretty.hs:169; Agda/Syntax/Common/Pretty.hs:174 | 2.7: Agda/Syntax/Common/Pretty.hs:158; Agda/Syntax/Common/Pretty.hs:163"
      (ival (Strict.Nothing) (Pn () 1 1 1) (Pn () 1 1 1) :: Interval)
  , Case "range-none-empty"
      "rangeToIntervalWithFile Just / none / empty; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190 | 2.8: Agda/Syntax/Common/Pretty.hs:177; Agda/Syntax/Common/Pretty.hs:178 | 2.7: Agda/Syntax/Common/Pretty.hs:166; Agda/Syntax/Common/Pretty.hs:167"
      (intervalToRange (Strict.Nothing) (ival () (Pn () 1 1 1) (Pn () 1 1 1)) :: Range)
  , Case "interval-file-empty"
      "interval file prefix file / empty; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186 | 2.8: Agda/Syntax/Common/Pretty.hs:169; Agda/Syntax/Common/Pretty.hs:174 | 2.7: Agda/Syntax/Common/Pretty.hs:158; Agda/Syntax/Common/Pretty.hs:163"
      (ival (Strict.Just rf) (Pn () 1 1 1) (Pn () 1 1 1) :: Interval)
  , Case "range-file-empty"
      "rangeToIntervalWithFile Just / file / empty; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190 | 2.8: Agda/Syntax/Common/Pretty.hs:177; Agda/Syntax/Common/Pretty.hs:178 | 2.7: Agda/Syntax/Common/Pretty.hs:166; Agda/Syntax/Common/Pretty.hs:167"
      (intervalToRange (Strict.Just rf) (ival () (Pn () 1 1 1) (Pn () 1 1 1)) :: Range)
  , Case "interval-unit-same-line"
      "prettyInterval same-line; src/Render/Position.hs:28; Agda/Syntax/Common/Pretty.hs:169 | 2.8: Agda/Syntax/Common/Pretty.hs:153; Agda/Syntax/Common/Pretty.hs:154; Agda/Syntax/Common/Pretty.hs:166 | 2.7: Agda/Syntax/Common/Pretty.hs:144; Agda/Syntax/Common/Pretty.hs:144; Agda/Syntax/Common/Pretty.hs:155"
      (ival () (Pn () 1 1 1) (Pn () 4 1 4))
  , Case "interval-none-same-line"
      "interval file prefix none / same-line; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186 | 2.8: Agda/Syntax/Common/Pretty.hs:169 | 2.7: Agda/Syntax/Common/Pretty.hs:158"
      (ival (Strict.Nothing) (Pn () 1 1 1) (Pn () 4 1 4) :: Interval)
  , Case "range-none-same-line"
      "rangeToIntervalWithFile Just / none / same-line; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190 | 2.8: Agda/Syntax/Common/Pretty.hs:177; Agda/Syntax/Common/Pretty.hs:178 | 2.7: Agda/Syntax/Common/Pretty.hs:166; Agda/Syntax/Common/Pretty.hs:167"
      (intervalToRange (Strict.Nothing) (ival () (Pn () 1 1 1) (Pn () 4 1 4)) :: Range)
  , Case "interval-file-same-line"
      "interval file prefix file / same-line; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186 | 2.8: Agda/Syntax/Common/Pretty.hs:169 | 2.7: Agda/Syntax/Common/Pretty.hs:158"
      (ival (Strict.Just rf) (Pn () 1 1 1) (Pn () 4 1 4) :: Interval)
  , Case "range-file-same-line"
      "rangeToIntervalWithFile Just / file / same-line; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190 | 2.8: Agda/Syntax/Common/Pretty.hs:177; Agda/Syntax/Common/Pretty.hs:178 | 2.7: Agda/Syntax/Common/Pretty.hs:166; Agda/Syntax/Common/Pretty.hs:167"
      (intervalToRange (Strict.Just rf) (ival () (Pn () 1 1 1) (Pn () 4 1 4)) :: Range)
  , Case "interval-unit-multiline"
      "prettyInterval multiline; src/Render/Position.hs:28; Agda/Syntax/Common/Pretty.hs:169 | 2.8: Agda/Syntax/Common/Pretty.hs:153; Agda/Syntax/Common/Pretty.hs:154; Agda/Syntax/Common/Pretty.hs:166 | 2.7: Agda/Syntax/Common/Pretty.hs:144; Agda/Syntax/Common/Pretty.hs:144; Agda/Syntax/Common/Pretty.hs:155"
      (ival () (Pn () 1 1 1) (Pn () 8 2 4))
  , Case "interval-none-multiline"
      "interval file prefix none / multiline; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186 | 2.8: Agda/Syntax/Common/Pretty.hs:169 | 2.7: Agda/Syntax/Common/Pretty.hs:158"
      (ival (Strict.Nothing) (Pn () 1 1 1) (Pn () 8 2 4) :: Interval)
  , Case "range-none-multiline"
      "rangeToIntervalWithFile Just / none / multiline; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190 | 2.8: Agda/Syntax/Common/Pretty.hs:177; Agda/Syntax/Common/Pretty.hs:178 | 2.7: Agda/Syntax/Common/Pretty.hs:166; Agda/Syntax/Common/Pretty.hs:167"
      (intervalToRange (Strict.Nothing) (ival () (Pn () 1 1 1) (Pn () 8 2 4)) :: Range)
  , Case "interval-file-multiline"
      "interval file prefix file / multiline; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186 | 2.8: Agda/Syntax/Common/Pretty.hs:169 | 2.7: Agda/Syntax/Common/Pretty.hs:158"
      (ival (Strict.Just rf) (Pn () 1 1 1) (Pn () 8 2 4) :: Interval)
  , Case "range-file-multiline"
      "rangeToIntervalWithFile Just / file / multiline; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190 | 2.8: Agda/Syntax/Common/Pretty.hs:177; Agda/Syntax/Common/Pretty.hs:178 | 2.7: Agda/Syntax/Common/Pretty.hs:166; Agda/Syntax/Common/Pretty.hs:167"
      (intervalToRange (Strict.Just rf) (ival () (Pn () 1 1 1) (Pn () 8 2 4)) :: Range)
  , Case "range-none"
      "rangeToIntervalWithFile Nothing; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190 | 2.8: Agda/Syntax/Common/Pretty.hs:177; Agda/Syntax/Common/Pretty.hs:178 | 2.7: Agda/Syntax/Common/Pretty.hs:166; Agda/Syntax/Common/Pretty.hs:167"
      (noRange :: Range)
  , Case "range-disjoint"
      "Range multiple intervals collapsed to covering interval; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190 | 2.8: Agda/Syntax/Common/Pretty.hs:177; Agda/Syntax/Common/Pretty.hs:178 | 2.7: Agda/Syntax/Common/Pretty.hs:166; Agda/Syntax/Common/Pretty.hs:167"
      (r1 <> r2)
  , Case "rangefile"
      "RangeFile forwards absolute path; src/Render/Position.hs:15; Agda/Syntax/Common/Pretty.hs:155 | 2.8: Agda/Syntax/Common/Pretty.hs:138 | 2.7: Agda/Syntax/Common/Pretty.hs:132"
      (rf)
  , Case "absolute-path"
      "AbsolutePath; src/Render/Position.hs:12; Agda/Syntax/Common/Pretty.hs:152 | 2.8: Agda/Syntax/Common/Pretty.hs:135 | 2.7: Agda/Syntax/Common/Pretty.hs:129"
      (path)
  , Case "nameid-zero"
      "NameId zero; src/Render/Common.hs:54; Agda/Syntax/Common.hs:3531 | 2.8: Agda/Syntax/Common.hs:3225 | 2.7: Agda/Syntax/Common.hs:2530"
      (NameId 0 (ModuleNameHash 0))
  , Case "nameid-nonzero"
      "NameId nonzero; src/Render/Common.hs:54; Agda/Syntax/Common.hs:3531 | 2.8: Agda/Syntax/Common.hs:3225 | 2.7: Agda/Syntax/Common.hs:2530"
      (NameId 12 (ModuleNameHash 34))
  , Case "metaid"
      "MetaId module hash; src/Render/Common.hs:58; Agda/Syntax/Common.hs:3561 | 2.8: Agda/Syntax/Common.hs:3253 | 2.7: Agda/Syntax/Common.hs:2558"
      (MetaId 12 (ModuleNameHash 34))
  , Case "interactionid"
      "InteractionId index; src/Render/Concrete.hs:67; Agda/Syntax/Common.hs:3687 | 2.8: Agda/Syntax/Common.hs:3379 | 2.7: Agda/Syntax/Common.hs:2684"
      (InteractionId 17)
  , Case "namedmeta-empty"
      "NamedMeta prefix empty; src/Render/TypeChecking.hs:10; Agda/TypeChecking/Monad/Base.hs:2146 | 2.8: Agda/TypeChecking/Monad/Base.hs:1896 | 2.7: Agda/TypeChecking/Monad/Base.hs:1618"
      (NamedMeta "" (MetaId 12 (ModuleNameHash 34)))
  , Case "namedmeta-underscore"
      "NamedMeta prefix underscore; src/Render/TypeChecking.hs:10; Agda/TypeChecking/Monad/Base.hs:2146 | 2.8: Agda/TypeChecking/Monad/Base.hs:1897 | 2.7: Agda/TypeChecking/Monad/Base.hs:1619"
      (NamedMeta "_" (MetaId 12 (ModuleNameHash 34)))
  , Case "namedmeta-named"
      "NamedMeta prefix named; src/Render/TypeChecking.hs:10; Agda/TypeChecking/Monad/Base.hs:2146 | 2.8: Agda/TypeChecking/Monad/Base.hs:1898 | 2.7: Agda/TypeChecking/Monad/Base.hs:1620"
      (NamedMeta "goal" (MetaId 12 (ModuleNameHash 34)))
  , Case "comparison-cmpeq"
      "constructor CmpEq; src/Render/TypeChecking.hs:28; Agda/TypeChecking/Monad/Base.hs:1812 | 2.8: Agda/TypeChecking/Monad/Base.hs:1567 | 2.7: Agda/TypeChecking/Monad/Base.hs:1302"
      (CmpEq)
  , Case "comparison-cmpleq"
      "constructor CmpLeq; src/Render/TypeChecking.hs:28; Agda/TypeChecking/Monad/Base.hs:1812 | 2.8: Agda/TypeChecking/Monad/Base.hs:1568 | 2.7: Agda/TypeChecking/Monad/Base.hs:1303"
      (CmpLeq)
  , Case "polarity-covariant"
      "constructor Covariant; src/Render/TypeChecking.hs:32; Agda/TypeChecking/Monad/Base.hs:2689 | 2.8: Agda/TypeChecking/Monad/Base.hs:2463 | 2.7: Agda/TypeChecking/Monad/Base.hs:2189"
      (Covariant)
  , Case "polarity-contravariant"
      "constructor Contravariant; src/Render/TypeChecking.hs:32; Agda/TypeChecking/Monad/Base.hs:2689 | 2.8: Agda/TypeChecking/Monad/Base.hs:2464 | 2.7: Agda/TypeChecking/Monad/Base.hs:2190"
      (Contravariant)
  , Case "polarity-invariant"
      "constructor Invariant; src/Render/TypeChecking.hs:32; Agda/TypeChecking/Monad/Base.hs:2689 | 2.8: Agda/TypeChecking/Monad/Base.hs:2465 | 2.7: Agda/TypeChecking/Monad/Base.hs:2191"
      (Invariant)
  , Case "polarity-nonvariant"
      "constructor Nonvariant; src/Render/TypeChecking.hs:32; Agda/TypeChecking/Monad/Base.hs:2689 | 2.8: Agda/TypeChecking/Monad/Base.hs:2466 | 2.7: Agda/TypeChecking/Monad/Base.hs:2192"
      (Nonvariant)
  , Case "occurrence-unused"
      "constructor Unused; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40 | 2.8: Agda/TypeChecking/Positivity/Occurrence.hs:103 | 2.7: Agda/TypeChecking/Positivity/Occurrence.hs:89"
      (Unused)
  , Case "occurrence-mixed"
      "constructor Mixed; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40 | 2.8: Agda/TypeChecking/Positivity/Occurrence.hs:104 | 2.7: Agda/TypeChecking/Positivity/Occurrence.hs:90"
      (Mixed)
  , Case "occurrence-justneg"
      "constructor JustNeg; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40 | 2.8: Agda/TypeChecking/Positivity/Occurrence.hs:105 | 2.7: Agda/TypeChecking/Positivity/Occurrence.hs:91"
      (JustNeg)
  , Case "occurrence-justpos"
      "constructor JustPos; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40 | 2.8: Agda/TypeChecking/Positivity/Occurrence.hs:106 | 2.7: Agda/TypeChecking/Positivity/Occurrence.hs:92"
      (JustPos)
  , Case "occurrence-strictpos"
      "constructor StrictPos; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40 | 2.8: Agda/TypeChecking/Positivity/Occurrence.hs:107 | 2.7: Agda/TypeChecking/Positivity/Occurrence.hs:93"
      (StrictPos)
  , Case "occurrence-guardpos"
      "constructor GuardPos; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40 | 2.8: Agda/TypeChecking/Positivity/Occurrence.hs:108 | 2.7: Agda/TypeChecking/Positivity/Occurrence.hs:94"
      (GuardPos)
  , Case "problemid"
      "ProblemId numeric; src/Render/TypeChecking.hs:25; Agda/Syntax/Common.hs:3602 | 2.8: Agda/Syntax/Common.hs:3293 | 2.7: Agda/Syntax/Common.hs:2598"
      (ProblemId 17)
  , Case "list-expr-empty"
      "generic list with C.Expr prettyList / empty; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129 | 2.8: Agda/Syntax/Common/Pretty.hs:115 | 2.7: Agda/Syntax/Common/Pretty.hs:109"
      ([] :: [C.Expr])
  , Case "list-expr-one"
      "generic list with C.Expr prettyList / one; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129 | 2.8: Agda/Syntax/Common/Pretty.hs:115 | 2.7: Agda/Syntax/Common/Pretty.hs:109"
      ([x] :: [C.Expr])
  , Case "list-expr-many"
      "generic list with C.Expr prettyList / many; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129 | 2.8: Agda/Syntax/Common/Pretty.hs:115 | 2.7: Agda/Syntax/Common/Pretty.hs:109"
      ([x,app] :: [C.Expr])
  , Case "list-pattern-empty"
      "generic list with C.Pattern prettyList / empty; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129 | 2.8: Agda/Syntax/Common/Pretty.hs:115; Agda/Syntax/Concrete/Pretty.hs:605 | 2.7: Agda/Syntax/Common/Pretty.hs:109; Agda/Syntax/Concrete/Pretty.hs:699"
      ([] :: [C.Pattern])
  , Case "list-pattern-one"
      "generic list with C.Pattern prettyList / one; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129 | 2.8: Agda/Syntax/Common/Pretty.hs:115; Agda/Syntax/Concrete/Pretty.hs:605 | 2.7: Agda/Syntax/Common/Pretty.hs:109; Agda/Syntax/Concrete/Pretty.hs:699"
      ([p] :: [C.Pattern])
  , Case "list-pattern-many"
      "generic list with C.Pattern prettyList / many; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129 | 2.8: Agda/Syntax/Common/Pretty.hs:115; Agda/Syntax/Concrete/Pretty.hs:605 | 2.7: Agda/Syntax/Common/Pretty.hs:109; Agda/Syntax/Concrete/Pretty.hs:699"
      ([p,p] :: [C.Pattern])
  , Case "list-notationpart-empty"
      "generic list with NotationPart prettyList / empty; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129 | 2.8: Agda/Syntax/Common/Pretty.hs:115; Agda/Syntax/Concrete/Pretty.hs:597 | 2.7: Agda/Syntax/Common/Pretty.hs:109; Agda/Syntax/Concrete/Pretty.hs:677"
      ([] :: [NotationPart])
  , Case "list-notationpart-one"
      "generic list with NotationPart prettyList / one; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129 | 2.8: Agda/Syntax/Common/Pretty.hs:115; Agda/Syntax/Concrete/Pretty.hs:597 | 2.7: Agda/Syntax/Common/Pretty.hs:109; Agda/Syntax/Concrete/Pretty.hs:677"
      ([IdPart (Ranged noRange "a")] :: [NotationPart])
  , Case "list-notationpart-many"
      "generic list with NotationPart prettyList / many; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129 | 2.8: Agda/Syntax/Common/Pretty.hs:115; Agda/Syntax/Concrete/Pretty.hs:597 | 2.7: Agda/Syntax/Common/Pretty.hs:109; Agda/Syntax/Concrete/Pretty.hs:677"
      ([IdPart (Ranged noRange "a"),HolePart noRange (na (Ranged noRange 0))] :: [NotationPart])
  , Case "list1-minimum"
      "generic List1 minimum; src/Render/Class.hs:90; Agda/Syntax/Common/Pretty.hs:132 | 2.8: Agda/Syntax/Common/Pretty.hs:118 | 2.7: Agda/Syntax/Common/Pretty.hs:112"
      (L1.singleton x)
  , Case "list1-many"
      "generic List1 several; src/Render/Class.hs:90; Agda/Syntax/Common/Pretty.hs:132 | 2.8: Agda/Syntax/Common/Pretty.hs:118 | 2.7: Agda/Syntax/Common/Pretty.hs:112"
      (L1.fromList [x,app,y] :: L1.List1 C.Expr)
  , Case "maybe-nothing"
      "Maybe nothing; src/Render/Class.hs:83; Agda/Syntax/Common/Pretty.hs:121 | 2.8: Agda/Syntax/Common/Pretty.hs:112 | 2.7: Agda/Syntax/Common/Pretty.hs:106"
      (Nothing :: Maybe C.Expr)
  , Case "maybe-just"
      "Maybe just; src/Render/Class.hs:83; Agda/Syntax/Common/Pretty.hs:121 | 2.8: Agda/Syntax/Common/Pretty.hs:113 | 2.7: Agda/Syntax/Common/Pretty.hs:107"
      (Just app)
  , Case "either-left"
      "Either Left field assignment; src/Render/Concrete.hs:171; Agda/Syntax/Concrete/Pretty.hs:204 | 2.8: Agda/Syntax/Concrete/Pretty.hs:198 | 2.7: Agda/Syntax/Concrete/Pretty.hs:273"
      (Left (C.FieldAssignment (n "f") app) :: C.RecordAssignment)
  , Case "either-right"
      "Either Right module assignment; src/Render/Concrete.hs:171; Agda/Syntax/Concrete/Pretty.hs:204 | 2.8: Agda/Syntax/Concrete/Pretty.hs:198 | 2.7: Agda/Syntax/Concrete/Pretty.hs:273"
      (Right (C.ModuleAssignment (q "M") [] imp) :: C.RecordAssignment)
  , Case "text-empty"
      "Text primitive empty; src/Render/Class.hs:77; Agda/Syntax/Common/Pretty.hs:99 | 2.8: Agda/Syntax/Common/Pretty.hs:92 | 2.7: Agda/Syntax/Common/Pretty.hs:89"
      (Text.empty)
  , Case "text-space"
      "Text primitive space; src/Render/Class.hs:77; Agda/Syntax/Common/Pretty.hs:99 | 2.8: Agda/Syntax/Common/Pretty.hs:92 | 2.7: Agda/Syntax/Common/Pretty.hs:89"
      (Text.pack "a b")
  , Case "text-escape"
      "Text primitive escape; src/Render/Class.hs:77; Agda/Syntax/Common/Pretty.hs:99 | 2.8: Agda/Syntax/Common/Pretty.hs:92 | 2.7: Agda/Syntax/Common/Pretty.hs:89"
      (Text.pack "a\nb")
  , Case "abstract-name"
      "abstract Name concrete spelling; src/Render/Name.hs:31; Agda/Syntax/Abstract/Name.hs:655 | 2.8: Agda/Syntax/Abstract/Name.hs:383 | 2.7: Agda/Syntax/Abstract/Name.hs:376"
      (aName)
  , Case "abstract-name-renamed"
      "abstract Name uses concrete spelling even when canonical differs; src/Render/Name.hs:31; Agda/Syntax/Abstract/Name.hs:655 | 2.8: Agda/Syntax/Abstract/Name.hs:383 | 2.7: Agda/Syntax/Abstract/Name.hs:376"
      (aName { A.nameConcrete = n "renamed" })
  , Case "abstract-qname"
      "abstract QName unqualified; src/Render/Name.hs:34; Agda/Syntax/Abstract/Name.hs:661 | 2.8: Agda/Syntax/Abstract/Name.hs:389 | 2.7: Agda/Syntax/Abstract/Name.hs:382"
      (aq)
  , Case "abstract-qname-renamed"
      "abstract QName canonical spelling in Pretty versus concrete spelling in Render; src/Render/Name.hs:34; Agda/Syntax/Abstract/Name.hs:661 | 2.8: Agda/Syntax/Abstract/Name.hs:389 | 2.7: Agda/Syntax/Abstract/Name.hs:382"
      (A.QName (A.MName []) (aName { A.nameConcrete = n "renamed" }))
  , Case "abstract-qname-qualified"
      "abstract QName module list; src/Render/Name.hs:34; Agda/Syntax/Abstract/Name.hs:661 | 2.8: Agda/Syntax/Abstract/Name.hs:389 | 2.7: Agda/Syntax/Abstract/Name.hs:382"
      (A.QName (A.MName [aName,aName]) aName)
  , Case "int-negative"
      "primitive Int negative; src/Render/Class.hs:62; Agda/Syntax/Common/Pretty.hs:93 | 2.8: Agda/Syntax/Common/Pretty.hs:86 | 2.7: Agda/Syntax/Common/Pretty.hs:84"
      ((-1) :: Int)
  , Case "int32-minimum"
      "primitive Int32 minimum; src/Render/Class.hs:65; Agda/Syntax/Common/Pretty.hs:94 | 2.8: Agda/Syntax/Common/Pretty.hs:87 | 2.7: Agda/Syntax/Common/Pretty.hs:85"
      ((-2147483648) :: Int32)
  , Case "integer-large"
      "primitive Integer large; src/Render/Class.hs:71; Agda/Syntax/Common/Pretty.hs:95 | 2.8: Agda/Syntax/Common/Pretty.hs:88 | 2.7: Agda/Syntax/Common/Pretty.hs:86"
      (123456789012345678901234567890 :: Integer)
  , Case "bool-false"
      "primitive Bool false; src/Render/Class.hs:74; Agda/Syntax/Common/Pretty.hs:92 | 2.8: Agda/Syntax/Common/Pretty.hs:85 | 2.7: Agda/Syntax/Common/Pretty.hs:83"
      (False)
  , Case "bool-true"
      "primitive Bool true; src/Render/Class.hs:74; Agda/Syntax/Common/Pretty.hs:92 | 2.8: Agda/Syntax/Common/Pretty.hs:85 | 2.7: Agda/Syntax/Common/Pretty.hs:83"
      (True)
  , Case "doc-empty"
      "primitive Doc empty; src/Render/Class.hs:80; Agda/Syntax/Common/Pretty.hs:109 | 2.8: Agda/Syntax/Common/Pretty.hs:102 | 2.7: Agda/Syntax/Common/Pretty.hs:99"
      (mempty :: PP.Doc)
  , Case "doc-nonempty"
      "primitive Doc nonempty; src/Render/Class.hs:80; Agda/Syntax/Common/Pretty.hs:109 | 2.8: Agda/Syntax/Common/Pretty.hs:102 | 2.7: Agda/Syntax/Common/Pretty.hs:99"
      (PP.text "a b")
  , Case "cputime-negative"
      "CPUTime millisecond truncation / thousands separators negative; src/Render/Utils.hs:10; Agda/Utils/Time.hs:46 | 2.8: Agda/Utils/Time.hs:47 | 2.7: Agda/Utils/Time.hs:47"
      (CPUTime (-1))
  , Case "cputime-zero"
      "CPUTime millisecond truncation / thousands separators zero; src/Render/Utils.hs:10; Agda/Utils/Time.hs:46 | 2.8: Agda/Utils/Time.hs:47 | 2.7: Agda/Utils/Time.hs:47"
      (CPUTime (0))
  , Case "cputime-under-group"
      "CPUTime millisecond truncation / thousands separators under-group; src/Render/Utils.hs:10; Agda/Utils/Time.hs:46 | 2.8: Agda/Utils/Time.hs:47 | 2.7: Agda/Utils/Time.hs:47"
      (CPUTime (999000000000))
  , Case "cputime-group"
      "CPUTime millisecond truncation / thousands separators group; src/Render/Utils.hs:10; Agda/Utils/Time.hs:46 | 2.8: Agda/Utils/Time.hs:47 | 2.7: Agda/Utils/Time.hs:47"
      (CPUTime (1000000000000))
  , Case "cputime-groups"
      "CPUTime millisecond truncation / thousands separators groups; src/Render/Utils.hs:10; Agda/Utils/Time.hs:46 | 2.8: Agda/Utils/Time.hs:47 | 2.7: Agda/Utils/Time.hs:47"
      (CPUTime (1000000000000000))
  , Case "expr-section-beginning-before"
      "operator merge/qualification boundary beginning-before; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:658 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:752"
      (C.OpApp noRange (C.QName (parts [C.Id "if",C.Hole,C.Id "then"])) amb (ne [na (Placeholder Beginning)]))
  , Case "expr-section-beginning-before-noafter"
      "operator merge/qualification boundary beginning-before-noafter; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:664 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:758"
      (C.OpApp noRange (C.QName (parts [C.Id "prefix",C.Hole])) amb (ne [na (Placeholder Beginning)]))
  , Case "expr-section-qualified-prefix"
      "operator merge/qualification boundary qualified-prefix; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140; Agda/Syntax/Concrete/Pretty.hs:643 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216; Agda/Syntax/Concrete/Pretty.hs:737"
      (C.OpApp noRange (C.Qual (n "M") (C.QName (parts [C.Id "prefix",C.Hole]))) amb (ne [opArg app]))
  , Case "expr-section-hidden-placeholder"
      "operator merge/qualification boundary hidden-placeholder; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622 | 2.8: Agda/Syntax/Concrete/Pretty.hs:140 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216"
      (C.OpApp noRange op amb (ne [arg Hidden (named "a" (Placeholder Beginning)),opArg y]))
  , Case "expr-knownident-aspect"
      "KnownIdent nonempty aspect; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131 | 2.8: Agda/Syntax/Concrete/Pretty.hs:128 | 2.7: Agda/Syntax/Concrete/Pretty.hs:204"
      (C.KnownIdent knownAsp (q "f"))
  , Case "tbind-meta-attributes"
      "anonymous meta domain takes NamedBinding attributes, not typed helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276 | 2.8: Agda/Syntax/Concrete/Pretty.hs:270 | 2.7: Agda/Syntax/Concrete/Pretty.hs:340"
      (C.TBind noRange (L1.singleton (Arg (setLock (IsLock LockOLock) (setPol polNeg defaultArgInfo)) (Named Nothing (binder Nothing ((bn "x") { C.bnameTactic = tac, C.bnameIsFinite = True }))))) meta)
  , Case "decl-record-erased-anonymous"
      "renderErased suppresses quantity on underscore; Agda does not; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:436 | 2.7: Agda/Syntax/Concrete/Pretty.hs:500"
      (C.Record noRange (Erased Q0Inferred) anon [] [] x [])
  , Case "list-declaration-empty"
      "Declaration prettyList is vertical; generic Render list empty; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129; Agda/Syntax/Concrete/Pretty.hs:382 | 2.8: Agda/Syntax/Common/Pretty.hs:115; Agda/Syntax/Concrete/Pretty.hs:373 | 2.7: Agda/Syntax/Common/Pretty.hs:109; Agda/Syntax/Concrete/Pretty.hs:438"
      ([] :: [C.Declaration])
  , Case "list-declaration-one"
      "Declaration prettyList is vertical; generic Render list one; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129; Agda/Syntax/Concrete/Pretty.hs:382 | 2.8: Agda/Syntax/Common/Pretty.hs:115; Agda/Syntax/Concrete/Pretty.hs:373 | 2.7: Agda/Syntax/Common/Pretty.hs:109; Agda/Syntax/Concrete/Pretty.hs:438"
      ([sig] :: [C.Declaration])
  , Case "list-declaration-many"
      "Declaration prettyList is vertical; generic Render list many; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129; Agda/Syntax/Concrete/Pretty.hs:382 | 2.8: Agda/Syntax/Common/Pretty.hs:115; Agda/Syntax/Concrete/Pretty.hs:373 | 2.7: Agda/Syntax/Common/Pretty.hs:109; Agda/Syntax/Concrete/Pretty.hs:438"
      ([sig,sig] :: [C.Declaration])
  ]

#if MIN_VERSION_Agda(2,9,0)
-- | Trees for Agda 2.9 only.
only29 :: [Case]
only29 =
  [ Case "expr-knownop-empty"
      "KnownOpApp with empty highlighting aspects; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.KnownOpApp mempty noRange op amb (ne [opArg x, opArg y]))
  , Case "expr-do-qualified"
      "DoBlock qualified several statements; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.DoBlock kw (Just (q "M")) (L1.fromList [C.DoBind noRange p app [clause],C.DoThen y]))
  , Case "expr-knownident"
      "KnownIdent; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.KnownIdent mempty (q "f"))
  , Case "expr-highlighted-empty"
      "Highlighted empty aspects; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Highlighted mempty app)
  , Case "expr-highlighted"
      "Highlighted nonempty aspects; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Highlighted (asp) app)
  , Case "expr-idiom-empty-qualified"
      "IdiomBrackets empty / qualified; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.IdiomBrackets noRange (Just (q "M")) [])
  , Case "expr-idiom-one-qualified"
      "IdiomBrackets one / qualified; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.IdiomBrackets noRange (Just (q "M")) [app])
  , Case "expr-idiom-many-qualified"
      "IdiomBrackets many / qualified; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.IdiomBrackets noRange (Just (q "M")) [app,x,y])
  , Case "cohesion-sharp"
      "Cohesion sharp; src/Render/Common.hs:129; Agda/Syntax/Common.hs:2146"
      (Sharp)
  , Case "rewriteann-none"
      "constructor none; src/Render/Common.hs:117; Agda/Syntax/Common.hs:2069"
      (IsNotRewrite)
  , Case "rewriteann-rewrite"
      "constructor rewrite; src/Render/Common.hs:117; Agda/Syntax/Common.hs:2069"
      (IsRewrite r1)
  , Case "namedbinding-visible-sharp"
      "withHiding=True; visible; sharp; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-sharp"
      "typed domain visible; sharp; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-rewrite"
      "withHiding=True; visible; rewrite; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (rewriteAnn defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-rewrite"
      "typed domain visible; rewrite; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (rewriteAnn defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-sharp"
      "withHiding=True; hidden; sharp; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-sharp"
      "typed domain hidden; sharp; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-rewrite"
      "withHiding=True; hidden; rewrite; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (rewriteAnn defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-rewrite"
      "typed domain hidden; rewrite; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (rewriteAnn defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-sharp"
      "withHiding=True; instance; sharp; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-sharp"
      "typed domain instance; sharp; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-rewrite"
      "withHiding=True; instance; rewrite; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (rewriteAnn defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-rewrite"
      "typed domain instance; rewrite; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (rewriteAnn defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-sharp"
      "withHiding=True; instance-overlap; sharp; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-sharp"
      "typed domain instance-overlap; sharp; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-rewrite"
      "withHiding=True; instance-overlap; rewrite; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (rewriteAnn defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-rewrite"
      "typed domain instance-overlap; rewrite; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (rewriteAnn defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "expr-smash-same-text-highlight"
      "Pi/smashTel same-text-highlight; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311"
      (C.Pi (L1.fromList [tb x,tb (C.Highlighted mempty x)]) y)
  , Case "decl-fun-modality"
      "FunClause nonempty modality / where clause / absurd RHS; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (funClause (modInfo (modality irrel (Quantity1 Q1Inferred) Sharp polPos)) lhs C.AbsurdRHS (C.AnyWhere noRange [sig]) yesCatchall)
  , Case "decl-typesig-sharp"
      "TypeSig attribute sharp; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setCohesion Sharp defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-rewrite"
      "TypeSig attribute rewrite; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (rewriteAnn defaultArgInfo) tac0 (n "f") app)
  , Case "decl-import-args-empty"
      "Import Right raw arguments empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Import C.DontOpen kw (q "M") (Right []) imp)
  , Case "decl-import-args-one"
      "Import Right raw arguments one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Import C.DontOpen kw (q "M") (Right [x]) imp)
  , Case "decl-import-args-many"
      "Import Right raw arguments many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Import C.DontOpen kw (q "M") (Right [app,y]) imp)
  , Case "pragma-etaequalitypragma"
      "EtaEqualityPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.EtaEqualityPragma noRange )
  , Case "constraint-usable-coh-sharp"
      "UsableAtMod verbalize modality coh-sharp; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setCohesion Sharp defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-coh-sharp"
      "Modality component composition coh-sharp; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setCohesion Sharp defaultModality)
  , Case "list2-minimum"
      "generic List2 minimum; src/Render/Class.hs:93; Agda/Syntax/Common/Pretty.hs:135"
      (L2.List2 x y [])
  , Case "list2-many"
      "generic List2 several; src/Render/Class.hs:93; Agda/Syntax/Common/Pretty.hs:135"
      (L2.List2 x y [app])
  ]
#endif

#if MIN_VERSION_Agda(2,8,0)
-- | Trees for Agda 2.8 and later.
from28 :: [Case]
from28 =
  [ Case "relevance-rel-explicit"
      "Relevance origin/fallback rel-explicit; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910 | 2.8: Agda/Syntax/Common.hs:1734"
      (Relevant (ORelRelevant noRange))
  , Case "relevance-irr-dot"
      "Relevance origin/fallback irr-dot; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910 | 2.8: Agda/Syntax/Common.hs:1735; Agda/Syntax/Common.hs:1059"
      (Irrelevant (OIrrDot noRange))
  , Case "relevance-irr-short"
      "Relevance origin/fallback irr-short; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910 | 2.8: Agda/Syntax/Common.hs:1735; Agda/Syntax/Common.hs:1059"
      irrelevantDot
  , Case "relevance-irr-long"
      "Relevance origin/fallback irr-long; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910 | 2.8: Agda/Syntax/Common.hs:1735; Agda/Syntax/Common.hs:1059"
      (Irrelevant (OIrrIrrelevant noRange))
  , Case "relevance-shape-dots"
      "Relevance origin/fallback shape-dots; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910 | 2.8: Agda/Syntax/Common.hs:1736; Agda/Syntax/Common.hs:1059"
      (ShapeIrrelevant (OShIrrDotDot noRange))
  , Case "relevance-shape-short"
      "Relevance origin/fallback shape-short; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910 | 2.8: Agda/Syntax/Common.hs:1736; Agda/Syntax/Common.hs:1059"
      (ShapeIrrelevant (OShIrrShIrr noRange))
  , Case "relevance-shape-long"
      "Relevance origin/fallback shape-long; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910 | 2.8: Agda/Syntax/Common.hs:1736; Agda/Syntax/Common.hs:1059"
      (ShapeIrrelevant (OShIrrShapeIrrelevant noRange))
  , Case "polarity-unused"
      "ModalPolarity unused; src/Render/Common.hs:140; Agda/Syntax/Common.hs:2344 | 2.8: Agda/Syntax/Common.hs:2072"
      (UnusedPolarity)
  , Case "polarity-modality-unused"
      "PolarityModality projects annotation; origin/lock ignored; src/Render/Common.hs:148; Agda/Syntax/Common.hs:2440 | 2.8: Agda/Syntax/Common.hs:2167"
      (PolarityModality UnusedPolarity Negative UnusedPolarity)
  , Case "polarity-strict-positive"
      "ModalPolarity strict-positive; src/Render/Common.hs:140; Agda/Syntax/Common.hs:2344 | 2.8: Agda/Syntax/Common.hs:2073"
      (StrictlyPositive)
  , Case "polarity-modality-strict-positive"
      "PolarityModality projects annotation; origin/lock ignored; src/Render/Common.hs:148; Agda/Syntax/Common.hs:2440 | 2.8: Agda/Syntax/Common.hs:2167"
      (PolarityModality StrictlyPositive Negative UnusedPolarity)
  , Case "polarity-positive"
      "ModalPolarity positive; src/Render/Common.hs:140; Agda/Syntax/Common.hs:2344 | 2.8: Agda/Syntax/Common.hs:2074"
      (Positive)
  , Case "polarity-modality-positive"
      "PolarityModality projects annotation; origin/lock ignored; src/Render/Common.hs:148; Agda/Syntax/Common.hs:2440 | 2.8: Agda/Syntax/Common.hs:2167"
      (PolarityModality Positive Negative UnusedPolarity)
  , Case "polarity-negative"
      "ModalPolarity negative; src/Render/Common.hs:140; Agda/Syntax/Common.hs:2344 | 2.8: Agda/Syntax/Common.hs:2075"
      (Negative)
  , Case "polarity-modality-negative"
      "PolarityModality projects annotation; origin/lock ignored; src/Render/Common.hs:148; Agda/Syntax/Common.hs:2440 | 2.8: Agda/Syntax/Common.hs:2167"
      (PolarityModality Negative Negative UnusedPolarity)
  , Case "polarity-mixed"
      "ModalPolarity mixed; src/Render/Common.hs:140; Agda/Syntax/Common.hs:2344 | 2.8: Agda/Syntax/Common.hs:2076"
      (MixedPolarity)
  , Case "polarity-modality-mixed"
      "PolarityModality projects annotation; origin/lock ignored; src/Render/Common.hs:148; Agda/Syntax/Common.hs:2440 | 2.8: Agda/Syntax/Common.hs:2167"
      (PolarityModality MixedPolarity Negative UnusedPolarity)
  , Case "originrelevant-inferred"
      "constructor inferred; src/Render/Common.hs:63; Agda/Syntax/Common.hs:1645 | 2.8: Agda/Syntax/Common.hs:1475"
      (ORelInferred)
  , Case "originrelevant-explicit"
      "constructor explicit; src/Render/Common.hs:63; Agda/Syntax/Common.hs:1645 | 2.8: Agda/Syntax/Common.hs:1476"
      (ORelRelevant r1)
  , Case "originirrelevant-inferred"
      "constructor inferred; src/Render/Common.hs:68; Agda/Syntax/Common.hs:1650 | 2.8: Agda/Syntax/Common.hs:1480"
      (OIrrInferred)
  , Case "originirrelevant-dot"
      "constructor dot; src/Render/Common.hs:68; Agda/Syntax/Common.hs:1650 | 2.8: Agda/Syntax/Common.hs:1481"
      (OIrrDot r1)
  , Case "originirrelevant-short"
      "constructor short; src/Render/Common.hs:68; Agda/Syntax/Common.hs:1650 | 2.8: Agda/Syntax/Common.hs:1482"
      (OIrrIrr r1)
  , Case "originirrelevant-long"
      "constructor long; src/Render/Common.hs:68; Agda/Syntax/Common.hs:1650 | 2.8: Agda/Syntax/Common.hs:1483"
      (OIrrIrrelevant r1)
  , Case "originshapeirrelevant-inferred"
      "constructor inferred; src/Render/Common.hs:75; Agda/Syntax/Common.hs:1657 | 2.8: Agda/Syntax/Common.hs:1487"
      (OShIrrInferred)
  , Case "originshapeirrelevant-dots"
      "constructor dots; src/Render/Common.hs:75; Agda/Syntax/Common.hs:1657 | 2.8: Agda/Syntax/Common.hs:1488"
      (OShIrrDotDot r1)
  , Case "originshapeirrelevant-short"
      "constructor short; src/Render/Common.hs:75; Agda/Syntax/Common.hs:1657 | 2.8: Agda/Syntax/Common.hs:1489"
      (OShIrrShIrr r1)
  , Case "originshapeirrelevant-long"
      "constructor long; src/Render/Common.hs:75; Agda/Syntax/Common.hs:1657 | 2.8: Agda/Syntax/Common.hs:1490"
      (OShIrrShapeIrrelevant r1)
  , Case "namedbinding-visible-rel-explicit"
      "withHiding=True; visible; rel-explicit; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-rel-explicit"
      "typed domain visible; rel-explicit; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Common.hs:1728"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-irr-dot"
      "withHiding=True; visible; irr-dot; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-irr-dot"
      "typed domain visible; irr-dot; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Common.hs:1728"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-irr-short"
      "withHiding=True; visible; irr-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance irrelevantDot defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-irr-short"
      "typed domain visible; irr-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance irrelevantDot defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-irr-long"
      "withHiding=True; visible; irr-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-irr-long"
      "typed domain visible; irr-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-shape-dots"
      "withHiding=True; visible; shape-dots; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-shape-dots"
      "typed domain visible; shape-dots; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272; Agda/Syntax/Common.hs:1728"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-shape-short"
      "withHiding=True; visible; shape-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-shape-short"
      "typed domain visible; shape-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-shape-long"
      "withHiding=True; visible; shape-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-shape-long"
      "typed domain visible; shape-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-unused"
      "withHiding=True; visible; unused; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241; Agda/Syntax/Concrete/Pretty.hs:262"
      (NamedBinding True (Arg (setHiding NotHidden (setPol polUnused defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-unused"
      "typed domain visible; unused; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setPol polUnused defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-strict-positive"
      "withHiding=True; visible; strict-positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding NotHidden (setPol polSPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-strict-positive"
      "typed domain visible; strict-positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setPol polSPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-positive"
      "withHiding=True; visible; positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding NotHidden (setPol polPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-positive"
      "typed domain visible; positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setPol polPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-negative"
      "withHiding=True; visible; negative; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding NotHidden (setPol polNeg defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-negative"
      "typed domain visible; negative; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setPol polNeg defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-mixed"
      "withHiding=True; visible; mixed; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding NotHidden (setPol polMixed defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-mixed"
      "typed domain visible; mixed; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setPol polMixed defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-rel-explicit"
      "withHiding=True; hidden; rel-explicit; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-rel-explicit"
      "typed domain hidden; rel-explicit; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-irr-dot"
      "withHiding=True; hidden; irr-dot; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-irr-dot"
      "typed domain hidden; irr-dot; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-irr-short"
      "withHiding=True; hidden; irr-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance irrelevantDot defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-irr-short"
      "typed domain hidden; irr-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance irrelevantDot defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-irr-long"
      "withHiding=True; hidden; irr-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-irr-long"
      "typed domain hidden; irr-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-shape-dots"
      "withHiding=True; hidden; shape-dots; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-shape-dots"
      "typed domain hidden; shape-dots; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-shape-short"
      "withHiding=True; hidden; shape-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-shape-short"
      "typed domain hidden; shape-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-shape-long"
      "withHiding=True; hidden; shape-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-shape-long"
      "typed domain hidden; shape-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-unused"
      "withHiding=True; hidden; unused; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setPol polUnused defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-unused"
      "typed domain hidden; unused; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setPol polUnused defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-strict-positive"
      "withHiding=True; hidden; strict-positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setPol polSPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-strict-positive"
      "typed domain hidden; strict-positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setPol polSPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-positive"
      "withHiding=True; hidden; positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setPol polPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-positive"
      "typed domain hidden; positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setPol polPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-negative"
      "withHiding=True; hidden; negative; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setPol polNeg defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-negative"
      "typed domain hidden; negative; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setPol polNeg defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-mixed"
      "withHiding=True; hidden; mixed; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding Hidden (setPol polMixed defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-mixed"
      "typed domain hidden; mixed; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setPol polMixed defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-rel-explicit"
      "withHiding=True; instance; rel-explicit; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-rel-explicit"
      "typed domain instance; rel-explicit; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-irr-dot"
      "withHiding=True; instance; irr-dot; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-irr-dot"
      "typed domain instance; irr-dot; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-irr-short"
      "withHiding=True; instance; irr-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance irrelevantDot defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-irr-short"
      "typed domain instance; irr-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance irrelevantDot defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-irr-long"
      "withHiding=True; instance; irr-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-irr-long"
      "typed domain instance; irr-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-shape-dots"
      "withHiding=True; instance; shape-dots; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-shape-dots"
      "typed domain instance; shape-dots; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-shape-short"
      "withHiding=True; instance; shape-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-shape-short"
      "typed domain instance; shape-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-shape-long"
      "withHiding=True; instance; shape-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-shape-long"
      "typed domain instance; shape-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-unused"
      "withHiding=True; instance; unused; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setPol polUnused defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-unused"
      "typed domain instance; unused; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setPol polUnused defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-strict-positive"
      "withHiding=True; instance; strict-positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setPol polSPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-strict-positive"
      "typed domain instance; strict-positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setPol polSPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-positive"
      "withHiding=True; instance; positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setPol polPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-positive"
      "typed domain instance; positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setPol polPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-negative"
      "withHiding=True; instance; negative; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setPol polNeg defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-negative"
      "typed domain instance; negative; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setPol polNeg defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-mixed"
      "withHiding=True; instance; mixed; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setPol polMixed defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-mixed"
      "typed domain instance; mixed; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setPol polMixed defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-rel-explicit"
      "withHiding=True; instance-overlap; rel-explicit; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-rel-explicit"
      "typed domain instance-overlap; rel-explicit; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-irr-dot"
      "withHiding=True; instance-overlap; irr-dot; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-irr-dot"
      "typed domain instance-overlap; irr-dot; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-irr-short"
      "withHiding=True; instance-overlap; irr-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance irrelevantDot defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-irr-short"
      "typed domain instance-overlap; irr-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance irrelevantDot defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-irr-long"
      "withHiding=True; instance-overlap; irr-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-irr-long"
      "typed domain instance-overlap; irr-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-shape-dots"
      "withHiding=True; instance-overlap; shape-dots; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-shape-dots"
      "typed domain instance-overlap; shape-dots; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-shape-short"
      "withHiding=True; instance-overlap; shape-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-shape-short"
      "typed domain instance-overlap; shape-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-shape-long"
      "withHiding=True; instance-overlap; shape-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-shape-long"
      "typed domain instance-overlap; shape-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-unused"
      "withHiding=True; instance-overlap; unused; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setPol polUnused defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-unused"
      "typed domain instance-overlap; unused; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setPol polUnused defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-strict-positive"
      "withHiding=True; instance-overlap; strict-positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setPol polSPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-strict-positive"
      "typed domain instance-overlap; strict-positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setPol polSPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-positive"
      "withHiding=True; instance-overlap; positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setPol polPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-positive"
      "typed domain instance-overlap; positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setPol polPos defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-negative"
      "withHiding=True; instance-overlap; negative; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setPol polNeg defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-negative"
      "typed domain instance-overlap; negative; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setPol polNeg defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-mixed"
      "withHiding=True; instance-overlap; mixed; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246 | 2.8: Agda/Syntax/Concrete/Pretty.hs:241"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setPol polMixed defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-mixed"
      "typed domain instance-overlap; mixed; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280 | 2.8: Agda/Syntax/Concrete/Pretty.hs:272"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setPol polMixed defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "binder-insertedbindername-none"
      "binder origin InsertedBinderName; none; src/Render/Concrete.hs:193; Agda/Syntax/Concrete/Pretty.hs:238 | 2.8: Agda/Syntax/Concrete/Pretty.hs:236; Agda/Syntax/Concrete/Pretty.hs:237"
      (C.Binder Nothing InsertedBinderName (bn "x"))
  , Case "binder-insertedbindername-pattern"
      "binder origin InsertedBinderName; pattern; src/Render/Concrete.hs:193; Agda/Syntax/Concrete/Pretty.hs:238 | 2.8: Agda/Syntax/Concrete/Pretty.hs:236; Agda/Syntax/Concrete/Pretty.hs:237"
      (C.Binder (Just (C.AppP p (na p))) InsertedBinderName (bn "x"))
  , Case "decl-typesig-rel-explicit"
      "TypeSig attribute rel-explicit; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-irr-dot"
      "TypeSig attribute irr-dot; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-irr-short"
      "TypeSig attribute irr-short; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setRelevance irrelevantDot defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-irr-long"
      "TypeSig attribute irr-long; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-shape-dots"
      "TypeSig attribute shape-dots; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-shape-short"
      "TypeSig attribute shape-short; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-shape-long"
      "TypeSig attribute shape-long; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-unused"
      "TypeSig attribute unused; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setPol polUnused defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-strict-positive"
      "TypeSig attribute strict-positive; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setPol polSPos defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-positive"
      "TypeSig attribute positive; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setPol polPos defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-negative"
      "TypeSig attribute negative; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setPol polNeg defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-mixed"
      "TypeSig attribute mixed; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381 | 2.8: Agda/Syntax/Concrete/Pretty.hs:375"
      (C.TypeSig (setPol polMixed defaultArgInfo) tac0 (n "f") app)
  , Case "constraint-usable-check-default"
      "UsableAtMod verbalize modality check-default; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2191"
      (UsableAtMod (defaultCheckModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-check-default"
      "Modality component composition check-default; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (defaultCheckModality)
  , Case "constraint-usable-rel-rel-explicit"
      "UsableAtMod verbalize modality rel-rel-explicit; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2161"
      (UsableAtMod (setRelevance (Relevant (ORelRelevant noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-rel-explicit"
      "Modality component composition rel-rel-explicit; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setRelevance (Relevant (ORelRelevant noRange)) defaultModality)
  , Case "constraint-usable-rel-irr-dot"
      "UsableAtMod verbalize modality rel-irr-dot; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2161"
      (UsableAtMod (setRelevance (Irrelevant (OIrrDot noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-irr-dot"
      "Modality component composition rel-irr-dot; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setRelevance (Irrelevant (OIrrDot noRange)) defaultModality)
  , Case "constraint-usable-rel-irr-short"
      "UsableAtMod verbalize modality rel-irr-short; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2161"
      (UsableAtMod (setRelevance irrelevantDot defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-irr-short"
      "Modality component composition rel-irr-short; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setRelevance irrelevantDot defaultModality)
  , Case "constraint-usable-rel-irr-long"
      "UsableAtMod verbalize modality rel-irr-long; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2161"
      (UsableAtMod (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-irr-long"
      "Modality component composition rel-irr-long; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultModality)
  , Case "constraint-usable-rel-shape-dots"
      "UsableAtMod verbalize modality rel-shape-dots; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2161"
      (UsableAtMod (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-shape-dots"
      "Modality component composition rel-shape-dots; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultModality)
  , Case "constraint-usable-rel-shape-short"
      "UsableAtMod verbalize modality rel-shape-short; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2161"
      (UsableAtMod (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-shape-short"
      "Modality component composition rel-shape-short; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultModality)
  , Case "constraint-usable-rel-shape-long"
      "UsableAtMod verbalize modality rel-shape-long; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2161"
      (UsableAtMod (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-shape-long"
      "Modality component composition rel-shape-long; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultModality)
  , Case "constraint-usable-pol-unused"
      "UsableAtMod verbalize modality pol-unused; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2179"
      (UsableAtMod (setPol polUnused defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-pol-unused"
      "Modality component composition pol-unused; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setPol polUnused defaultModality)
  , Case "constraint-usable-pol-strict-positive"
      "UsableAtMod verbalize modality pol-strict-positive; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2179; Agda/TypeChecking/Errors.hs:2194"
      (UsableAtMod (setPol polSPos defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-pol-strict-positive"
      "Modality component composition pol-strict-positive; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setPol polSPos defaultModality)
  , Case "constraint-usable-pol-positive"
      "UsableAtMod verbalize modality pol-positive; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2179; Agda/TypeChecking/Errors.hs:2194"
      (UsableAtMod (setPol polPos defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-pol-positive"
      "Modality component composition pol-positive; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setPol polPos defaultModality)
  , Case "constraint-usable-pol-negative"
      "UsableAtMod verbalize modality pol-negative; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2179; Agda/TypeChecking/Errors.hs:2194"
      (UsableAtMod (setPol polNeg defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-pol-negative"
      "Modality component composition pol-negative; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setPol polNeg defaultModality)
  , Case "constraint-usable-pol-mixed"
      "UsableAtMod verbalize modality pol-mixed; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317 | 2.8: Agda/Interaction/BasicOps.hs:543; Agda/TypeChecking/Errors.hs:2179"
      (UsableAtMod (setPol polMixed defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-pol-mixed"
      "Modality component composition pol-mixed; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784 | 2.8: Agda/Syntax/Common.hs:613"
      (setPol polMixed defaultModality)
  , Case "word32-maximum"
      "primitive Word32 maximum; src/Render/Class.hs:68; Agda/Syntax/Common/Pretty.hs:96 | 2.8: Agda/Syntax/Common/Pretty.hs:89"
      (4294967295 :: Word32)
  ]
#endif

#if !MIN_VERSION_Agda(2,9,0)
-- | Trees for Agda 2.7 and 2.8.
before29 :: [Case]
before29 =
  [ Case "expr-do-many"
      "DoBlock with multiple statements; src/Render/Concrete.hs:140; Agda/Syntax/Concrete/Pretty.hs:175 | 2.7: Agda/Syntax/Concrete/Pretty.hs:251"
      (doBlock (L1.fromList [C.DoBind noRange p app [clause],C.DoThen y]))
  , Case "decl-fun-absurd-where"
      "FunClause absurd RHS with where declarations and catchall; src/Render/Concrete.hs:476; Agda/Syntax/Concrete/Pretty.hs:394 | 2.7: Agda/Syntax/Concrete/Pretty.hs:458"
      (funClause defaultArgInfo lhs C.AbsurdRHS (C.AnyWhere noRange [sig]) yesCatchall)
  , Case "decl-import-none"
      "Import Right raw arguments empty; src/Render/Concrete.hs:610; Agda/Syntax/Concrete/Pretty.hs:479; src/Render/Concrete.hs:613; Agda/Syntax/Concrete/Pretty.hs:482 | 2.7: Agda/Syntax/Concrete/Pretty.hs:543; Agda/Syntax/Concrete/Pretty.hs:546"
      (C.Import noRange (q "M") Nothing C.DontOpen imp)
  , Case "decl-import-as-expr"
      "Import Just alias containing Left Expr; 2.8 AsName can hold an expression; src/Render/Concrete.hs:610; Agda/Syntax/Concrete/Pretty.hs:479; src/Render/Concrete.hs:613; Agda/Syntax/Concrete/Pretty.hs:482; src/Render/Concrete.hs:173; Agda/Syntax/Concrete/Pretty.hs:199 | 2.7: Agda/Syntax/Concrete/Pretty.hs:543; Agda/Syntax/Concrete/Pretty.hs:546; Agda/Syntax/Concrete/Pretty.hs:274"
      (C.Import r1 (q "M") (Just (C.AsName (Left app) r2)) C.DontOpen imp)
  , Case "decl-import-open-none"
      "Import no alias with open shorthand; src/Render/Concrete.hs:610; Agda/Syntax/Concrete/Pretty.hs:479 | 2.7: Agda/Syntax/Concrete/Pretty.hs:543"
      (C.Import noRange (q "M") Nothing doOpen imp)
  , Case "name-space"
      "Name Id contains spaces; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:408"
      (n "a b")
  , Case "name-empty"
      "Name Id is empty (List1 itself remains nonempty); src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:408"
      (n "")
  , Case "qname-space"
      "qualified name contains spaces; src/Render/Name.hs:22; Agda/Syntax/Concrete/Name.hs:416; src/Render/Name.hs:24; Agda/Syntax/Concrete/Name.hs:417"
      (C.Qual (n "module space") (q "name space"))
  , Case "namepart-empty"
      "Id empty spelling; src/Render/Name.hs:13; Agda/Syntax/Concrete/Name.hs:413"
      (C.Id "")
  , Case "namepart-space"
      "Id space spelling; src/Render/Name.hs:13; Agda/Syntax/Concrete/Name.hs:413"
      (C.Id "a b")
  , Case "expr-ident-space"
      "expression child name contains spaces; src/Render/Concrete.hs:76; Agda/Syntax/Concrete/Pretty.hs:127 | 2.7: Agda/Syntax/Concrete/Pretty.hs:203"
      (C.Ident (q "a b"))
  , Case "constraint-checkargs-name-space"
      "argument parenthesization depends on a name containing a space; src/Render/Interaction.hs:88; Agda/Interaction/BasicOps.hs:526; src/Render/Interaction.hs:92; Agda/Interaction/BasicOps.hs:528 | 2.7: Agda/Interaction/BasicOps.hs:544; Agda/Interaction/BasicOps.hs:546"
      (PostponedCheckArgs x [C.Ident (q "a b")] y z :: OutputConstraint C.Expr C.Expr)
  , Case "expr-opapp-space"
      "operator Id contains spaces; src/Render/Concrete.hs:88; Agda/Syntax/Concrete/Pretty.hs:140 | 2.7: Agda/Syntax/Concrete/Pretty.hs:216"
      (C.OpApp noRange (C.QName (parts [C.Hole,C.Id "plus space",C.Hole])) amb (ne [opArg x,opArg y]))
  , Case "outputform-blocker-all-one"
      "singleton all blocker, internal list singleton; src/Render/Interaction.hs:27; Agda/Interaction/BasicOps.hs:493; src/Render/Internal.hs:208; Agda/Syntax/Internal/Blockers.hs:170 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Syntax/Internal/Blockers.hs:170"
      (OutputForm noRange [] (UnblockOnAll (Set.singleton (UnblockOnProblem (ProblemId 1)))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocker-any-many"
      "many any blockers, internal punctuation; src/Render/Interaction.hs:27; Agda/Interaction/BasicOps.hs:493; src/Render/Internal.hs:209; Agda/Syntax/Internal/Blockers.hs:171 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Syntax/Internal/Blockers.hs:171"
      (OutputForm noRange [] (UnblockOnAny (Set.fromList [UnblockOnProblem (ProblemId 1),UnblockOnDef aq])) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocker-nested-empty"
      "nested empty blockers bypass top-level short circuits and reach internal empty lists; src/Render/Interaction.hs:27; Agda/Interaction/BasicOps.hs:493; src/Render/Internal.hs:208; Agda/Syntax/Internal/Blockers.hs:170; src/Render/Internal.hs:209; Agda/Syntax/Internal/Blockers.hs:171 | 2.7: Agda/Interaction/BasicOps.hs:511; Agda/Syntax/Internal/Blockers.hs:170; Agda/Syntax/Internal/Blockers.hs:171"
      (OutputForm noRange [] (UnblockOnAll (Set.fromList [UnblockOnAll Set.empty,UnblockOnAny Set.empty])) oc :: OutputForm C.Expr C.Expr)
  , Case "tbind-tactic-empty"
      "typed helper receives a Just tactic whose expression pretty-prints empty; src/Render/Concrete.hs:295; Agda/Syntax/Concrete/Pretty.hs:272; src/Render/Concrete.hs:281; Agda/Syntax/Concrete/Pretty.hs:78 | 2.7: Agda/Syntax/Concrete/Pretty.hs:342; Agda/Syntax/Concrete/Pretty.hs:111"
      (C.TBind noRange (L1.singleton (na (binder Nothing ((bn "x") { C.bnameTactic = (C.TacticAttribute (Just (Ranged noRange (C.Underscore noRange (Just ""))))) })))) app :: C.TypedBinding)
  , Case "namedbinding-tactic-empty"
      "NamedBinding attribute parenthesis guard sees a Just tactic with empty child; src/Render/Concrete.hs:214; Agda/Syntax/Concrete/Pretty.hs:241; src/Render/Concrete.hs:241; Agda/Syntax/Concrete/Pretty.hs:262; src/Render/Concrete.hs:281; Agda/Syntax/Concrete/Pretty.hs:78 | 2.7: Agda/Syntax/Concrete/Pretty.hs:312; Agda/Syntax/Concrete/Pretty.hs:331; Agda/Syntax/Concrete/Pretty.hs:111"
      (NamedBinding True (na (binder Nothing ((bn "x") { C.bnameTactic = (C.TacticAttribute (Just (Ranged noRange (C.Underscore noRange (Just ""))))) }))))
  , Case "pattern-op-extra-args"
      "operator name parts exhausted with remaining pattern arguments; src/Render/Concrete.hs:801; Agda/Syntax/Concrete/Pretty.hs:610; src/Render/Concrete.hs:862; Agda/Syntax/Concrete/Pretty.hs:649 | 2.7: Agda/Syntax/Concrete/Pretty.hs:704; Agda/Syntax/Concrete/Pretty.hs:743"
      (C.OpAppP noRange (q "f") amb (ne [na p,na (C.ParenP noRange p)]))
  ]
#endif

#if !MIN_VERSION_Agda(2,8,0)
-- | Trees for Agda 2.7 only.
only27 :: [Case]
only27 =
  [ Case "expr-with-empty"
      "WithApp empty list; src/Render/Concrete.hs:99; Agda/Syntax/Concrete/Pretty.hs:219"
      (C.WithApp noRange app [])
  , Case "expr-opapp-empty"
      "operator Id with no holes and zero arguments; src/Render/Concrete.hs:98; Agda/Syntax/Concrete/Pretty.hs:216"
      (C.OpApp noRange (q "f") amb [])
  , Case "expr-knownop-empty-args"
      "KnownOpApp Id with zero arguments; src/Render/Concrete.hs:100; Agda/Syntax/Concrete/Pretty.hs:217"
      (C.KnownOpApp Asp.Function noRange (q "f") amb [])
  , Case "pattern-op-empty"
      "pattern operator Id with zero arguments; src/Render/Concrete.hs:801; Agda/Syntax/Concrete/Pretty.hs:704"
      (C.OpAppP noRange (q "f") amb [])
  , Case "pattern-equal-empty"
      "EqualP empty list; src/Render/Concrete.hs:822; Agda/Syntax/Concrete/Pretty.hs:715"
      (C.EqualP noRange [])
  , Case "lhscore-with-empty"
      "LHSWith empty with-patterns and no trailing arguments; src/Render/Concrete.hs:394; Agda/Syntax/Concrete/Pretty.hs:418"
      (C.LHSWith (C.LHSHead (q "f") []) [] [])
  , Case "lhscore-with-empty-args"
      "LHSWith empty with-patterns and trailing argument; src/Render/Concrete.hs:394; Agda/Syntax/Concrete/Pretty.hs:418"
      (C.LHSWith (C.LHSHead (q "f") []) [] [na p])
  , Case "expr-fun-cohesion-meta"
      "Fun suppresses cohesion when domain renders exactly underscore; src/Render/Concrete.hs:113; Agda/Syntax/Concrete/Pretty.hs:234"
      (C.Fun noRange (Arg (setCohesion Flat defaultArgInfo) meta) y)
  , Case "moduleapp-section-expression"
      "SectionApp arbitrary compound expression payload; src/Render/Concrete.hs:411; Agda/Syntax/Concrete/Pretty.hs:425"
      (C.SectionApp noRange [] (C.Fun noRange (defaultArg x) y))
  , Case "decl-modulemacro-expression"
      "ModuleMacro SectionApp arbitrary compound expression; src/Render/Concrete.hs:595; Agda/Syntax/Concrete/Pretty.hs:534"
      (C.ModuleMacro noRange defaultErased (n "N") (C.SectionApp noRange [] (C.Fun noRange (defaultArg x) y)) C.DontOpen imp)
  ]
#endif
