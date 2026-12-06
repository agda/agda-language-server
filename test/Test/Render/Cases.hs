{-# LANGUAGE CPP #-}
{-# LANGUAGE ExistentialQuantification #-}

-- | Fixed syntax trees, deliberately including printer disagreements.
-- No printer is called here; no parsing, enumeration, or random generation.
module Test.Render.Cases
#if MIN_VERSION_Agda(2,9,0)
  (Case (..), cases)
#endif
where

#if MIN_VERSION_Agda(2,9,0)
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
import Agda.TypeChecking.Monad (IPFace' (..), TCErr (GenericException), NamedMeta (..), Comparison (..), Polarity (..))
import Agda.TypeChecking.Positivity.Occurrence (Occurrence (..))
import qualified Agda.Utils.List1 as L1
import qualified Agda.Utils.List2 as L2
import qualified Agda.Utils.Set1 as Set1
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
clause = C.LamClause [p] (C.RHS x) NoCatchall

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
r1 = intervalToRange (Strict.Just rf) (Interval () (Pn () 1 1 1) (Pn () 3 1 3))
r2 = intervalToRange (Strict.Just rf) (Interval () (Pn () 5 2 1) (Pn () 8 2 4))

kw :: KwRange
kw = kwRange (noRange :: Range)

aName :: A.Name
aName = A.Name (NameId 1 (ModuleNameHash 0)) (n "f") (n "f") noRange noFixity' False

asp :: Asp.Aspects
asp = mempty { Asp.aspect = Just (Asp.Name (Just Asp.Function) True) }

aq :: A.QName
aq = A.QName (A.MName []) aName

amb :: Set1.Set1 A.Name
amb = Set1.singleton aName

opArg :: C.Expr -> NamedArg (MaybePlaceholder (C.OpApp C.Expr))
opArg = na . NoPlaceholder Strict.Nothing . C.Ordinary

oc :: OutputConstraint C.Expr C.Expr
oc = OfType x y

modInfo :: Modality -> ArgInfo
modInfo m = setModality m defaultArgInfo

-- This list is the complete runtime collection. Helpers only abbreviate trees.
cases :: [Case]
cases =
  [ Case "expr-ident"
      "Ident / unqualified name; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (x)
  , Case "expr-lit"
      "Lit forwards Literal; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Lit noRange (LitNat 0))
  , Case "expr-question-none"
      "QuestionMark Nothing and noRange; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.QuestionMark noRange Nothing)
  , Case "expr-question-range"
      "QuestionMark with real range; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.QuestionMark r1 Nothing)
  , Case "expr-question-index"
      "QuestionMark Just index; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.QuestionMark r1 (Just 17))
  , Case "expr-underscore"
      "Underscore Nothing; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (meta)
  , Case "expr-underscore-named"
      "Underscore Just nonempty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Underscore r1 (Just "_A_5"))
  , Case "expr-underscore-empty"
      "Underscore Just empty text; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Underscore noRange (Just ""))
  , Case "expr-app"
      "App one argument / appView terminal; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (app)
  , Case "expr-app-chain"
      "appView flattens nested App; hidden/named and instance boundaries; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.App noRange (C.App noRange app (arg Hidden (named "a" x))) (arg (Instance NoOverlap) (Named Nothing y)))
  , Case "expr-app-raw"
      "appView RawApp converts hidden/instance/ordinary arguments; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.App noRange (C.RawApp noRange (L2.List2 x (C.HiddenArg noRange (named "a" y)) [C.InstanceArg noRange (Named Nothing z), x])) (na z))
  , Case "expr-app-nested"
      "App does not insert parentheses around compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.App noRange (C.Fun noRange (defaultArg x) y) (na app))
  , Case "expr-rawapp-two"
      "RawApp minimum List2; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.RawApp noRange (L2.List2 x y []))
  , Case "expr-rawapp-many"
      "RawApp several; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.RawApp noRange (L2.List2 x app [C.Paren noRange app]))
  , Case "expr-opapp"
      "qualified operator with ordinary arguments; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.OpApp noRange op amb (L1.fromList [opArg x, opArg app]))
  , Case "expr-knownop-empty"
      "KnownOpApp with empty highlighting aspects; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.KnownOpApp mempty noRange op amb (L1.fromList [opArg x, opArg y]))
  , Case "expr-knownop-aspect"
      "KnownOpApp with nonempty highlighting; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.KnownOpApp (asp) noRange op amb (L1.fromList [opArg x, opArg y]))
  , Case "expr-with-one"
      "WithApp one; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.WithApp noRange app (L1.singleton x))
  , Case "expr-with-many"
      "WithApp several, compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.WithApp noRange x (L1.fromList [app,y]))
  , Case "expr-hidden"
      "HiddenArg unnamed; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.HiddenArg noRange (Named Nothing app))
  , Case "expr-hidden-label"
      "HiddenArg labeled; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.HiddenArg noRange (named "a" app))
  , Case "expr-instance"
      "InstanceArg unnamed; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.InstanceArg noRange (Named Nothing app))
  , Case "expr-instance-label"
      "InstanceArg labeled; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.InstanceArg noRange (named "a" app))
  , Case "expr-lam"
      "Lam normal body / singleton binding; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Lam noRange (L1.singleton lb) app)
  , Case "expr-lam-many"
      "Lam several bindings / nested lambda body; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Lam noRange (L1.fromList [lb, C.DomainFull (tb x)]) (C.Lam noRange (L1.singleton lb) x))
  , Case "expr-extended"
      "ExtendedLam one clause / default erasure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.ExtendedLam noRange defaultErased (L1.singleton clause))
  , Case "expr-extended-erased"
      "ExtendedLam erasure printed only by Agda / multiple clauses; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.ExtendedLam noRange (Erased Q0Inferred) (L1.fromList [clause,C.LamClause [] C.AbsurdRHS NoCatchall]))
  , Case "expr-fun"
      "Fun default modality / compound left and nested right; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Fun noRange (defaultArg app) (C.Fun noRange (defaultArg x) y))
  , Case "expr-fun-modality"
      "Fun full modality printed before hidden domain; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Fun noRange (Arg (setHiding Hidden (modInfo (Modality irrelevant (Quantity0 Q0Inferred) Flat (withStandardLock Positive)))) app) y)
  , Case "expr-pi"
      "Pi one typed domain; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Pi (L1.singleton (tb x)) y)
  , Case "expr-let-none"
      "Let one declaration / Nothing body; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Let noRange (L1.singleton sig) Nothing)
  , Case "expr-let-just"
      "Let multiple declarations / Just body; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Let noRange (L1.fromList [sig,sig]) (Just app))
  , Case "expr-paren"
      "Paren explicit compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Paren noRange app)
  , Case "expr-do"
      "DoBlock unqualified one statement; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.DoBlock kw Nothing (L1.singleton (C.DoThen x)))
  , Case "expr-do-qualified"
      "DoBlock qualified several statements; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.DoBlock kw (Just (q "M")) (L1.fromList [C.DoBind noRange p app [clause],C.DoThen y]))
  , Case "expr-as"
      "As punctuation against compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.As noRange (n "a") app)
  , Case "expr-dot"
      "Dot compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Dot kw app)
  , Case "expr-doubledot"
      "DoubleDot compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.DoubleDot kw app)
  , Case "expr-absurd"
      "Absurd; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Absurd noRange)
  , Case "expr-rec-empty"
      "Rec empty braces; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Rec kw noRange [])
  , Case "expr-rec-one"
      "Rec single field / Left assignment; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Rec kw noRange [Left (C.FieldAssignment (n "f") app)])
  , Case "expr-rec-many"
      "Rec several mixed assignments / Right assignment; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Rec kw noRange [Left (C.FieldAssignment (n "f") x),Right (C.ModuleAssignment (q "M") [app,y] imp)])
  , Case "expr-update-empty"
      "RecUpdate empty fields; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.RecUpdate kw noRange app [])
  , Case "expr-update-one"
      "RecUpdate singleton field; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.RecUpdate kw noRange x [C.FieldAssignment (n "f") app])
  , Case "expr-update-many"
      "RecUpdate several fields; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.RecUpdate kw noRange app [C.FieldAssignment (n "f") x,C.FieldAssignment (n "g") y])
  , Case "expr-quote"
      "Quote; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Quote noRange)
  , Case "expr-quoteterm"
      "QuoteTerm; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.QuoteTerm noRange)
  , Case "expr-unquote"
      "Unquote; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Unquote noRange)
  , Case "expr-tactic"
      "Tactic compound child; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Tactic noRange app)
  , Case "expr-dontcare"
      "DontCare explicit parentheses; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.DontCare app)
  , Case "expr-equal"
      "Equal compound children; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Equal noRange app (C.Fun noRange (defaultArg x) y))
  , Case "expr-ellipsis"
      "Ellipsis; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Ellipsis noRange)
  , Case "expr-generalized"
      "Generalized; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Generalized app)
  , Case "expr-knownident"
      "KnownIdent; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.KnownIdent mempty (q "f"))
  , Case "expr-highlighted-empty"
      "Highlighted empty aspects; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Highlighted mempty app)
  , Case "expr-highlighted"
      "Highlighted nonempty aspects; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Highlighted (asp) app)
  , Case "expr-absurdlam-visible"
      "AbsurdLam visible; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.AbsurdLam noRange NotHidden)
  , Case "expr-lam-absurd-visible"
      "Lam special absurd body visible; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Lam noRange (L1.singleton lb) (C.AbsurdLam noRange NotHidden))
  , Case "expr-absurdlam-hidden"
      "AbsurdLam hidden; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.AbsurdLam noRange Hidden)
  , Case "expr-lam-absurd-hidden"
      "Lam special absurd body hidden; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Lam noRange (L1.singleton lb) (C.AbsurdLam noRange Hidden))
  , Case "expr-absurdlam-instance"
      "AbsurdLam instance; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.AbsurdLam noRange (Instance NoOverlap))
  , Case "expr-lam-absurd-instance"
      "Lam special absurd body instance; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.Lam noRange (L1.singleton lb) (C.AbsurdLam noRange (Instance NoOverlap)))
  , Case "expr-idiom-empty-plain"
      "IdiomBrackets empty / plain; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.IdiomBrackets noRange Nothing [])
  , Case "expr-idiom-empty-qualified"
      "IdiomBrackets empty / qualified; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.IdiomBrackets noRange (Just (q "M")) [])
  , Case "expr-idiom-one-plain"
      "IdiomBrackets one / plain; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.IdiomBrackets noRange Nothing [app])
  , Case "expr-idiom-one-qualified"
      "IdiomBrackets one / qualified; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.IdiomBrackets noRange (Just (q "M")) [app])
  , Case "expr-idiom-many-plain"
      "IdiomBrackets many / plain; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.IdiomBrackets noRange Nothing [app,x,y])
  , Case "expr-idiom-many-qualified"
      "IdiomBrackets many / qualified; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.IdiomBrackets noRange (Just (q "M")) [app,x,y])
  , Case "expr-section-beginning"
      "prettyOpApp/prOp/merge beginning; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange op amb (L1.fromList [na (Placeholder Beginning),opArg y]))
  , Case "expr-section-end"
      "prettyOpApp/prOp/merge end; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange op amb (L1.fromList [opArg x,na (Placeholder End)]))
  , Case "expr-section-middle"
      "prettyOpApp/prOp/merge middle; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange op amb (L1.fromList [na (Placeholder Middle),opArg y]))
  , Case "expr-section-both"
      "prettyOpApp/prOp/merge both; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange op amb (L1.fromList [na (Placeholder Beginning),na (Placeholder End)]))
  , Case "expr-section-end-left-empty"
      "prettyOpApp/prOp/merge end-left-empty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange (C.QName (parts [C.Hole])) amb (L1.fromList [na (Placeholder End)]))
  , Case "expr-section-middle-both-empty"
      "prettyOpApp/prOp/merge middle-both-empty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange (C.QName (parts [C.Hole])) amb (L1.fromList [na (Placeholder Middle)]))
  , Case "expr-section-beginning-right-empty"
      "prettyOpApp/prOp/merge beginning-right-empty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange (C.QName (parts [C.Hole])) amb (L1.fromList [na (Placeholder Beginning)]))
  , Case "expr-section-middle-left-nonempty"
      "prettyOpApp/prOp/merge middle-left-nonempty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange (C.QName (parts [C.Id "if",C.Hole,C.Id "then"])) amb (L1.fromList [na (Placeholder Middle)]))
  , Case "expr-section-extra-args"
      "prettyOpApp/prOp/merge extra-args; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange (q "f") amb (L1.fromList [opArg x,opArg app]))
  , Case "expr-section-syntax-lambda"
      "prettyOpApp/prOp/merge syntax-lambda; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange (C.QName (parts [C.Id "bind",C.Hole])) amb (L1.fromList [na (NoPlaceholder Strict.Nothing (C.SyntaxBindingLambda noRange (L1.singleton lb) app))]))
  , Case "expr-section-hidden-hole"
      "prettyOpApp/prOp/merge hidden-hole; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange op amb (L1.fromList [arg Hidden (named "a" (NoPlaceholder Strict.Nothing (C.Ordinary app))),opArg y]))
  , Case "pattern-ident"
      "IdentP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (p)
  , Case "pattern-app"
      "AppP with named hidden compound argument; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.AppP p (arg Hidden (named "a" (C.AppP p (na p)))))
  , Case "pattern-raw-two"
      "RawAppP minimum; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.RawAppP noRange (L2.List2 p p []))
  , Case "pattern-raw-many"
      "RawAppP several; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.RawAppP noRange (L2.List2 p p [p]))
  , Case "pattern-op"
      "OpAppP and ordinary-only renderOpApp; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.OpAppP noRange op amb (L1.fromList [na p,na (C.ParenP noRange p)]))
  , Case "pattern-hidden"
      "HiddenP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.HiddenP noRange (Named Nothing p))
  , Case "pattern-instance"
      "InstanceP labeled; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.InstanceP noRange (named "a" p))
  , Case "pattern-paren"
      "ParenP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.ParenP noRange (C.AppP p (na p)))
  , Case "pattern-wild"
      "WildP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.WildP noRange)
  , Case "pattern-as"
      "AsP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.AsP noRange (n "a") (C.AppP p (na p)))
  , Case "pattern-dot"
      "DotP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.DotP kw noRange C.CouldBeProjectionPattern app)
  , Case "pattern-absurd"
      "AbsurdP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.AbsurdP noRange)
  , Case "pattern-lit"
      "LitP negative literal; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.LitP noRange (LitNat (-1)))
  , Case "pattern-quote"
      "QuoteP; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.QuoteP noRange)
  , Case "pattern-rec-empty"
      "RecP empty; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.RecP kw noRange [])
  , Case "pattern-rec-one"
      "RecP one; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.RecP kw noRange [C.FieldAssignment (n "f") p])
  , Case "pattern-rec-many"
      "RecP several; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.RecP kw noRange [C.FieldAssignment (n "f") p,C.FieldAssignment (n "g") (C.AppP p (na p))])
  , Case "pattern-equal-one"
      "EqualP one equation; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.EqualP noRange (L1.singleton (x,y)))
  , Case "pattern-equal-many"
      "EqualP several compound equations; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.EqualP noRange (L1.fromList [(app,x),(y,app)]))
  , Case "pattern-ellipsis-none"
      "EllipsisP Nothing; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.EllipsisP noRange Nothing)
  , Case "pattern-ellipsis-just"
      "EllipsisP Just ignored expansion; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.EllipsisP noRange (Just p))
  , Case "pattern-with"
      "WithP compound child; src/Render/Concrete.hs:765; Agda/Syntax/Concrete/Pretty.hs:601"
      (C.WithP noRange (C.AppP p (na p)))
  , Case "relevance-rel-inferred"
      "Relevance origin/fallback rel-inferred; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910"
      (Relevant ORelInferred)
  , Case "relevance-rel-explicit"
      "Relevance origin/fallback rel-explicit; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910"
      (Relevant (ORelRelevant noRange))
  , Case "relevance-irr-inferred"
      "Relevance origin/fallback irr-inferred; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910"
      (Irrelevant OIrrInferred)
  , Case "relevance-irr-dot"
      "Relevance origin/fallback irr-dot; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910"
      (Irrelevant (OIrrDot noRange))
  , Case "relevance-irr-short"
      "Relevance origin/fallback irr-short; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910"
      (Irrelevant (OIrrIrr noRange))
  , Case "relevance-irr-long"
      "Relevance origin/fallback irr-long; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910"
      (Irrelevant (OIrrIrrelevant noRange))
  , Case "relevance-shape-inferred"
      "Relevance origin/fallback shape-inferred; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910"
      (ShapeIrrelevant OShIrrInferred)
  , Case "relevance-shape-dots"
      "Relevance origin/fallback shape-dots; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910"
      (ShapeIrrelevant (OShIrrDotDot noRange))
  , Case "relevance-shape-short"
      "Relevance origin/fallback shape-short; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910"
      (ShapeIrrelevant (OShIrrShIrr noRange))
  , Case "relevance-shape-long"
      "Relevance origin/fallback shape-long; src/Render/Common.hs:85; Agda/Syntax/Common.hs:1910"
      (ShapeIrrelevant (OShIrrShapeIrrelevant noRange))
  , Case "quantity-zero-inferred"
      "Quantity origin/fallback zero-inferred; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229"
      (Quantity0 Q0Inferred)
  , Case "quantity-zero"
      "Quantity origin/fallback zero; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229"
      (Quantity0 (Q0 noRange))
  , Case "quantity-erased"
      "Quantity origin/fallback erased; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229"
      (Quantity0 (Q0Erased noRange))
  , Case "quantity-one-inferred"
      "Quantity origin/fallback one-inferred; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229"
      (Quantity1 Q1Inferred)
  , Case "quantity-one"
      "Quantity origin/fallback one; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229"
      (Quantity1 (Q1 noRange))
  , Case "quantity-linear"
      "Quantity origin/fallback linear; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229"
      (Quantity1 (Q1Linear noRange))
  , Case "quantity-omega-inferred"
      "Quantity origin/fallback omega-inferred; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229"
      (Quantityω QωInferred)
  , Case "quantity-omega"
      "Quantity origin/fallback omega; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229"
      (Quantityω (Qω noRange))
  , Case "quantity-plenty"
      "Quantity origin/fallback plenty; src/Render/Common.hs:97; Agda/Syntax/Common.hs:1229"
      (Quantityω (QωPlenty noRange))
  , Case "cohesion-flat"
      "Cohesion flat; src/Render/Common.hs:129; Agda/Syntax/Common.hs:2146"
      (Flat)
  , Case "cohesion-continuous"
      "Cohesion continuous; src/Render/Common.hs:129; Agda/Syntax/Common.hs:2146"
      (Continuous)
  , Case "cohesion-sharp"
      "Cohesion sharp; src/Render/Common.hs:129; Agda/Syntax/Common.hs:2146"
      (Sharp)
  , Case "cohesion-squash"
      "Cohesion squash; src/Render/Common.hs:129; Agda/Syntax/Common.hs:2146"
      (Squash)
  , Case "polarity-unused"
      "ModalPolarity unused; src/Render/Common.hs:140; Agda/Syntax/Common.hs:2344"
      (UnusedPolarity)
  , Case "polarity-modality-unused"
      "PolarityModality projects annotation; origin/lock ignored; src/Render/Common.hs:148; Agda/Syntax/Common.hs:2440"
      (PolarityModality UnusedPolarity Negative UnusedPolarity)
  , Case "polarity-strict-positive"
      "ModalPolarity strict-positive; src/Render/Common.hs:140; Agda/Syntax/Common.hs:2344"
      (StrictlyPositive)
  , Case "polarity-modality-strict-positive"
      "PolarityModality projects annotation; origin/lock ignored; src/Render/Common.hs:148; Agda/Syntax/Common.hs:2440"
      (PolarityModality StrictlyPositive Negative UnusedPolarity)
  , Case "polarity-positive"
      "ModalPolarity positive; src/Render/Common.hs:140; Agda/Syntax/Common.hs:2344"
      (Positive)
  , Case "polarity-modality-positive"
      "PolarityModality projects annotation; origin/lock ignored; src/Render/Common.hs:148; Agda/Syntax/Common.hs:2440"
      (PolarityModality Positive Negative UnusedPolarity)
  , Case "polarity-negative"
      "ModalPolarity negative; src/Render/Common.hs:140; Agda/Syntax/Common.hs:2344"
      (Negative)
  , Case "polarity-modality-negative"
      "PolarityModality projects annotation; origin/lock ignored; src/Render/Common.hs:148; Agda/Syntax/Common.hs:2440"
      (PolarityModality Negative Negative UnusedPolarity)
  , Case "polarity-mixed"
      "ModalPolarity mixed; src/Render/Common.hs:140; Agda/Syntax/Common.hs:2344"
      (MixedPolarity)
  , Case "polarity-modality-mixed"
      "PolarityModality projects annotation; origin/lock ignored; src/Render/Common.hs:148; Agda/Syntax/Common.hs:2440"
      (PolarityModality MixedPolarity Negative UnusedPolarity)
  , Case "originrelevant-inferred"
      "constructor inferred; src/Render/Common.hs:63; Agda/Syntax/Common.hs:1645"
      (ORelInferred)
  , Case "originrelevant-explicit"
      "constructor explicit; src/Render/Common.hs:63; Agda/Syntax/Common.hs:1645"
      (ORelRelevant r1)
  , Case "originirrelevant-inferred"
      "constructor inferred; src/Render/Common.hs:68; Agda/Syntax/Common.hs:1650"
      (OIrrInferred)
  , Case "originirrelevant-dot"
      "constructor dot; src/Render/Common.hs:68; Agda/Syntax/Common.hs:1650"
      (OIrrDot r1)
  , Case "originirrelevant-short"
      "constructor short; src/Render/Common.hs:68; Agda/Syntax/Common.hs:1650"
      (OIrrIrr r1)
  , Case "originirrelevant-long"
      "constructor long; src/Render/Common.hs:68; Agda/Syntax/Common.hs:1650"
      (OIrrIrrelevant r1)
  , Case "originshapeirrelevant-inferred"
      "constructor inferred; src/Render/Common.hs:75; Agda/Syntax/Common.hs:1657"
      (OShIrrInferred)
  , Case "originshapeirrelevant-dots"
      "constructor dots; src/Render/Common.hs:75; Agda/Syntax/Common.hs:1657"
      (OShIrrDotDot r1)
  , Case "originshapeirrelevant-short"
      "constructor short; src/Render/Common.hs:75; Agda/Syntax/Common.hs:1657"
      (OShIrrShIrr r1)
  , Case "originshapeirrelevant-long"
      "constructor long; src/Render/Common.hs:75; Agda/Syntax/Common.hs:1657"
      (OShIrrShapeIrrelevant r1)
  , Case "q0origin-inferred"
      "constructor inferred; src/Render/Common.hs:103; Agda/Syntax/Common.hs:1061"
      (Q0Inferred)
  , Case "q0origin-zero"
      "constructor zero; src/Render/Common.hs:103; Agda/Syntax/Common.hs:1061"
      (Q0 r1)
  , Case "q0origin-erased"
      "constructor erased; src/Render/Common.hs:103; Agda/Syntax/Common.hs:1061"
      (Q0Erased r1)
  , Case "q1origin-inferred"
      "constructor inferred; src/Render/Common.hs:109; Agda/Syntax/Common.hs:1108"
      (Q1Inferred)
  , Case "q1origin-one"
      "constructor one; src/Render/Common.hs:109; Agda/Syntax/Common.hs:1108"
      (Q1 r1)
  , Case "q1origin-linear"
      "constructor linear; src/Render/Common.hs:109; Agda/Syntax/Common.hs:1108"
      (Q1Linear r1)
  , Case "qωorigin-inferred"
      "constructor inferred; src/Render/Common.hs:123; Agda/Syntax/Common.hs:1156"
      (QωInferred)
  , Case "qωorigin-omega"
      "constructor omega; src/Render/Common.hs:123; Agda/Syntax/Common.hs:1156"
      (Qω r1)
  , Case "qωorigin-plenty"
      "constructor plenty; src/Render/Common.hs:123; Agda/Syntax/Common.hs:1156"
      (QωPlenty r1)
  , Case "lock-none"
      "constructor none; src/Render/Common.hs:192; Agda/Syntax/Common.hs:2022"
      (IsNotLock)
  , Case "lock-lock"
      "constructor lock; src/Render/Common.hs:192; Agda/Syntax/Common.hs:2022"
      (IsLock LockOLock)
  , Case "lock-tick"
      "constructor tick; src/Render/Common.hs:192; Agda/Syntax/Common.hs:2022"
      (IsLock LockOTick)
  , Case "rewriteann-none"
      "constructor none; src/Render/Common.hs:117; Agda/Syntax/Common.hs:2069"
      (IsNotRewrite)
  , Case "rewriteann-rewrite"
      "constructor rewrite; src/Render/Common.hs:117; Agda/Syntax/Common.hs:2069"
      (IsRewrite r1)
  , Case "induction-inductive"
      "constructor inductive; src/Render/Common.hs:218; Agda/Syntax/Common.hs:437"
      (Inductive)
  , Case "induction-coinductive"
      "constructor coinductive; src/Render/Common.hs:218; Agda/Syntax/Common.hs:437"
      (CoInductive)
  , Case "overlapmode-defaultoverlap"
      "constructor defaultoverlap; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499"
      (DefaultOverlap)
  , Case "overlapmode-overlappable"
      "constructor overlappable; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499"
      (Overlappable)
  , Case "overlapmode-overlapping"
      "constructor overlapping; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499"
      (Overlapping)
  , Case "overlapmode-overlaps"
      "constructor overlaps; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499"
      (Overlaps)
  , Case "overlapmode-incoherent"
      "constructor incoherent; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499"
      (Incoherent)
  , Case "overlapmode-fieldoverlap"
      "constructor fieldoverlap; src/Render/Common.hs:154; Agda/Syntax/Common.hs:499"
      (FieldOverlap)
  , Case "namedbinding-visible-default"
      "withHiding=True; visible; default; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-default"
      "typed domain visible; default; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-rel-inferred"
      "withHiding=True; visible; rel-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (Relevant ORelInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-rel-inferred"
      "typed domain visible; rel-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (Relevant ORelInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-rel-explicit"
      "withHiding=True; visible; rel-explicit; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-rel-explicit"
      "typed domain visible; rel-explicit; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-irr-inferred"
      "withHiding=True; visible; irr-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (Irrelevant OIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-irr-inferred"
      "typed domain visible; irr-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (Irrelevant OIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-irr-dot"
      "withHiding=True; visible; irr-dot; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-irr-dot"
      "typed domain visible; irr-dot; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-irr-short"
      "withHiding=True; visible; irr-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (Irrelevant (OIrrIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-irr-short"
      "typed domain visible; irr-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (Irrelevant (OIrrIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-irr-long"
      "withHiding=True; visible; irr-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-irr-long"
      "typed domain visible; irr-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-shape-inferred"
      "withHiding=True; visible; shape-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant OShIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-shape-inferred"
      "typed domain visible; shape-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant OShIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-shape-dots"
      "withHiding=True; visible; shape-dots; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-shape-dots"
      "typed domain visible; shape-dots; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-shape-short"
      "withHiding=True; visible; shape-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-shape-short"
      "typed domain visible; shape-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-shape-long"
      "withHiding=True; visible; shape-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-shape-long"
      "typed domain visible; shape-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-zero-inferred"
      "withHiding=True; visible; zero-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-zero-inferred"
      "typed domain visible; zero-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-zero"
      "withHiding=True; visible; zero; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-zero"
      "typed domain visible; zero; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-erased"
      "withHiding=True; visible; erased; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-erased"
      "typed domain visible; erased; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-one-inferred"
      "withHiding=True; visible; one-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-one-inferred"
      "typed domain visible; one-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-one"
      "withHiding=True; visible; one; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-one"
      "typed domain visible; one; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-linear"
      "withHiding=True; visible; linear; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-linear"
      "typed domain visible; linear; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-omega-inferred"
      "withHiding=True; visible; omega-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-omega-inferred"
      "typed domain visible; omega-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-omega"
      "withHiding=True; visible; omega; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-omega"
      "typed domain visible; omega; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-plenty"
      "withHiding=True; visible; plenty; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-plenty"
      "typed domain visible; plenty; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-flat"
      "withHiding=True; visible; flat; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-flat"
      "typed domain visible; flat; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-continuous"
      "withHiding=True; visible; continuous; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-continuous"
      "typed domain visible; continuous; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-sharp"
      "withHiding=True; visible; sharp; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-sharp"
      "typed domain visible; sharp; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-squash"
      "withHiding=True; visible; squash; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-squash"
      "typed domain visible; squash; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-unused"
      "withHiding=True; visible; unused; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setModalPolarity (withStandardLock UnusedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-unused"
      "typed domain visible; unused; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setModalPolarity (withStandardLock UnusedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-strict-positive"
      "withHiding=True; visible; strict-positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setModalPolarity (withStandardLock StrictlyPositive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-strict-positive"
      "typed domain visible; strict-positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setModalPolarity (withStandardLock StrictlyPositive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-positive"
      "withHiding=True; visible; positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setModalPolarity (withStandardLock Positive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-positive"
      "typed domain visible; positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setModalPolarity (withStandardLock Positive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-negative"
      "withHiding=True; visible; negative; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setModalPolarity (withStandardLock Negative) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-negative"
      "typed domain visible; negative; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setModalPolarity (withStandardLock Negative) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-mixed"
      "withHiding=True; visible; mixed; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setModalPolarity (withStandardLock MixedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-mixed"
      "typed domain visible; mixed; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setModalPolarity (withStandardLock MixedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-lock"
      "withHiding=True; visible; lock; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-lock"
      "typed domain visible; lock; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-tick"
      "withHiding=True; visible; tick; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-tick"
      "typed domain visible; tick; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-visible-rewrite"
      "withHiding=True; visible; rewrite; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding NotHidden (setRewriteAnn (IsRewrite noRange) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-visible-rewrite"
      "typed domain visible; rewrite; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRewriteAnn (IsRewrite noRange) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-default"
      "withHiding=True; hidden; default; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-default"
      "typed domain hidden; default; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-rel-inferred"
      "withHiding=True; hidden; rel-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (Relevant ORelInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-rel-inferred"
      "typed domain hidden; rel-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (Relevant ORelInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-rel-explicit"
      "withHiding=True; hidden; rel-explicit; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-rel-explicit"
      "typed domain hidden; rel-explicit; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-irr-inferred"
      "withHiding=True; hidden; irr-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (Irrelevant OIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-irr-inferred"
      "typed domain hidden; irr-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (Irrelevant OIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-irr-dot"
      "withHiding=True; hidden; irr-dot; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-irr-dot"
      "typed domain hidden; irr-dot; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-irr-short"
      "withHiding=True; hidden; irr-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (Irrelevant (OIrrIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-irr-short"
      "typed domain hidden; irr-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (Irrelevant (OIrrIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-irr-long"
      "withHiding=True; hidden; irr-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-irr-long"
      "typed domain hidden; irr-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-shape-inferred"
      "withHiding=True; hidden; shape-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant OShIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-shape-inferred"
      "typed domain hidden; shape-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant OShIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-shape-dots"
      "withHiding=True; hidden; shape-dots; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-shape-dots"
      "typed domain hidden; shape-dots; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-shape-short"
      "withHiding=True; hidden; shape-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-shape-short"
      "typed domain hidden; shape-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-shape-long"
      "withHiding=True; hidden; shape-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-shape-long"
      "typed domain hidden; shape-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-zero-inferred"
      "withHiding=True; hidden; zero-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-zero-inferred"
      "typed domain hidden; zero-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-zero"
      "withHiding=True; hidden; zero; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-zero"
      "typed domain hidden; zero; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-erased"
      "withHiding=True; hidden; erased; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-erased"
      "typed domain hidden; erased; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-one-inferred"
      "withHiding=True; hidden; one-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-one-inferred"
      "typed domain hidden; one-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-one"
      "withHiding=True; hidden; one; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-one"
      "typed domain hidden; one; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-linear"
      "withHiding=True; hidden; linear; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-linear"
      "typed domain hidden; linear; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-omega-inferred"
      "withHiding=True; hidden; omega-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-omega-inferred"
      "typed domain hidden; omega-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-omega"
      "withHiding=True; hidden; omega; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-omega"
      "typed domain hidden; omega; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-plenty"
      "withHiding=True; hidden; plenty; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-plenty"
      "typed domain hidden; plenty; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-flat"
      "withHiding=True; hidden; flat; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-flat"
      "typed domain hidden; flat; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-continuous"
      "withHiding=True; hidden; continuous; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-continuous"
      "typed domain hidden; continuous; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-sharp"
      "withHiding=True; hidden; sharp; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-sharp"
      "typed domain hidden; sharp; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-squash"
      "withHiding=True; hidden; squash; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-squash"
      "typed domain hidden; squash; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-unused"
      "withHiding=True; hidden; unused; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setModalPolarity (withStandardLock UnusedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-unused"
      "typed domain hidden; unused; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setModalPolarity (withStandardLock UnusedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-strict-positive"
      "withHiding=True; hidden; strict-positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setModalPolarity (withStandardLock StrictlyPositive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-strict-positive"
      "typed domain hidden; strict-positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setModalPolarity (withStandardLock StrictlyPositive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-positive"
      "withHiding=True; hidden; positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setModalPolarity (withStandardLock Positive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-positive"
      "typed domain hidden; positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setModalPolarity (withStandardLock Positive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-negative"
      "withHiding=True; hidden; negative; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setModalPolarity (withStandardLock Negative) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-negative"
      "typed domain hidden; negative; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setModalPolarity (withStandardLock Negative) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-mixed"
      "withHiding=True; hidden; mixed; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setModalPolarity (withStandardLock MixedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-mixed"
      "typed domain hidden; mixed; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setModalPolarity (withStandardLock MixedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-lock"
      "withHiding=True; hidden; lock; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-lock"
      "typed domain hidden; lock; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-tick"
      "withHiding=True; hidden; tick; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-tick"
      "typed domain hidden; tick; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-hidden-rewrite"
      "withHiding=True; hidden; rewrite; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding Hidden (setRewriteAnn (IsRewrite noRange) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-hidden-rewrite"
      "typed domain hidden; rewrite; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRewriteAnn (IsRewrite noRange) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-default"
      "withHiding=True; instance; default; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-default"
      "typed domain instance; default; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-rel-inferred"
      "withHiding=True; instance; rel-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (Relevant ORelInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-rel-inferred"
      "typed domain instance; rel-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (Relevant ORelInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-rel-explicit"
      "withHiding=True; instance; rel-explicit; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-rel-explicit"
      "typed domain instance; rel-explicit; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-irr-inferred"
      "withHiding=True; instance; irr-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant OIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-irr-inferred"
      "typed domain instance; irr-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant OIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-irr-dot"
      "withHiding=True; instance; irr-dot; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-irr-dot"
      "typed domain instance; irr-dot; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-irr-short"
      "withHiding=True; instance; irr-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant (OIrrIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-irr-short"
      "typed domain instance; irr-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant (OIrrIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-irr-long"
      "withHiding=True; instance; irr-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-irr-long"
      "typed domain instance; irr-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-shape-inferred"
      "withHiding=True; instance; shape-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant OShIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-shape-inferred"
      "typed domain instance; shape-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant OShIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-shape-dots"
      "withHiding=True; instance; shape-dots; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-shape-dots"
      "typed domain instance; shape-dots; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-shape-short"
      "withHiding=True; instance; shape-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-shape-short"
      "typed domain instance; shape-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-shape-long"
      "withHiding=True; instance; shape-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-shape-long"
      "typed domain instance; shape-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-zero-inferred"
      "withHiding=True; instance; zero-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-zero-inferred"
      "typed domain instance; zero-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-zero"
      "withHiding=True; instance; zero; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-zero"
      "typed domain instance; zero; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-erased"
      "withHiding=True; instance; erased; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-erased"
      "typed domain instance; erased; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-one-inferred"
      "withHiding=True; instance; one-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-one-inferred"
      "typed domain instance; one-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-one"
      "withHiding=True; instance; one; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-one"
      "typed domain instance; one; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-linear"
      "withHiding=True; instance; linear; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-linear"
      "typed domain instance; linear; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-omega-inferred"
      "withHiding=True; instance; omega-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-omega-inferred"
      "typed domain instance; omega-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-omega"
      "withHiding=True; instance; omega; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-omega"
      "typed domain instance; omega; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-plenty"
      "withHiding=True; instance; plenty; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-plenty"
      "typed domain instance; plenty; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-flat"
      "withHiding=True; instance; flat; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-flat"
      "typed domain instance; flat; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-continuous"
      "withHiding=True; instance; continuous; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-continuous"
      "typed domain instance; continuous; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-sharp"
      "withHiding=True; instance; sharp; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-sharp"
      "typed domain instance; sharp; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-squash"
      "withHiding=True; instance; squash; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-squash"
      "typed domain instance; squash; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-unused"
      "withHiding=True; instance; unused; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setModalPolarity (withStandardLock UnusedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-unused"
      "typed domain instance; unused; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setModalPolarity (withStandardLock UnusedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-strict-positive"
      "withHiding=True; instance; strict-positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setModalPolarity (withStandardLock StrictlyPositive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-strict-positive"
      "typed domain instance; strict-positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setModalPolarity (withStandardLock StrictlyPositive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-positive"
      "withHiding=True; instance; positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setModalPolarity (withStandardLock Positive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-positive"
      "typed domain instance; positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setModalPolarity (withStandardLock Positive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-negative"
      "withHiding=True; instance; negative; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setModalPolarity (withStandardLock Negative) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-negative"
      "typed domain instance; negative; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setModalPolarity (withStandardLock Negative) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-mixed"
      "withHiding=True; instance; mixed; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setModalPolarity (withStandardLock MixedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-mixed"
      "typed domain instance; mixed; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setModalPolarity (withStandardLock MixedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-lock"
      "withHiding=True; instance; lock; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-lock"
      "typed domain instance; lock; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-tick"
      "withHiding=True; instance; tick; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-tick"
      "typed domain instance; tick; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-rewrite"
      "withHiding=True; instance; rewrite; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance NoOverlap) (setRewriteAnn (IsRewrite noRange) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-rewrite"
      "typed domain instance; rewrite; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRewriteAnn (IsRewrite noRange) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-default"
      "withHiding=True; instance-overlap; default; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-default"
      "typed domain instance-overlap; default; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-rel-inferred"
      "withHiding=True; instance-overlap; rel-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (Relevant ORelInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-rel-inferred"
      "typed domain instance-overlap; rel-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (Relevant ORelInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-rel-explicit"
      "withHiding=True; instance-overlap; rel-explicit; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-rel-explicit"
      "typed domain instance-overlap; rel-explicit; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-irr-inferred"
      "withHiding=True; instance-overlap; irr-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant OIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-irr-inferred"
      "typed domain instance-overlap; irr-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant OIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-irr-dot"
      "withHiding=True; instance-overlap; irr-dot; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-irr-dot"
      "typed domain instance-overlap; irr-dot; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-irr-short"
      "withHiding=True; instance-overlap; irr-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant (OIrrIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-irr-short"
      "typed domain instance-overlap; irr-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant (OIrrIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-irr-long"
      "withHiding=True; instance-overlap; irr-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-irr-long"
      "typed domain instance-overlap; irr-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-shape-inferred"
      "withHiding=True; instance-overlap; shape-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant OShIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-shape-inferred"
      "typed domain instance-overlap; shape-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant OShIrrInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-shape-dots"
      "withHiding=True; instance-overlap; shape-dots; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-shape-dots"
      "typed domain instance-overlap; shape-dots; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-shape-short"
      "withHiding=True; instance-overlap; shape-short; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-shape-short"
      "typed domain instance-overlap; shape-short; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-shape-long"
      "withHiding=True; instance-overlap; shape-long; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-shape-long"
      "typed domain instance-overlap; shape-long; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-zero-inferred"
      "withHiding=True; instance-overlap; zero-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-zero-inferred"
      "typed domain instance-overlap; zero-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-zero"
      "withHiding=True; instance-overlap; zero; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-zero"
      "typed domain instance-overlap; zero; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-erased"
      "withHiding=True; instance-overlap; erased; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-erased"
      "typed domain instance-overlap; erased; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-one-inferred"
      "withHiding=True; instance-overlap; one-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-one-inferred"
      "typed domain instance-overlap; one-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 Q1Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-one"
      "withHiding=True; instance-overlap; one; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-one"
      "typed domain instance-overlap; one; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-linear"
      "withHiding=True; instance-overlap; linear; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-linear"
      "typed domain instance-overlap; linear; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-omega-inferred"
      "withHiding=True; instance-overlap; omega-inferred; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-omega-inferred"
      "typed domain instance-overlap; omega-inferred; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω QωInferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-omega"
      "withHiding=True; instance-overlap; omega; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-omega"
      "typed domain instance-overlap; omega; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω (Qω noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-plenty"
      "withHiding=True; instance-overlap; plenty; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-plenty"
      "typed domain instance-overlap; plenty; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-flat"
      "withHiding=True; instance-overlap; flat; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-flat"
      "typed domain instance-overlap; flat; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setCohesion Flat defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-continuous"
      "withHiding=True; instance-overlap; continuous; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-continuous"
      "typed domain instance-overlap; continuous; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setCohesion Continuous defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-sharp"
      "withHiding=True; instance-overlap; sharp; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-sharp"
      "typed domain instance-overlap; sharp; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setCohesion Sharp defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-squash"
      "withHiding=True; instance-overlap; squash; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-squash"
      "typed domain instance-overlap; squash; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setCohesion Squash defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-unused"
      "withHiding=True; instance-overlap; unused; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setModalPolarity (withStandardLock UnusedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-unused"
      "typed domain instance-overlap; unused; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setModalPolarity (withStandardLock UnusedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-strict-positive"
      "withHiding=True; instance-overlap; strict-positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setModalPolarity (withStandardLock StrictlyPositive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-strict-positive"
      "typed domain instance-overlap; strict-positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setModalPolarity (withStandardLock StrictlyPositive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-positive"
      "withHiding=True; instance-overlap; positive; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setModalPolarity (withStandardLock Positive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-positive"
      "typed domain instance-overlap; positive; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setModalPolarity (withStandardLock Positive) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-negative"
      "withHiding=True; instance-overlap; negative; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setModalPolarity (withStandardLock Negative) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-negative"
      "typed domain instance-overlap; negative; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setModalPolarity (withStandardLock Negative) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-mixed"
      "withHiding=True; instance-overlap; mixed; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setModalPolarity (withStandardLock MixedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-mixed"
      "typed domain instance-overlap; mixed; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setModalPolarity (withStandardLock MixedPolarity) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-lock"
      "withHiding=True; instance-overlap; lock; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-lock"
      "typed domain instance-overlap; lock; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setLock (IsLock LockOLock) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-tick"
      "withHiding=True; instance-overlap; tick; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-tick"
      "typed domain instance-overlap; tick; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setLock (IsLock LockOTick) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-instance-overlap-rewrite"
      "withHiding=True; instance-overlap; rewrite; relevance-dot spacing / attribute parens; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setHiding (Instance YesOverlap) (setRewriteAnn (IsRewrite noRange) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x")))))
  , Case "tbind-instance-overlap-rewrite"
      "typed domain instance-overlap; rewrite; Agda lock/polarity/finite helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276; Agda/Syntax/Concrete/Pretty.hs:280"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRewriteAnn (IsRewrite noRange) defaultArgInfo)) (Named Nothing (C.mkBinder_ (n "x"))))) x :: C.TypedBinding)
  , Case "namedbinding-no-hiding"
      "withHiding=False suppresses all attributes, retains label; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding False (arg Hidden (named "label" (C.mkBinder_ (n "x")))))
  , Case "namedbinding-label-same"
      "isLabeled hidden label equals binder name; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (arg Hidden (named "x" (C.mkBinder_ (n "x")))))
  , Case "namedbinding-label-different"
      "isLabeled hidden label differs; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (arg Hidden (named "a" (C.mkBinder_ (n "x")))))
  , Case "namedbinding-label-visible"
      "isLabeled visible ignores differing label; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (arg NotHidden (named "a" (C.mkBinder_ (n "x")))))
  , Case "namedbinding-instance-label"
      "isLabeled instance label differs; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (arg (Instance NoOverlap) (named "a" (C.mkBinder_ (n "x")))))
  , Case "namedbinding-tactic"
      "tactic alone triggers visible parentheses; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (na (C.Binder Nothing UserBinderName ((bn "x") { C.bnameTactic = tac }))))
  , Case "namedbinding-all"
      "composed attribute order and explicit relevance spacing; src/Render/Concrete.hs:211; Agda/Syntax/Concrete/Pretty.hs:246"
      (NamedBinding True (Arg (setRewriteAnn (IsRewrite noRange) (setLock (IsLock LockOTick) (modInfo (Modality (Irrelevant (OIrrIrr noRange)) (Quantity0 Q0Inferred) Flat (withStandardLock Positive))))) (Named Nothing (C.Binder (Just p) UserBinderName ((bn "x") { C.bnameTactic = tac, C.bnameIsFinite = True })))))
  , Case "tbind-meta"
      "TBind anonymous underscore takes domain-free branch; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (tb meta :: C.TypedBinding)
  , Case "tbind-named-meta"
      "named underscore takes typed branch; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (tb (C.Underscore noRange (Just "_A")) :: C.TypedBinding)
  , Case "tbind-many-meta"
      "meta branch applies NamedBinding to each binder; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.fromList [b "x",arg Hidden (named "a" (C.mkBinder_ (n "y")))]) meta :: C.TypedBinding)
  , Case "tbind-group-same"
      "groupBinds merges consecutive equal ArgInfo; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.fromList [b "x",b "y",b "z"]) x :: C.TypedBinding)
  , Case "tbind-group-different"
      "groupBinds splits differing ArgInfo and continues; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.fromList [b "x",setHiding Hidden (b "y"),b "z"]) x :: C.TypedBinding)
  , Case "tbind-group-label-first"
      "groupBinds labeled head singleton; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.fromList [arg Hidden (named "a" (C.mkBinder_ (n "x"))),setHiding Hidden (b "y")]) x :: C.TypedBinding)
  , Case "tbind-group-label-later"
      "groupBinds span stops at labeled later binder; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.fromList [setHiding Hidden (b "x"),arg Hidden (named "a" (C.mkBinder_ (n "y"))),setHiding Hidden (b "z")]) x :: C.TypedBinding)
  , Case "tbind-group-same-label"
      "equal hidden label is not labeled and can group; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.fromList [arg Hidden (named "x" (C.mkBinder_ (n "x"))),setHiding Hidden (b "y")]) x :: C.TypedBinding)
  , Case "tbind-finite"
      "Agda prettyFiniteness True; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.singleton (na (C.Binder Nothing UserBinderName ((bn "x") { C.bnameIsFinite = True })))) x :: C.TypedBinding)
  , Case "tbind-tactic"
      "typed binder tactic attribute; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.singleton (na (C.Binder Nothing UserBinderName ((bn "x") { C.bnameTactic = tac })))) app :: C.TypedBinding)
  , Case "tbind-underscore-attributes"
      "quantity/cohesion helpers applied to underscore name plus colon; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.singleton (Arg (setCohesion Flat (setQuantity (Quantity0 Q0Inferred) defaultArgInfo)) (Named Nothing (C.mkBinder_ anon)))) x :: C.TypedBinding)
  , Case "tbind-tlet-one"
      "TLet singleton; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TLet noRange (L1.singleton sig) :: C.TypedBinding)
  , Case "tbind-tlet-many"
      "TLet several; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TLet noRange (L1.fromList [sig,sig]) :: C.TypedBinding)
  , Case "tbind-visible-finite"
      "visible finiteness with tactic, lock, polarity, rewrite; attribute order; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.singleton (Arg (setHiding NotHidden (setRewriteAnn (IsRewrite noRange) (setLock (IsLock LockOLock) (setModalPolarity (withStandardLock Negative) defaultArgInfo)))) (Named Nothing (C.Binder Nothing UserBinderName ((bn "x") { C.bnameIsFinite = True, C.bnameTactic = tac }))))) app :: C.TypedBinding)
  , Case "tbind-hidden-finite"
      "hidden finiteness with tactic, lock, polarity, rewrite; attribute order; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.singleton (Arg (setHiding Hidden (setRewriteAnn (IsRewrite noRange) (setLock (IsLock LockOLock) (setModalPolarity (withStandardLock Negative) defaultArgInfo)))) (Named Nothing (C.Binder Nothing UserBinderName ((bn "x") { C.bnameIsFinite = True, C.bnameTactic = tac }))))) app :: C.TypedBinding)
  , Case "tbind-instance-finite"
      "instance finiteness with tactic, lock, polarity, rewrite; attribute order; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance NoOverlap) (setRewriteAnn (IsRewrite noRange) (setLock (IsLock LockOLock) (setModalPolarity (withStandardLock Negative) defaultArgInfo)))) (Named Nothing (C.Binder Nothing UserBinderName ((bn "x") { C.bnameIsFinite = True, C.bnameTactic = tac }))))) app :: C.TypedBinding)
  , Case "tbind-instance-overlap-finite"
      "instance-overlap finiteness with tactic, lock, polarity, rewrite; attribute order; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.singleton (Arg (setHiding (Instance YesOverlap) (setRewriteAnn (IsRewrite noRange) (setLock (IsLock LockOLock) (setModalPolarity (withStandardLock Negative) defaultArgInfo)))) (Named Nothing (C.Binder Nothing UserBinderName ((bn "x") { C.bnameIsFinite = True, C.bnameTactic = tac }))))) app :: C.TypedBinding)
  , Case "binder-userbindername-none"
      "binder origin UserBinderName; none; src/Render/Concrete.hs:193; Agda/Syntax/Concrete/Pretty.hs:238"
      (C.Binder Nothing UserBinderName (bn "x"))
  , Case "binder-userbindername-pattern"
      "binder origin UserBinderName; pattern; src/Render/Concrete.hs:193; Agda/Syntax/Concrete/Pretty.hs:238"
      (C.Binder (Just (C.AppP p (na p))) UserBinderName (bn "x"))
  , Case "binder-insertedbindername-none"
      "binder origin InsertedBinderName; none; src/Render/Concrete.hs:193; Agda/Syntax/Concrete/Pretty.hs:238"
      (C.Binder Nothing InsertedBinderName (bn "x"))
  , Case "binder-insertedbindername-pattern"
      "binder origin InsertedBinderName; pattern; src/Render/Concrete.hs:193; Agda/Syntax/Concrete/Pretty.hs:238"
      (C.Binder (Just (C.AppP p (na p))) InsertedBinderName (bn "x"))
  , Case "boundname"
      "BName ignores fixity/tactic/finiteness; src/Render/Concrete.hs:190; Agda/Syntax/Concrete/Pretty.hs:224"
      (C.BName (n "x") (Fixity' fx [] r1) tac True)
  , Case "lambinding-free"
      "DomainFree; src/Render/Concrete.hs:278; Agda/Syntax/Concrete/Pretty.hs:272"
      (lb)
  , Case "lambinding-full"
      "DomainFull; src/Render/Concrete.hs:278; Agda/Syntax/Concrete/Pretty.hs:272"
      (C.DomainFull (tb x))
  , Case "tactic-none"
      "Nothing -> empty; src/Render/Concrete.hs:33; Agda/Syntax/Concrete/Pretty.hs:85"
      (tac0)
  , Case "tactic-just"
      "Just nonempty -> @(tactic ...); src/Render/Concrete.hs:33; Agda/Syntax/Concrete/Pretty.hs:85"
      (tac)
  , Case "tactic-just-empty"
      "Just expression printing empty -> empty; src/Render/Concrete.hs:33; Agda/Syntax/Concrete/Pretty.hs:85"
      (C.TacticAttribute (Just (Ranged noRange (C.Underscore noRange (Just "")))))
  , Case "tel-empty"
      "no binders; no forall; src/Render/Concrete.hs:312; Agda/Syntax/Concrete/Pretty.hs:303"
      (Tel [])
  , Case "tel-one"
      "one typed binder; no forall; src/Render/Concrete.hs:312; Agda/Syntax/Concrete/Pretty.hs:303"
      (Tel [tb x])
  , Case "tel-many"
      "several including TLet; no forall; src/Render/Concrete.hs:312; Agda/Syntax/Concrete/Pretty.hs:303"
      (Tel [tb x,C.TLet noRange (L1.singleton sig),tb y])
  , Case "tel-meta"
      "anonymous meta adds forall; src/Render/Concrete.hs:312; Agda/Syntax/Concrete/Pretty.hs:303"
      (Tel [tb meta])
  , Case "tel-mixed"
      "any isMeta checks later binders, keeps typed and let bindings; src/Render/Concrete.hs:312; Agda/Syntax/Concrete/Pretty.hs:303"
      (Tel [tb x,C.TLet noRange (L1.singleton sig),tb meta])
  , Case "expr-smash-equal"
      "Pi/smashTel equal; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311"
      (C.Pi (L1.fromList [tb x,tb x,tb x]) y)
  , Case "expr-smash-different"
      "Pi/smashTel different; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311"
      (C.Pi (L1.fromList [tb x,tb y]) y)
  , Case "expr-smash-range-different"
      "Pi/smashTel range-different; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311"
      (C.Pi (L1.fromList [tb (C.Ident (C.QName (setRange r1 (n "A")))),tb (C.Ident (C.QName (setRange r2 (n "A"))))]) y)
  , Case "expr-smash-range-none-real"
      "Pi/smashTel range-none-real; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311"
      (C.Pi (L1.fromList [tb (C.Ident (q "A")),tb (C.Ident (C.QName (setRange r1 (n "A"))))]) y)
  , Case "expr-smash-same-text-structure"
      "Pi/smashTel same-text-structure; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311"
      (C.Pi (L1.fromList [tb x,tb (C.Generalized x)]) y)
  , Case "expr-smash-same-text-highlight"
      "Pi/smashTel same-text-highlight; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311"
      (C.Pi (L1.fromList [tb x,tb (C.Highlighted mempty x)]) y)
  , Case "expr-smash-intervening-let"
      "Pi/smashTel intervening-let; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311"
      (C.Pi (L1.fromList [tb x,C.TLet noRange (L1.singleton sig),tb x]) y)
  , Case "expr-smash-meta-merge"
      "Pi/smashTel meta-merge; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311"
      (C.Pi (L1.fromList [tb meta,tb meta]) y)
  , Case "expr-smash-meta-range"
      "Pi/smashTel meta-range; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311"
      (C.Pi (L1.fromList [tb meta,tb (C.Underscore r1 Nothing)]) y)
  , Case "expr-smash-named-meta-no-forall"
      "Pi/smashTel named-meta-no-forall; same pretty text versus same Show structure; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:324; Agda/Syntax/Concrete/Pretty.hs:311"
      (C.Pi (L1.fromList [tb (C.Underscore noRange (Just "_A"))]) y)
  , Case "arg-visible-userwritten-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin UserWritten (setHiding NotHidden defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-visible-userwritten-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin UserWritten (setHiding NotHidden defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-visible-substitution-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin Substitution (setHiding NotHidden defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-visible-substitution-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin Substitution (setHiding NotHidden defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-hidden-userwritten-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin UserWritten (setHiding Hidden defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-hidden-userwritten-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin UserWritten (setHiding Hidden defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-hidden-substitution-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin Substitution (setHiding Hidden defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-hidden-substitution-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin Substitution (setHiding Hidden defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-userwritten-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin UserWritten (setHiding (Instance NoOverlap) defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-userwritten-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin UserWritten (setHiding (Instance NoOverlap) defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-substitution-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin Substitution (setHiding (Instance NoOverlap) defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-substitution-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin Substitution (setHiding (Instance NoOverlap) defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-overlap-userwritten-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin UserWritten (setHiding (Instance YesOverlap) defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-overlap-userwritten-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin UserWritten (setHiding (Instance YesOverlap) defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-overlap-substitution-plain"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin Substitution (setHiding (Instance YesOverlap) defaultArgInfo)) (Named Nothing app) :: Arg (Named_ C.Expr))
  , Case "arg-instance-overlap-substitution-label"
      "Arg hiding / substitution parentheses / named argument at precedence zero; src/Render/Concrete.hs:749; Agda/Syntax/Common.hs:2965"
      (Arg (setOrigin Substitution (setHiding (Instance YesOverlap) defaultArgInfo)) (named "a" app) :: Arg (Named_ C.Expr))
  , Case "named-none"
      "Named at precedence zero; none; src/Render/Concrete.hs:760; Agda/Syntax/Common.hs:3190"
      (Named Nothing app :: Named_ C.Expr)
  , Case "named-just"
      "Named at precedence zero; just; src/Render/Concrete.hs:760; Agda/Syntax/Common.hs:3190"
      (named "a" app)
  , Case "named-empty-label"
      "Named at precedence zero; empty-label; src/Render/Concrete.hs:760; Agda/Syntax/Common.hs:3190"
      (named "" x)
  , Case "withhiding-visible"
      "WithHiding visible; src/Render/Concrete.hs:40; Agda/Syntax/Common.hs:705"
      (WithHiding NotHidden app)
  , Case "withhiding-hidden"
      "WithHiding hidden; src/Render/Concrete.hs:40; Agda/Syntax/Common.hs:705"
      (WithHiding Hidden app)
  , Case "withhiding-instance"
      "WithHiding instance; src/Render/Concrete.hs:40; Agda/Syntax/Common.hs:705"
      (WithHiding (Instance NoOverlap) app)
  , Case "withhiding-instance-overlap"
      "WithHiding instance-overlap; src/Render/Concrete.hs:40; Agda/Syntax/Common.hs:705"
      (WithHiding (Instance YesOverlap) app)
  , Case "ranged-none"
      "Ranged ignores none range; src/Render/Concrete.hs:37; Agda/Syntax/Common.hs:3250"
      (Ranged noRange x)
  , Case "ranged-real"
      "Ranged ignores real range; src/Render/Concrete.hs:37; Agda/Syntax/Common.hs:3250"
      (Ranged r1 app)
  , Case "placeholder-beginning"
      "Placeholder position Beginning ignored outside OpApp; src/Render/Concrete.hs:60; Agda/Syntax/Concrete/Pretty.hs:127"
      (Placeholder Beginning :: MaybePlaceholder C.Expr)
  , Case "placeholder-middle"
      "Placeholder position Middle ignored outside OpApp; src/Render/Concrete.hs:60; Agda/Syntax/Concrete/Pretty.hs:127"
      (Placeholder Middle :: MaybePlaceholder C.Expr)
  , Case "placeholder-end"
      "Placeholder position End ignored outside OpApp; src/Render/Concrete.hs:60; Agda/Syntax/Concrete/Pretty.hs:127"
      (Placeholder End :: MaybePlaceholder C.Expr)
  , Case "no-placeholder-none"
      "NoPlaceholder optional position ignored; src/Render/Concrete.hs:60; Agda/Syntax/Concrete/Pretty.hs:127"
      (NoPlaceholder Strict.Nothing app)
  , Case "no-placeholder-just"
      "NoPlaceholder optional position ignored; src/Render/Concrete.hs:60; Agda/Syntax/Concrete/Pretty.hs:127"
      (NoPlaceholder (Strict.Just Beginning) app)
  , Case "opapp-ordinary"
      "Ordinary; src/Render/Concrete.hs:55; Agda/Syntax/Concrete/Pretty.hs:123"
      (C.Ordinary app)
  , Case "opapp-lambda"
      "SyntaxBindingLambda; src/Render/Concrete.hs:55; Agda/Syntax/Concrete/Pretty.hs:123"
      (C.SyntaxBindingLambda noRange (L1.singleton lb) app)
  , Case "expr-braces-empty"
      "braces' empty/nonempty and dash boundary empty; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/RichText.hs:333; Agda/Syntax/Concrete/Glyph.hs:119"
      (C.HiddenArg noRange (Named Nothing (C.Underscore noRange (Just ""))))
  , Case "expr-braces-dash"
      "braces' empty/nonempty and dash boundary dash; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/RichText.hs:333; Agda/Syntax/Concrete/Glyph.hs:119"
      (C.HiddenArg noRange (Named Nothing (C.Ident (q "-"))))
  , Case "expr-braces-starts-dash"
      "braces' empty/nonempty and dash boundary starts-dash; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/RichText.hs:333; Agda/Syntax/Concrete/Glyph.hs:119"
      (C.HiddenArg noRange (Named Nothing (C.Ident (q "-x"))))
  , Case "expr-braces-ends-dash"
      "braces' empty/nonempty and dash boundary ends-dash; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/RichText.hs:333; Agda/Syntax/Concrete/Glyph.hs:119"
      (C.HiddenArg noRange (Named Nothing (C.Ident (q "x-"))))
  , Case "expr-braces-no-dash"
      "braces' empty/nonempty and dash boundary no-dash; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/RichText.hs:333; Agda/Syntax/Concrete/Glyph.hs:119"
      (C.HiddenArg noRange (Named Nothing (x)))
  , Case "decl-typesig"
      "TypeSig default; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (sig)
  , Case "decl-typesig-all"
      "TypeSig tactic, relevance/cohesion/quantity/polarity; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (modInfo (Modality (Irrelevant (OIrrIrr noRange)) (Quantity0 Q0Inferred) Flat (withStandardLock Positive))) tac (n "f") app)
  , Case "decl-typesig-dot"
      "TypeSig relevance ending in dot attaches to name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRelevance irrelevant defaultArgInfo) tac0 (n "f") x)
  , Case "decl-field-default"
      "FieldSig not instance, no overlap; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.FieldSig NotInstanceDef tac0 (n "f") (defaultArg x))
  , Case "decl-field-instance"
      "FieldSig instance and overlap, hidden relevance attributes; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.FieldSig (InstanceDef kw) tac (n "f") (Arg (setHiding (Instance YesOverlap) (modInfo (Modality irrelevant (Quantity0 Q0Inferred) Flat (withStandardLock Negative)))) app))
  , Case "decl-field-hidden"
      "FieldSig hidden relevance cleared in nested TypeSig; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.FieldSig NotInstanceDef tac0 (n "f") (arg Hidden x))
  , Case "decl-fun-default"
      "FunClause default empty modality; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.FunClause defaultArgInfo lhs (C.RHS x) C.NoWhere NoCatchall)
  , Case "decl-fun-modality"
      "FunClause nonempty modality / where clause / absurd RHS; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.FunClause (modInfo (Modality irrelevant (Quantity1 Q1Inferred) Sharp (withStandardLock Positive))) lhs C.AbsurdRHS (C.AnyWhere noRange [sig]) (YesCatchall noRange))
  , Case "decl-record"
      "Record pType Just, erased, several directives/parameters/declarations; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Record noRange (Erased Q0Inferred) (n "R") [C.Induction (Ranged noRange Inductive),C.Constructor (n "c") NotInstanceDef] [lb,C.DomainFull (tb x)] app [sig,sig])
  , Case "decl-recorddef"
      "RecordDef pType Nothing; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.RecordDef noRange (n "R") [] [] [])
  , Case "decl-infix-one"
      "Infix one name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Infix fx (L1.singleton (n "f")))
  , Case "decl-infix-many"
      "Infix comma-separated names; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Infix fx (L1.fromList [n "f",n "g"]))
  , Case "decl-syntax"
      "Syntax notation ignored; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Syntax (n "f") [IdPart (Ranged noRange "a"),HolePart noRange (na (Ranged noRange 0))])
  , Case "decl-open"
      "Open directive; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Open kw (q "M") imp)
  , Case "decl-import-as"
      "Import Left AsName; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Import (C.DoOpen kw) kw (q "M") (Left (C.AsName (n "N") r1)) imp)
  , Case "decl-modulemacro-anon"
      "ModuleMacro special anonymous nonerased open section branch; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.ModuleMacro noRange defaultErased anon (C.SectionApp noRange [] (q "M") [x]) (C.DoOpen kw) imp)
  , Case "decl-modulemacro-erased-anon"
      "ModuleMacro erased anonymous bypasses special branch; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.ModuleMacro noRange (Erased Q0Inferred) anon (C.SectionApp noRange [] (q "M") []) (C.DoOpen kw) imp)
  , Case "decl-modulemacro-named"
      "ModuleMacro ordinary section branch with telescope/args; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.ModuleMacro noRange (NotErased (Qω noRange)) (n "N") (C.SectionApp noRange [tb x,tb y] (q "M") [app,y]) C.DontOpen imp)
  , Case "decl-modulemacro-closed-anon"
      "ModuleMacro DontOpen anonymous bypasses special branch; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.ModuleMacro noRange defaultErased anon (C.SectionApp noRange [] (q "M") []) C.DontOpen imp)
  , Case "decl-modulemacro-record"
      "ModuleMacro RecordModuleInstance ignores import directive; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.ModuleMacro noRange (Erased (Q0Erased noRange)) (n "R") (C.RecordModuleInstance noRange (q "M")) (C.DoOpen kw) (imp { publicOpen = Just (kwRange r1) }))
  , Case "decl-pragma"
      "Pragma delimiters; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Pragma (C.OptionsPragma noRange []))
  , Case "decl-typesig-default"
      "TypeSig attribute default; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-rel-inferred"
      "TypeSig attribute rel-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRelevance (Relevant ORelInferred) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-rel-explicit"
      "TypeSig attribute rel-explicit; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRelevance (Relevant (ORelRelevant noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-irr-inferred"
      "TypeSig attribute irr-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRelevance (Irrelevant OIrrInferred) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-irr-dot"
      "TypeSig attribute irr-dot; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRelevance (Irrelevant (OIrrDot noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-irr-short"
      "TypeSig attribute irr-short; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRelevance (Irrelevant (OIrrIrr noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-irr-long"
      "TypeSig attribute irr-long; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-shape-inferred"
      "TypeSig attribute shape-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRelevance (ShapeIrrelevant OShIrrInferred) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-shape-dots"
      "TypeSig attribute shape-dots; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-shape-short"
      "TypeSig attribute shape-short; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-shape-long"
      "TypeSig attribute shape-long; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-zero-inferred"
      "TypeSig attribute zero-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setQuantity (Quantity0 Q0Inferred) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-zero"
      "TypeSig attribute zero; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setQuantity (Quantity0 (Q0 noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-erased"
      "TypeSig attribute erased; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setQuantity (Quantity0 (Q0Erased noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-one-inferred"
      "TypeSig attribute one-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setQuantity (Quantity1 Q1Inferred) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-one"
      "TypeSig attribute one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setQuantity (Quantity1 (Q1 noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-linear"
      "TypeSig attribute linear; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setQuantity (Quantity1 (Q1Linear noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-omega-inferred"
      "TypeSig attribute omega-inferred; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setQuantity (Quantityω QωInferred) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-omega"
      "TypeSig attribute omega; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setQuantity (Quantityω (Qω noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-plenty"
      "TypeSig attribute plenty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setQuantity (Quantityω (QωPlenty noRange)) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-flat"
      "TypeSig attribute flat; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setCohesion Flat defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-continuous"
      "TypeSig attribute continuous; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setCohesion Continuous defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-sharp"
      "TypeSig attribute sharp; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setCohesion Sharp defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-squash"
      "TypeSig attribute squash; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setCohesion Squash defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-unused"
      "TypeSig attribute unused; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setModalPolarity (withStandardLock UnusedPolarity) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-strict-positive"
      "TypeSig attribute strict-positive; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setModalPolarity (withStandardLock StrictlyPositive) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-positive"
      "TypeSig attribute positive; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setModalPolarity (withStandardLock Positive) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-negative"
      "TypeSig attribute negative; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setModalPolarity (withStandardLock Negative) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-mixed"
      "TypeSig attribute mixed; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setModalPolarity (withStandardLock MixedPolarity) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-lock"
      "TypeSig attribute lock; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setLock (IsLock LockOLock) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-tick"
      "TypeSig attribute tick; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setLock (IsLock LockOTick) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-typesig-rewrite"
      "TypeSig attribute rewrite; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.TypeSig (setRewriteAnn (IsRewrite noRange) defaultArgInfo) tac0 (n "f") app)
  , Case "decl-field-empty"
      "Field block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Field kw [])
  , Case "decl-field-one"
      "Field block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Field kw [sig])
  , Case "decl-field-many"
      "Field block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Field kw [sig,sig])
  , Case "decl-mutual-empty"
      "Mutual block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Mutual kw [])
  , Case "decl-mutual-one"
      "Mutual block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Mutual kw [sig])
  , Case "decl-mutual-many"
      "Mutual block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Mutual kw [sig,sig])
  , Case "decl-interleavedmutual-empty"
      "InterleavedMutual block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.InterleavedMutual kw [])
  , Case "decl-interleavedmutual-one"
      "InterleavedMutual block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.InterleavedMutual kw [sig])
  , Case "decl-interleavedmutual-many"
      "InterleavedMutual block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.InterleavedMutual kw [sig,sig])
  , Case "decl-loneconstructor-empty"
      "LoneConstructor block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.LoneConstructor kw [])
  , Case "decl-loneconstructor-one"
      "LoneConstructor block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.LoneConstructor kw [sig])
  , Case "decl-loneconstructor-many"
      "LoneConstructor block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.LoneConstructor kw [sig,sig])
  , Case "decl-abstract-empty"
      "Abstract block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Abstract kw [])
  , Case "decl-abstract-one"
      "Abstract block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Abstract kw [sig])
  , Case "decl-abstract-many"
      "Abstract block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Abstract kw [sig,sig])
  , Case "decl-private-empty"
      "Private block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Private kw UserWritten [])
  , Case "decl-private-one"
      "Private block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Private kw UserWritten [sig])
  , Case "decl-private-many"
      "Private block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Private kw UserWritten [sig,sig])
  , Case "decl-instanceb-empty"
      "InstanceB block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.InstanceB kw [])
  , Case "decl-instanceb-one"
      "InstanceB block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.InstanceB kw [sig])
  , Case "decl-instanceb-many"
      "InstanceB block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.InstanceB kw [sig,sig])
  , Case "decl-macro-empty"
      "Macro block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Macro kw [])
  , Case "decl-macro-one"
      "Macro block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Macro kw [sig])
  , Case "decl-macro-many"
      "Macro block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Macro kw [sig,sig])
  , Case "decl-postulate-empty"
      "Postulate block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Postulate kw [])
  , Case "decl-postulate-one"
      "Postulate block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Postulate kw [sig])
  , Case "decl-postulate-many"
      "Postulate block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Postulate kw [sig,sig])
  , Case "decl-primitive-empty"
      "Primitive block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Primitive kw [])
  , Case "decl-primitive-one"
      "Primitive block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Primitive kw [sig])
  , Case "decl-primitive-many"
      "Primitive block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Primitive kw [sig,sig])
  , Case "decl-generalize-empty"
      "Generalize block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Generalize kw [])
  , Case "decl-generalize-one"
      "Generalize block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Generalize kw [sig])
  , Case "decl-generalize-many"
      "Generalize block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Generalize kw [sig,sig])
  , Case "decl-opaque-empty"
      "Opaque block empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Opaque kw [])
  , Case "decl-opaque-one"
      "Opaque block one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Opaque kw [sig])
  , Case "decl-opaque-many"
      "Opaque block many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Opaque kw [sig,sig])
  , Case "decl-datasig-empty"
      "DataSig parameters empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.DataSig noRange defaultErased (n "D") [] x)
  , Case "decl-datasig-one"
      "DataSig parameters one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.DataSig noRange defaultErased (n "D") [lb] x)
  , Case "decl-datasig-many"
      "DataSig parameters many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.DataSig noRange defaultErased (n "D") [lb,C.DomainFull (tb x)] x)
  , Case "decl-datasig-erased"
      "DataSig erased name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.DataSig noRange (Erased Q0Inferred) (n "D") [] x)
  , Case "decl-datasig-omega"
      "DataSig explicit omega annotation; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.DataSig noRange (NotErased (Qω noRange)) (n "D") [] x)
  , Case "decl-recordsig-empty"
      "RecordSig parameters empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.RecordSig noRange defaultErased (n "D") [] x)
  , Case "decl-recordsig-one"
      "RecordSig parameters one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.RecordSig noRange defaultErased (n "D") [lb] x)
  , Case "decl-recordsig-many"
      "RecordSig parameters many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.RecordSig noRange defaultErased (n "D") [lb,C.DomainFull (tb x)] x)
  , Case "decl-recordsig-erased"
      "RecordSig erased name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.RecordSig noRange (Erased Q0Inferred) (n "D") [] x)
  , Case "decl-recordsig-omega"
      "RecordSig explicit omega annotation; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.RecordSig noRange (NotErased (Qω noRange)) (n "D") [] x)
  , Case "decl-data-empty"
      "Data parameters/constructors empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Data noRange defaultErased (n "D") [] x [])
  , Case "decl-data-one"
      "Data parameters/constructors one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Data noRange defaultErased (n "D") [lb] x [sig])
  , Case "decl-data-many"
      "Data parameters/constructors many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Data noRange defaultErased (n "D") [lb,C.DomainFull (tb x)] x [sig,sig])
  , Case "decl-datadef-empty"
      "DataDef parameters/constructors empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.DataDef noRange (n "D") [] [])
  , Case "decl-datadef-one"
      "DataDef parameters/constructors one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.DataDef noRange (n "D") [lb] [sig])
  , Case "decl-datadef-many"
      "DataDef parameters/constructors many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.DataDef noRange (n "D") [lb,C.DomainFull (tb x)] [sig,sig])
  , Case "decl-data-erased"
      "Data erased name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Data noRange (Erased Q0Inferred) (n "D") [] x [])
  , Case "decl-record-empty"
      "Record directives/parameters/declarations empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Record noRange defaultErased (n "R") [] [] x [])
  , Case "decl-record-one"
      "Record directives/parameters/declarations one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Record noRange defaultErased (n "R") [C.Constructor (n "c") NotInstanceDef] [lb] x [sig])
  , Case "decl-record-many"
      "Record directives/parameters/declarations many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Record noRange defaultErased (n "R") [C.Eta (Ranged noRange YesEta),C.PatternOrCopattern noRange] [lb,lb] x [sig,sig])
  , Case "decl-recorddef-empty"
      "RecordDef directives/parameters/declarations empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.RecordDef noRange (n "R") [] [] [])
  , Case "decl-recorddef-one"
      "RecordDef directives/parameters/declarations one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.RecordDef noRange (n "R") [C.Constructor (n "c") NotInstanceDef] [lb] [sig])
  , Case "decl-recorddef-many"
      "RecordDef directives/parameters/declarations many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.RecordDef noRange (n "R") [C.Eta (Ranged noRange YesEta),C.PatternOrCopattern noRange] [lb,lb] [sig,sig])
  , Case "decl-module-empty"
      "Module telescope/body empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Module noRange defaultErased (q "M") [] [])
  , Case "decl-module-one"
      "Module telescope/body one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Module noRange defaultErased (q "M") [tb x] [sig])
  , Case "decl-module-many"
      "Module telescope/body many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Module noRange defaultErased (q "M") [tb x,tb y] [sig,sig])
  , Case "decl-module-erased"
      "Module erased name; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Module noRange (Erased Q0Inferred) (q "M") [] [])
  , Case "decl-unquotedecl-empty"
      "UnquoteDecl names empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.UnquoteDecl noRange [] app)
  , Case "decl-unquotedecl-one"
      "UnquoteDecl names one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.UnquoteDecl noRange [n "f"] app)
  , Case "decl-unquotedecl-many"
      "UnquoteDecl names many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.UnquoteDecl noRange [n "f",n "g"] app)
  , Case "decl-unquotedef-empty"
      "UnquoteDef names empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.UnquoteDef noRange [] app)
  , Case "decl-unquotedef-one"
      "UnquoteDef names one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.UnquoteDef noRange [n "f"] app)
  , Case "decl-unquotedef-many"
      "UnquoteDef names many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.UnquoteDef noRange [n "f",n "g"] app)
  , Case "decl-unquotedata-empty"
      "UnquoteData constructors empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.UnquoteData noRange (n "D") [] app)
  , Case "decl-unquotedata-one"
      "UnquoteData constructors one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.UnquoteData noRange (n "D") [n "c"] app)
  , Case "decl-unquotedata-many"
      "UnquoteData constructors many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.UnquoteData noRange (n "D") [n "c",n "d"] app)
  , Case "decl-unfolding-empty"
      "Unfolding braces/semicolons empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Unfolding kw [])
  , Case "decl-unfolding-one"
      "Unfolding braces/semicolons one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Unfolding kw [q "f"])
  , Case "decl-unfolding-many"
      "Unfolding braces/semicolons many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Unfolding kw [q "f",q "g"])
  , Case "decl-import-args-empty"
      "Import Right raw arguments empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Import C.DontOpen kw (q "M") (Right []) imp)
  , Case "decl-import-args-one"
      "Import Right raw arguments one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Import C.DontOpen kw (q "M") (Right [x]) imp)
  , Case "decl-import-args-many"
      "Import Right raw arguments many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Import C.DontOpen kw (q "M") (Right [app,y]) imp)
  , Case "decl-patternsyn-empty"
      "PatternSyn arguments empty; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.PatternSyn noRange (n "P") [] p)
  , Case "decl-patternsyn-one"
      "PatternSyn arguments one; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.PatternSyn noRange (n "P") [WithHiding Hidden (n "x")] p)
  , Case "decl-patternsyn-many"
      "PatternSyn arguments many; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.PatternSyn noRange (n "P") [WithHiding NotHidden (n "x"),WithHiding (Instance NoOverlap) (n "y")] p)
  , Case "rhs-normal"
      "RHS equals; src/Render/Concrete.hs:330; Agda/Syntax/Concrete/Pretty.hs:319"
      (C.RHS app)
  , Case "rhs-absurd"
      "AbsurdRHS empty; src/Render/Concrete.hs:330; Agda/Syntax/Concrete/Pretty.hs:319"
      (C.AbsurdRHS :: C.RHS)
  , Case "lamclause-empty-normal"
      "LamClause patterns empty / normal RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213"
      (C.LamClause [] (C.RHS app) NoCatchall)
  , Case "lamclause-empty-absurd"
      "LamClause patterns empty / absurd RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213"
      (C.LamClause [] C.AbsurdRHS NoCatchall)
  , Case "lamclause-one-normal"
      "LamClause patterns one / normal RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213"
      (C.LamClause [p] (C.RHS app) NoCatchall)
  , Case "lamclause-one-absurd"
      "LamClause patterns one / absurd RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213"
      (C.LamClause [p] C.AbsurdRHS NoCatchall)
  , Case "lamclause-many-normal"
      "LamClause patterns many / normal RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213"
      (C.LamClause [p,C.AppP p (na p)] (C.RHS app) NoCatchall)
  , Case "lamclause-many-absurd"
      "LamClause patterns many / absurd RHS; src/Render/Concrete.hs:180; Agda/Syntax/Concrete/Pretty.hs:213"
      (C.LamClause [p,C.AppP p (na p)] C.AbsurdRHS NoCatchall)
  , Case "do-bind-empty"
      "DoBind where alternatives empty; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372"
      (C.DoBind noRange p app [])
  , Case "do-bind-one"
      "DoBind where alternatives one; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372"
      (C.DoBind noRange p app [clause])
  , Case "do-bind-many"
      "DoBind where alternatives many; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372"
      (C.DoBind noRange p app [clause,clause])
  , Case "do-then"
      "DoThen; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372"
      (C.DoThen app)
  , Case "do-let-one"
      "DoLet one declaration; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372"
      (C.DoLet noRange (L1.singleton sig))
  , Case "do-let-many"
      "DoLet several declarations; src/Render/Concrete.hs:396; Agda/Syntax/Concrete/Pretty.hs:372"
      (C.DoLet noRange (L1.fromList [sig,sig]))
  , Case "where-none"
      "NoWhere; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323"
      (C.NoWhere :: C.WhereClause)
  , Case "where-empty"
      "AnyWhere empty; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323"
      (C.AnyWhere noRange [] :: C.WhereClause)
  , Case "where-one"
      "AnyWhere one; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323"
      (C.AnyWhere noRange [sig] :: C.WhereClause)
  , Case "where-many"
      "AnyWhere several; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323"
      (C.AnyWhere noRange [sig,sig] :: C.WhereClause)
  , Case "where-anon-module"
      "AnyWhere special anonymous module; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323"
      (C.AnyWhere noRange [C.Module noRange defaultErased (C.QName anon) [] [sig]] :: C.WhereClause)
  , Case "where-anon-erased"
      "AnyWhere erased anonymous module: special only in ALS; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323"
      (C.AnyWhere noRange [C.Module noRange (Erased Q0Inferred) (C.QName anon) [] [sig]] :: C.WhereClause)
  , Case "where-named-module"
      "AnyWhere named module does not unwrap; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323"
      (C.AnyWhere noRange [C.Module noRange defaultErased (q "M") [] [sig]] :: C.WhereClause)
  , Case "where-anon-tel"
      "AnyWhere anonymous module with telescope does not unwrap; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323"
      (C.AnyWhere noRange [C.Module noRange defaultErased (C.QName anon) [tb x] [sig]] :: C.WhereClause)
  , Case "where-private"
      "SomeWhere private user-written / erased; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323"
      (C.SomeWhere noRange (Erased Q0Inferred) (n "M") (PrivateAccess (kwRange r1) UserWritten) [sig] :: C.WhereClause)
  , Case "where-inserted-private"
      "SomeWhere private inserted / several declarations; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323"
      (C.SomeWhere noRange defaultErased (n "M") (PrivateAccess (kwRange r1) Inserted) [sig,sig] :: C.WhereClause)
  , Case "where-public"
      "SomeWhere public / empty declarations; src/Render/Concrete.hs:334; Agda/Syntax/Concrete/Pretty.hs:323"
      (C.SomeWhere noRange defaultErased (n "M") PublicAccess [] :: C.WhereClause)
  , Case "lhs-empty"
      "LHS rewrite equations/with expressions empty; with expression Nothing/Just label; src/Render/Concrete.hs:353; Agda/Syntax/Concrete/Pretty.hs:339"
      (C.LHS p [] [])
  , Case "lhs-one"
      "LHS rewrite equations/with expressions one; with expression Nothing/Just label; src/Render/Concrete.hs:353; Agda/Syntax/Concrete/Pretty.hs:339"
      (C.LHS p [rw] [Named Nothing (defaultArg app)])
  , Case "lhs-many"
      "LHS rewrite equations/with expressions many; with expression Nothing/Just label; src/Render/Concrete.hs:353; Agda/Syntax/Concrete/Pretty.hs:339"
      (C.LHS p [rw,inv,ll] [Named Nothing (defaultArg x),Named (Just (n "eq")) (arg Hidden app)])
  , Case "lhscore-head-empty"
      "LHSHead no patterns; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353"
      (C.LHSHead (q "f") [])
  , Case "lhscore-head-one"
      "LHSHead one parenthesized pattern; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353"
      (C.LHSHead (q "f") [na p])
  , Case "lhscore-head-many"
      "LHSHead several parenthesized patterns; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353"
      (C.LHSHead (q "f") [na p,arg Hidden (named "a" p)])
  , Case "lhscore-proj-empty"
      "LHSProj empty left/right patterns; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353"
      (C.LHSProj (q "d") [] (na (C.LHSHead (q "f") [])) [])
  , Case "lhscore-proj-one"
      "LHSProj one left/right pattern, hidden focus; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353"
      (C.LHSProj (q "d") [na p] (arg Hidden (Named Nothing (C.LHSHead (q "f") []))) [na p])
  , Case "lhscore-proj-many"
      "LHSProj several left/right patterns; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353"
      (C.LHSProj (q "d") [na p,na p] (na (C.LHSHead (q "f") [])) [na p,na p])
  , Case "lhscore-with"
      "LHSWith no trailing patterns, one with pattern; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353"
      (C.LHSWith (C.LHSHead (q "f") []) (L1.singleton p) [])
  , Case "lhscore-with-one"
      "LHSWith trailing pattern parenthesizes head; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353"
      (C.LHSWith (C.LHSHead (q "f") []) (L1.singleton p) [na p])
  , Case "lhscore-with-many"
      "LHSWith several with and trailing patterns; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353"
      (C.LHSWith (C.LHSHead (q "f") []) (L1.fromList [p,p]) [na p,na p])
  , Case "lhscore-ellipsis"
      "LHSEllipsis ignores expanded core; src/Render/Concrete.hs:368; Agda/Syntax/Concrete/Pretty.hs:353"
      (C.LHSEllipsis noRange (C.LHSHead (q "f") []))
  , Case "rewrite-one"
      "rewrite singleton; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223"
      (rw)
  , Case "invert-one"
      "invert singleton; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223"
      (inv)
  , Case "leftlet-one"
      "leftlet singleton; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223"
      (ll)
  , Case "rewrite-many"
      "Rewrite several pipe-separated; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223"
      (Rewrite (L1.fromList [((),x),((),app)]) :: C.RewriteEqn)
  , Case "invert-named"
      "Invert Just name printed by Agda, ignored by ALS; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223"
      (Invert () (L1.singleton (Named (Just (n "eq")) (p,app))) :: C.RewriteEqn)
  , Case "invert-many"
      "Invert several, both named and unnamed; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223"
      (Invert () (L1.fromList [Named Nothing (p,x),Named (Just (n "eq")) (p,app)]) :: C.RewriteEqn)
  , Case "leftlet-many"
      "LeftLet several; src/Render/Common.hs:207; Agda/Syntax/Common.hs:4223"
      (LeftLet (L1.fromList [(p,x),(p,app)]) :: C.RewriteEqn)
  , Case "moduleapp-section-empty"
      "SectionApp telescope/arguments empty; src/Render/Concrete.hs:384; Agda/Syntax/Concrete/Pretty.hs:364"
      (C.SectionApp noRange [] (q "M") [])
  , Case "moduleapp-section-one"
      "SectionApp telescope/arguments one; src/Render/Concrete.hs:384; Agda/Syntax/Concrete/Pretty.hs:364"
      (C.SectionApp noRange [tb x] (q "M") [app])
  , Case "moduleapp-section-many"
      "SectionApp telescope/arguments many; src/Render/Concrete.hs:384; Agda/Syntax/Concrete/Pretty.hs:364"
      (C.SectionApp noRange [tb x,tb y] (q "M") [app,y])
  , Case "moduleapp-record"
      "RecordModuleInstance; src/Render/Concrete.hs:384; Agda/Syntax/Concrete/Pretty.hs:364"
      (C.RecordModuleInstance noRange (q "M"))
  , Case "moduleassignment-empty"
      "ModuleAssignment expressions empty; src/Render/Concrete.hs:177; Agda/Syntax/Concrete/Pretty.hs:210"
      (C.ModuleAssignment (q "M") [] imp)
  , Case "moduleassignment-one"
      "ModuleAssignment expressions one; src/Render/Concrete.hs:177; Agda/Syntax/Concrete/Pretty.hs:210"
      (C.ModuleAssignment (q "M") [app] imp)
  , Case "moduleassignment-many"
      "ModuleAssignment expressions many; src/Render/Concrete.hs:177; Agda/Syntax/Concrete/Pretty.hs:210"
      (C.ModuleAssignment (q "M") [app,y] imp)
  , Case "fieldassignment-expr"
      "field equals expression; src/Render/Concrete.hs:174; Agda/Syntax/Concrete/Pretty.hs:207"
      (C.FieldAssignment (n "f") app)
  , Case "fieldassignment-pattern"
      "field equals pattern; src/Render/Concrete.hs:174; Agda/Syntax/Concrete/Pretty.hs:207"
      (C.FieldAssignment (n "f") (C.AppP p (na p)))
  , Case "recorddirective-inductive"
      "directive inductive; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513"
      (C.Induction (Ranged noRange Inductive))
  , Case "recorddirective-coinductive"
      "directive coinductive; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513"
      (C.Induction (Ranged r1 CoInductive))
  , Case "recorddirective-constructor"
      "directive constructor; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513"
      (C.Constructor (n "c") NotInstanceDef)
  , Case "recorddirective-instance-constructor"
      "directive instance-constructor; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513"
      (C.Constructor (n "c") (InstanceDef (kwRange r1)))
  , Case "recorddirective-eta"
      "directive eta; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513"
      (C.Eta (Ranged noRange YesEta))
  , Case "recorddirective-no-eta"
      "directive no-eta; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513"
      (C.Eta (Ranged r1 (NoEta ())))
  , Case "recorddirective-pattern"
      "directive pattern; src/Render/Concrete.hs:616; Agda/Syntax/Concrete/Pretty.hs:513"
      (C.PatternOrCopattern r1)
  , Case "open-short"
      "DoOpen; src/Render/Concrete.hs:666; Agda/Syntax/Concrete/Pretty.hs:551"
      (C.DoOpen kw)
  , Case "dont-open"
      "DontOpen; src/Render/Concrete.hs:666; Agda/Syntax/Concrete/Pretty.hs:551"
      (C.DontOpen)
  , Case "importdirective-empty"
      "public Nothing/Just; using/hiding/renaming empty; src/Render/Concrete.hs:919; Agda/Syntax/Common.hs:3992"
      (ImportDirective noRange (UseEverything) [] [] (Nothing) :: C.ImportDirective)
  , Case "importdirective-one"
      "public Nothing/Just; using/hiding/renaming one; src/Render/Concrete.hs:919; Agda/Syntax/Common.hs:3992"
      (ImportDirective noRange (Using [ImportedName (n "f")]) [ImportedModule (n "M")] [Renaming (ImportedName (n "f")) (ImportedName (n "g")) Nothing noRange] (Just (kwRange r1)) :: C.ImportDirective)
  , Case "importdirective-many"
      "public Nothing/Just; using/hiding/renaming many; src/Render/Concrete.hs:919; Agda/Syntax/Common.hs:3992"
      (ImportDirective noRange (Using [ImportedName (n "f"),ImportedModule (n "M")]) [ImportedName (n "g"),ImportedModule (n "N")] [Renaming (ImportedModule (n "M")) (ImportedModule (n "N")) (Just fx) noRange,Renaming (ImportedName (n "f")) (ImportedName (n "g")) Nothing noRange] (Nothing) :: C.ImportDirective)
  , Case "using-everything"
      "Using everything; src/Render/Concrete.hs:941; Agda/Syntax/Common.hs:4011"
      (UseEverything :: C.Using)
  , Case "using-empty"
      "Using empty; src/Render/Concrete.hs:941; Agda/Syntax/Common.hs:4011"
      (Using [] :: C.Using)
  , Case "using-one"
      "Using one; src/Render/Concrete.hs:941; Agda/Syntax/Common.hs:4011"
      (Using [ImportedName (n "f")] :: C.Using)
  , Case "using-many"
      "Using many; src/Render/Concrete.hs:941; Agda/Syntax/Common.hs:4011"
      (Using [ImportedName (n "f"),ImportedModule (n "M")] :: C.Using)
  , Case "renaming-name"
      "Renaming target name; optional fixity; src/Render/Concrete.hs:946; Agda/Syntax/Common.hs:4020"
      (Renaming (ImportedName (n "f")) (ImportedName (n "g")) (Nothing) noRange :: C.Renaming)
  , Case "renaming-module"
      "Renaming target module; optional fixity; src/Render/Concrete.hs:946; Agda/Syntax/Common.hs:4020"
      (Renaming (ImportedModule (n "M")) (ImportedModule (n "N")) (Just fx) noRange :: C.Renaming)
  , Case "renaming-cross"
      "Renaming target cross; optional fixity; src/Render/Concrete.hs:946; Agda/Syntax/Common.hs:4020"
      (Renaming (ImportedModule (n "M")) (ImportedName (n "g")) (Nothing) noRange :: C.Renaming)
  , Case "imported-name"
      "ImportedName constructor name; src/Render/Concrete.hs:957; Agda/Syntax/Common.hs:4016"
      (ImportedName (n "f") :: C.ImportedName)
  , Case "imported-module"
      "ImportedName constructor module; src/Render/Concrete.hs:957; Agda/Syntax/Common.hs:4016"
      (ImportedModule (n "M") :: C.ImportedName)
  , Case "fixity-unrelated"
      "Fixity unrelated; Unrelated is printable by Agda but impossible in ALS; src/Render/Concrete.hs:727; Agda/Syntax/Common.hs:3769"
      (noFixity)
  , Case "fixity-left"
      "Fixity left; Unrelated is printable by Agda but impossible in ALS; src/Render/Concrete.hs:727; Agda/Syntax/Common.hs:3769"
      (Fixity r1 (Related 0) LeftAssoc)
  , Case "fixity-right"
      "Fixity right; Unrelated is printable by Agda but impossible in ALS; src/Render/Concrete.hs:727; Agda/Syntax/Common.hs:3769"
      (Fixity noRange (Related 10.5) RightAssoc)
  , Case "fixity-nonassoc"
      "Fixity nonassoc; Unrelated is printable by Agda but impossible in ALS; src/Render/Concrete.hs:727; Agda/Syntax/Common.hs:3769"
      (fx)
  , Case "fixity-negative"
      "Fixity negative; Unrelated is printable by Agda but impossible in ALS; src/Render/Concrete.hs:727; Agda/Syntax/Common.hs:3769"
      (Fixity noRange (Related (-2)) NonAssoc)
  , Case "notation-id"
      "NotationPart id; src/Render/Concrete.hs:736; Agda/Syntax/Common.hs:4379"
      (IdPart (Ranged noRange "if"))
  , Case "notation-hole"
      "NotationPart hole; src/Render/Concrete.hs:736; Agda/Syntax/Common.hs:4379"
      (HolePart noRange (na (Ranged r1 0)))
  , Case "notation-var"
      "NotationPart var; src/Render/Concrete.hs:736; Agda/Syntax/Common.hs:4379"
      (VarPart noRange (Ranged r1 (BoundVariablePosition 0 1)))
  , Case "notation-wild"
      "NotationPart wild; src/Render/Concrete.hs:736; Agda/Syntax/Common.hs:4379"
      (WildPart (Ranged noRange (BoundVariablePosition 1 0)))
  , Case "fixityprime-none"
      "no notation uses fixity; src/Render/Concrete.hs:743; Agda/Syntax/Common.hs:3809"
      (Fixity' fx [] noRange)
  , Case "fixityprime-one"
      "singleton notation; src/Render/Concrete.hs:743; Agda/Syntax/Common.hs:3809"
      (Fixity' fx [IdPart (Ranged noRange "if")] noRange)
  , Case "fixityprime-many"
      "notation list concatenates in Agda; Render generic list brackets/commas; src/Render/Concrete.hs:743; Agda/Syntax/Common.hs:3809"
      (Fixity' fx [IdPart (Ranged noRange "if"),HolePart noRange (na (Ranged noRange 0))] noRange)
  , Case "fixityprime-unrelated"
      "no notation and unrelated fixity; src/Render/Concrete.hs:743; Agda/Syntax/Common.hs:3809"
      (noFixity')
  , Case "pragma-etaequalitypragma"
      "EtaEqualityPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.EtaEqualityPragma noRange )
  , Case "pragma-staticpragma"
      "StaticPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.StaticPragma noRange (q "f"))
  , Case "pragma-injectivepragma"
      "InjectivePragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.InjectivePragma noRange (q "f"))
  , Case "pragma-injectiveforinferencepragma"
      "InjectiveForInferencePragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.InjectiveForInferencePragma noRange (q "f"))
  , Case "pragma-etapragma"
      "EtaPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.EtaPragma noRange (q "R"))
  , Case "pragma-nocoveragecheckpragma"
      "NoCoverageCheckPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.NoCoverageCheckPragma noRange )
  , Case "pragma-catchallpragma"
      "CatchallPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.CatchallPragma noRange )
  , Case "pragma-nopositivitycheckpragma"
      "NoPositivityCheckPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.NoPositivityCheckPragma noRange )
  , Case "pragma-nouniversecheckpragma"
      "NoUniverseCheckPragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.NoUniverseCheckPragma noRange )
  , Case "pragma-notprojectionlikepragma"
      "NotProjectionLikePragma; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.NotProjectionLikePragma noRange (q "f"))
  , Case "pragma-options-empty"
      "OptionsPragma empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OptionsPragma noRange [])
  , Case "pragma-options-one"
      "OptionsPragma one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OptionsPragma noRange ["--safe"])
  , Case "pragma-options-many"
      "OptionsPragma many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OptionsPragma noRange ["--safe","--without-K"])
  , Case "pragma-builtin"
      "BuiltinPragma RString; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.BuiltinPragma noRange (Ranged r1 "NATURAL") (q "Nat"))
  , Case "pragma-rewrite-empty"
      "RewritePragma names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.RewritePragma noRange r1 [])
  , Case "pragma-overlap-defaultoverlap-empty"
      "OverlapPragma DefaultOverlap / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [] DefaultOverlap)
  , Case "pragma-overlap-overlappable-empty"
      "OverlapPragma Overlappable / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [] Overlappable)
  , Case "pragma-overlap-overlapping-empty"
      "OverlapPragma Overlapping / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [] Overlapping)
  , Case "pragma-overlap-overlaps-empty"
      "OverlapPragma Overlaps / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [] Overlaps)
  , Case "pragma-overlap-incoherent-empty"
      "OverlapPragma Incoherent / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [] Incoherent)
  , Case "pragma-overlap-fieldoverlap-empty"
      "OverlapPragma FieldOverlap / names empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [] FieldOverlap)
  , Case "pragma-rewrite-one"
      "RewritePragma names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.RewritePragma noRange r1 [q "f"])
  , Case "pragma-overlap-defaultoverlap-one"
      "OverlapPragma DefaultOverlap / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f"] DefaultOverlap)
  , Case "pragma-overlap-overlappable-one"
      "OverlapPragma Overlappable / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f"] Overlappable)
  , Case "pragma-overlap-overlapping-one"
      "OverlapPragma Overlapping / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f"] Overlapping)
  , Case "pragma-overlap-overlaps-one"
      "OverlapPragma Overlaps / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f"] Overlaps)
  , Case "pragma-overlap-incoherent-one"
      "OverlapPragma Incoherent / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f"] Incoherent)
  , Case "pragma-overlap-fieldoverlap-one"
      "OverlapPragma FieldOverlap / names one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f"] FieldOverlap)
  , Case "pragma-rewrite-many"
      "RewritePragma names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.RewritePragma noRange r1 [q "f",q "g"])
  , Case "pragma-overlap-defaultoverlap-many"
      "OverlapPragma DefaultOverlap / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f",q "g"] DefaultOverlap)
  , Case "pragma-overlap-overlappable-many"
      "OverlapPragma Overlappable / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f",q "g"] Overlappable)
  , Case "pragma-overlap-overlapping-many"
      "OverlapPragma Overlapping / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f",q "g"] Overlapping)
  , Case "pragma-overlap-overlaps-many"
      "OverlapPragma Overlaps / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f",q "g"] Overlaps)
  , Case "pragma-overlap-incoherent-many"
      "OverlapPragma Incoherent / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f",q "g"] Incoherent)
  , Case "pragma-overlap-fieldoverlap-many"
      "OverlapPragma FieldOverlap / names many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.OverlapPragma noRange [q "f",q "g"] FieldOverlap)
  , Case "pragma-foreign-empty"
      "ForeignPragma lines empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.ForeignPragma noRange (Ranged r1 "GHC") "")
  , Case "pragma-foreign-one"
      "ForeignPragma lines one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.ForeignPragma noRange (Ranged r1 "GHC") "x = 0")
  , Case "pragma-foreign-multiline"
      "ForeignPragma lines multiline; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.ForeignPragma noRange (Ranged r1 "GHC") "x = 0\ny = 1\n")
  , Case "pragma-compile-empty"
      "CompilePragma textNonEmpty empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.CompilePragma noRange (Ranged r1 "GHC") (q "T") "")
  , Case "pragma-compile-nonempty"
      "CompilePragma textNonEmpty nonempty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.CompilePragma noRange (Ranged r1 "GHC") (q "T") "type T = Int")
  , Case "pragma-inline-true"
      "InlinePragma True; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.InlinePragma noRange True (q "f"))
  , Case "pragma-inline-false"
      "InlinePragma False; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.InlinePragma noRange False (q "f"))
  , Case "pragma-impossible-empty"
      "ImpossiblePragma strings empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.ImpossiblePragma noRange [])
  , Case "pragma-impossible-one"
      "ImpossiblePragma strings one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.ImpossiblePragma noRange ["here"])
  , Case "pragma-impossible-many"
      "ImpossiblePragma strings many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.ImpossiblePragma noRange ["here","there"])
  , Case "pragma-termination-nocheck"
      "TerminationCheckPragma nocheck; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.TerminationCheckPragma noRange (NoTerminationCheck))
  , Case "pragma-termination-nonterminating"
      "TerminationCheckPragma nonterminating; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.TerminationCheckPragma noRange (NonTerminating))
  , Case "pragma-termination-terminating"
      "TerminationCheckPragma terminating; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.TerminationCheckPragma noRange (Terminating))
  , Case "pragma-termination-measure"
      "TerminationCheckPragma measure; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.TerminationCheckPragma noRange (TerminationMeasure r1 (n "n")))
  , Case "pragma-warningonusage-empty"
      "WarningOnUsage text quoting empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.WarningOnUsage noRange (q "f") "")
  , Case "pragma-warningonusage-space"
      "WarningOnUsage text quoting space; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.WarningOnUsage noRange (q "f") "use f instead")
  , Case "pragma-warningonusage-escape"
      "WarningOnUsage text quoting escape; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.WarningOnUsage noRange (q "f") "quote \" and newline\n")
  , Case "pragma-warningonimport-empty"
      "WarningOnImport text quoting empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.WarningOnImport noRange "")
  , Case "pragma-warningonimport-space"
      "WarningOnImport text quoting space; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.WarningOnImport noRange "use f instead")
  , Case "pragma-warningonimport-escape"
      "WarningOnImport text quoting escape; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.WarningOnImport noRange "quote \" and newline\n")
  , Case "pragma-display"
      "DisplayPragma pattern/expression boundary; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.DisplayPragma noRange (C.AppP p (na p)) app)
  , Case "pragma-polarity-empty"
      "PolarityPragma occurrences empty; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.PolarityPragma noRange (n "f") [])
  , Case "pragma-polarity-one"
      "PolarityPragma occurrences one; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.PolarityPragma noRange (n "f") [Ranged noRange Unused])
  , Case "pragma-polarity-many"
      "PolarityPragma occurrences many; src/Render/Concrete.hs:674; Agda/Syntax/Concrete/Pretty.hs:556"
      (C.PolarityPragma noRange (n "f") [Ranged noRange Mixed,Ranged noRange JustNeg,Ranged noRange JustPos,Ranged noRange StrictPos,Ranged noRange GuardPos])
  , Case "name-plain"
      "Name one Id; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433"
      (n "x")
  , Case "name-operator"
      "Name holes at ends; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433"
      (parts [C.Hole,C.Id "+",C.Hole])
  , Case "name-mixfix"
      "Name interior holes; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433"
      (parts [C.Id "if",C.Hole,C.Id "then",C.Hole,C.Id "else",C.Hole])
  , Case "name-hole"
      "Name sole Hole; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433"
      (parts [C.Hole])
  , Case "name-noname"
      "NoName; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433"
      (anon)
  , Case "name-range"
      "Name actual range; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433"
      (setRange r1 (n "x"))
  , Case "name-out-of-scope"
      "Name scope metadata ignored; src/Render/Name.hs:18; Agda/Syntax/Concrete/Name.hs:433"
      (C.Name noRange C.NotInScope (L1.singleton (C.Id "x")))
  , Case "qname-simple"
      "QName; src/Render/Name.hs:22; Agda/Syntax/Concrete/Name.hs:441"
      (q "x")
  , Case "qname-qualified"
      "Qual named; src/Render/Name.hs:22; Agda/Syntax/Concrete/Name.hs:441"
      (C.Qual (n "M") (C.Qual (n "N") (q "x")))
  , Case "qname-anonymous"
      "Qual NoName omitted; src/Render/Name.hs:22; Agda/Syntax/Concrete/Name.hs:441"
      (C.Qual anon (q "x"))
  , Case "qname-hole-module"
      "Qual underscore Name omitted; src/Render/Name.hs:22; Agda/Syntax/Concrete/Name.hs:441"
      (C.Qual (parts [C.Hole]) (q "x"))
  , Case "qname-raw-underscore"
      "Qual raw Id underscore omitted; src/Render/Name.hs:22; Agda/Syntax/Concrete/Name.hs:441"
      (C.Qual (n "_") (q "x"))
  , Case "namepart-hole"
      "Hole; src/Render/Name.hs:13; Agda/Syntax/Concrete/Name.hs:437"
      (C.Hole)
  , Case "namepart-id"
      "Id; src/Render/Name.hs:13; Agda/Syntax/Concrete/Name.hs:437"
      (C.Id "x")
  , Case "literal-zero"
      "Literal zero; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitNat 0)
  , Case "literal-negative"
      "Literal negative; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitNat (-1))
  , Case "literal-large"
      "Literal large; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitNat 1234567890123456789012345678901234567890)
  , Case "literal-word-zero"
      "Literal word-zero; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitWord64 0)
  , Case "literal-word-max"
      "Literal word-max; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitWord64 18446744073709551615)
  , Case "literal-float-zero"
      "Literal float-zero; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitFloat 0)
  , Case "literal-float-negative-zero"
      "Literal float-negative-zero; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitFloat (-0.0))
  , Case "literal-float-integral"
      "Literal float-integral; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitFloat 42)
  , Case "literal-float-fraction"
      "Literal float-fraction; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitFloat 1.25)
  , Case "literal-float-negative"
      "Literal float-negative; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitFloat (-1.25))
  , Case "literal-float-small"
      "Literal float-small; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitFloat 1e-100)
  , Case "literal-float-large"
      "Literal float-large; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitFloat 1e100)
  , Case "literal-float-infinity"
      "Literal float-infinity; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitFloat (1/0))
  , Case "literal-float-negative-infinity"
      "Literal float-negative-infinity; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitFloat (-1/0))
  , Case "literal-float-nan"
      "Literal float-nan; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitFloat (0/0))
  , Case "literal-string-empty"
      "Literal string-empty; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitString "")
  , Case "literal-string-space"
      "Literal string-space; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitString "a b")
  , Case "literal-string-escape"
      "Literal string-escape; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitString "quote \" slash \\ newline\n tab\t nul\NUL")
  , Case "literal-string-unicode"
      "Literal string-unicode; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitString "λ→♭")
  , Case "literal-char-quote"
      "Literal char-quote; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitChar '\'')
  , Case "literal-char-doublequote"
      "Literal char-doublequote; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitChar '"' )
  , Case "literal-char-backslash"
      "Literal char-backslash; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitChar '\\')
  , Case "literal-char-control"
      "Literal char-control; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitChar '\n')
  , Case "literal-char-print"
      "Literal char-print; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitChar 'λ')
  , Case "literal-qname"
      "Literal qname; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitQName aq)
  , Case "literal-qname-renamed"
      "Literal qname-renamed; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitQName (A.QName (A.MName []) (aName { A.nameConcrete = n "renamed" })))
  , Case "literal-qname-qualified"
      "Literal qname-qualified; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitQName (A.QName (A.MName [aName,aName]) aName))
  , Case "literal-qname-anon-module"
      "Literal qname-anon-module; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitQName (A.QName (A.MName [aName { A.nameConcrete = anon }]) aName))
  , Case "literal-meta"
      "Literal meta; src/Render/Literal.hs:12; Agda/Syntax/Literal.hs:32"
      (LitMeta (TopLevelModuleName noRange (ModuleNameHash 0) (L1.singleton "M") False) (MetaId 3 (ModuleNameHash 7)))
  , Case "constraint-oftype"
      "OutputConstraint oftype; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (OfType x app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-justtype"
      "OutputConstraint justtype; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (JustType app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-justsort"
      "OutputConstraint justsort; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (JustSort app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-assign"
      "OutputConstraint assign; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (Assign x app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-typedassign"
      "OutputConstraint typedassign; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (TypedAssign x app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-emptytype"
      "OutputConstraint emptytype; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (IsEmptyType app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-sizeltsat"
      "OutputConstraint sizeltsat; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (SizeLtSat app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-resolveinstance"
      "OutputConstraint resolveinstance; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (ResolveInstanceOF aq :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-pts"
      "OutputConstraint pts; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (PTSInstance app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkfundef"
      "OutputConstraint checkfundef; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (PostponedCheckFunDef aq app (GenericException "ignored") :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checklock"
      "OutputConstraint checklock; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CheckLock app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-datasort"
      "OutputConstraint datasort; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (DataSort aq app :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpintype-cmpeq"
      "CmpInType comparison CmpEq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpInType CmpEq app x y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpintype-cmpleq"
      "CmpInType comparison CmpLeq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpInType CmpLeq app x y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmptypes-cmpeq"
      "CmpTypes comparison CmpEq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpTypes CmpEq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmptypes-cmpleq"
      "CmpTypes comparison CmpLeq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpTypes CmpLeq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmplevels-cmpeq"
      "CmpLevels comparison CmpEq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpLevels CmpEq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmplevels-cmpleq"
      "CmpLevels comparison CmpLeq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpLevels CmpLeq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpteles-cmpeq"
      "CmpTeles comparison CmpEq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpTeles CmpEq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpteles-cmpleq"
      "CmpTeles comparison CmpLeq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpTeles CmpLeq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpsorts-cmpeq"
      "CmpSorts comparison CmpEq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpSorts CmpEq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpsorts-cmpleq"
      "CmpSorts comparison CmpLeq; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpSorts CmpLeq app y :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpelim-empty"
      "CmpElim polarity and elimination lists empty; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpElim [] x [] [] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpelim-one"
      "CmpElim polarity and elimination lists one; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpElim [Covariant] x [x] [y] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-cmpelim-many"
      "CmpElim polarity and elimination lists many; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (CmpElim [Covariant,Contravariant,Invariant,Nonvariant] x [app,x] [y,app] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkargs-empty"
      "PostponedCheckArgs mparens: empty; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (PostponedCheckArgs x [] y z :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkargs-one"
      "PostponedCheckArgs mparens: one; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (PostponedCheckArgs x [x] y z :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkargs-many"
      "PostponedCheckArgs mparens: many; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (PostponedCheckArgs x [x,app,C.Lit noRange (LitString "a b")] y z :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkargs-newline"
      "PostponedCheckArgs mparens: newline; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (PostponedCheckArgs x [C.Underscore noRange (Just "a\nb")] y z :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-checkargs-tab"
      "PostponedCheckArgs mparens: tab; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (PostponedCheckArgs x [C.Underscore noRange (Just "a\tb")] y z :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-findinstance-empty"
      "FindInstanceOF candidates empty; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (FindInstanceOF x y [] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-findinstance-one"
      "FindInstanceOF candidates one; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (FindInstanceOF x y [(x,app,y)] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-findinstance-many"
      "FindInstanceOF candidates many; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540"
      (FindInstanceOF x y [(x,app,y),(y,x,app)] :: OutputConstraint C.Expr C.Expr)
  , Case "constraint-usable-default"
      "UsableAtMod verbalize modality default; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-default"
      "Modality component composition default; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (defaultModality)
  , Case "constraint-usable-check-default"
      "UsableAtMod verbalize modality check-default; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (defaultCheckModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-check-default"
      "Modality component composition check-default; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (defaultCheckModality)
  , Case "constraint-usable-all"
      "UsableAtMod verbalize modality all; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (Modality irrelevant (Quantity0 Q0Inferred) Sharp (withStandardLock Negative)) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-all"
      "Modality component composition all; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (Modality irrelevant (Quantity0 Q0Inferred) Sharp (withStandardLock Negative))
  , Case "constraint-usable-rel-rel-inferred"
      "UsableAtMod verbalize modality rel-rel-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setRelevance (Relevant ORelInferred) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-rel-inferred"
      "Modality component composition rel-rel-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setRelevance (Relevant ORelInferred) defaultModality)
  , Case "constraint-usable-rel-rel-explicit"
      "UsableAtMod verbalize modality rel-rel-explicit; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setRelevance (Relevant (ORelRelevant noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-rel-explicit"
      "Modality component composition rel-rel-explicit; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setRelevance (Relevant (ORelRelevant noRange)) defaultModality)
  , Case "constraint-usable-rel-irr-inferred"
      "UsableAtMod verbalize modality rel-irr-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setRelevance (Irrelevant OIrrInferred) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-irr-inferred"
      "Modality component composition rel-irr-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setRelevance (Irrelevant OIrrInferred) defaultModality)
  , Case "constraint-usable-rel-irr-dot"
      "UsableAtMod verbalize modality rel-irr-dot; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setRelevance (Irrelevant (OIrrDot noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-irr-dot"
      "Modality component composition rel-irr-dot; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setRelevance (Irrelevant (OIrrDot noRange)) defaultModality)
  , Case "constraint-usable-rel-irr-short"
      "UsableAtMod verbalize modality rel-irr-short; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setRelevance (Irrelevant (OIrrIrr noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-irr-short"
      "Modality component composition rel-irr-short; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setRelevance (Irrelevant (OIrrIrr noRange)) defaultModality)
  , Case "constraint-usable-rel-irr-long"
      "UsableAtMod verbalize modality rel-irr-long; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-irr-long"
      "Modality component composition rel-irr-long; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setRelevance (Irrelevant (OIrrIrrelevant noRange)) defaultModality)
  , Case "constraint-usable-rel-shape-inferred"
      "UsableAtMod verbalize modality rel-shape-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setRelevance (ShapeIrrelevant OShIrrInferred) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-shape-inferred"
      "Modality component composition rel-shape-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setRelevance (ShapeIrrelevant OShIrrInferred) defaultModality)
  , Case "constraint-usable-rel-shape-dots"
      "UsableAtMod verbalize modality rel-shape-dots; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-shape-dots"
      "Modality component composition rel-shape-dots; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setRelevance (ShapeIrrelevant (OShIrrDotDot noRange)) defaultModality)
  , Case "constraint-usable-rel-shape-short"
      "UsableAtMod verbalize modality rel-shape-short; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-shape-short"
      "Modality component composition rel-shape-short; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setRelevance (ShapeIrrelevant (OShIrrShIrr noRange)) defaultModality)
  , Case "constraint-usable-rel-shape-long"
      "UsableAtMod verbalize modality rel-shape-long; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-rel-shape-long"
      "Modality component composition rel-shape-long; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setRelevance (ShapeIrrelevant (OShIrrShapeIrrelevant noRange)) defaultModality)
  , Case "constraint-usable-q-zero-inferred"
      "UsableAtMod verbalize modality q-zero-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setQuantity (Quantity0 Q0Inferred) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-zero-inferred"
      "Modality component composition q-zero-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setQuantity (Quantity0 Q0Inferred) defaultModality)
  , Case "constraint-usable-q-zero"
      "UsableAtMod verbalize modality q-zero; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setQuantity (Quantity0 (Q0 noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-zero"
      "Modality component composition q-zero; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setQuantity (Quantity0 (Q0 noRange)) defaultModality)
  , Case "constraint-usable-q-erased"
      "UsableAtMod verbalize modality q-erased; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setQuantity (Quantity0 (Q0Erased noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-erased"
      "Modality component composition q-erased; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setQuantity (Quantity0 (Q0Erased noRange)) defaultModality)
  , Case "constraint-usable-q-one-inferred"
      "UsableAtMod verbalize modality q-one-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setQuantity (Quantity1 Q1Inferred) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-one-inferred"
      "Modality component composition q-one-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setQuantity (Quantity1 Q1Inferred) defaultModality)
  , Case "constraint-usable-q-one"
      "UsableAtMod verbalize modality q-one; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setQuantity (Quantity1 (Q1 noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-one"
      "Modality component composition q-one; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setQuantity (Quantity1 (Q1 noRange)) defaultModality)
  , Case "constraint-usable-q-linear"
      "UsableAtMod verbalize modality q-linear; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setQuantity (Quantity1 (Q1Linear noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-linear"
      "Modality component composition q-linear; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setQuantity (Quantity1 (Q1Linear noRange)) defaultModality)
  , Case "constraint-usable-q-omega-inferred"
      "UsableAtMod verbalize modality q-omega-inferred; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setQuantity (Quantityω QωInferred) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-omega-inferred"
      "Modality component composition q-omega-inferred; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setQuantity (Quantityω QωInferred) defaultModality)
  , Case "constraint-usable-q-omega"
      "UsableAtMod verbalize modality q-omega; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setQuantity (Quantityω (Qω noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-omega"
      "Modality component composition q-omega; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setQuantity (Quantityω (Qω noRange)) defaultModality)
  , Case "constraint-usable-q-plenty"
      "UsableAtMod verbalize modality q-plenty; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setQuantity (Quantityω (QωPlenty noRange)) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-q-plenty"
      "Modality component composition q-plenty; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setQuantity (Quantityω (QωPlenty noRange)) defaultModality)
  , Case "constraint-usable-coh-flat"
      "UsableAtMod verbalize modality coh-flat; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setCohesion Flat defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-coh-flat"
      "Modality component composition coh-flat; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setCohesion Flat defaultModality)
  , Case "constraint-usable-coh-continuous"
      "UsableAtMod verbalize modality coh-continuous; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setCohesion Continuous defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-coh-continuous"
      "Modality component composition coh-continuous; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setCohesion Continuous defaultModality)
  , Case "constraint-usable-coh-sharp"
      "UsableAtMod verbalize modality coh-sharp; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setCohesion Sharp defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-coh-sharp"
      "Modality component composition coh-sharp; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setCohesion Sharp defaultModality)
  , Case "constraint-usable-coh-squash"
      "UsableAtMod verbalize modality coh-squash; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setCohesion Squash defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-coh-squash"
      "Modality component composition coh-squash; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setCohesion Squash defaultModality)
  , Case "constraint-usable-pol-unused"
      "UsableAtMod verbalize modality pol-unused; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setModalPolarity (withStandardLock UnusedPolarity) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-pol-unused"
      "Modality component composition pol-unused; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setModalPolarity (withStandardLock UnusedPolarity) defaultModality)
  , Case "constraint-usable-pol-strict-positive"
      "UsableAtMod verbalize modality pol-strict-positive; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setModalPolarity (withStandardLock StrictlyPositive) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-pol-strict-positive"
      "Modality component composition pol-strict-positive; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setModalPolarity (withStandardLock StrictlyPositive) defaultModality)
  , Case "constraint-usable-pol-positive"
      "UsableAtMod verbalize modality pol-positive; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setModalPolarity (withStandardLock Positive) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-pol-positive"
      "Modality component composition pol-positive; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setModalPolarity (withStandardLock Positive) defaultModality)
  , Case "constraint-usable-pol-negative"
      "UsableAtMod verbalize modality pol-negative; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setModalPolarity (withStandardLock Negative) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-pol-negative"
      "Modality component composition pol-negative; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setModalPolarity (withStandardLock Negative) defaultModality)
  , Case "constraint-usable-pol-mixed"
      "UsableAtMod verbalize modality pol-mixed; src/Render/Interaction.hs:52; Agda/Interaction/BasicOps.hs:540; Agda/TypeChecking/Errors.hs:2287; Agda/TypeChecking/Errors.hs:2317"
      (UsableAtMod (setModalPolarity (withStandardLock MixedPolarity) defaultModality) app :: OutputConstraint C.Expr C.Expr)
  , Case "modality-pol-mixed"
      "Modality component composition pol-mixed; src/Render/Concrete.hs:43; Agda/Syntax/Common.hs:784"
      (setModalPolarity (withStandardLock MixedPolarity) defaultModality)
  , Case "outputform-unblocked-none-norange"
      "OutputForm unblocked; problem ids none; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm noRange [] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-unblocked-none-range"
      "OutputForm unblocked; problem ids none; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm r1 [] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-unblocked-one-norange"
      "OutputForm unblocked; problem ids one; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm noRange [ProblemId 1] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-unblocked-one-range"
      "OutputForm unblocked; problem ids one; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm r1 [ProblemId 1] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-unblocked-many-norange"
      "OutputForm unblocked; problem ids many; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm noRange [ProblemId 1,ProblemId 2] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-unblocked-many-range"
      "OutputForm unblocked; problem ids many; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm r1 [ProblemId 1,ProblemId 2] (UnblockOnAll Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-none-norange"
      "OutputForm stuck; problem ids none; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm noRange [] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-none-range"
      "OutputForm stuck; problem ids none; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm r1 [] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-one-norange"
      "OutputForm stuck; problem ids one; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm noRange [ProblemId 1] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-one-range"
      "OutputForm stuck; problem ids one; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm r1 [ProblemId 1] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-many-norange"
      "OutputForm stuck; problem ids many; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm noRange [ProblemId 1,ProblemId 2] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-stuck-many-range"
      "OutputForm stuck; problem ids many; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm r1 [ProblemId 1,ProblemId 2] (UnblockOnAny Set.empty) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-none-norange"
      "OutputForm blocked; problem ids none; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm noRange [] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-none-range"
      "OutputForm blocked; problem ids none; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm r1 [] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-one-norange"
      "OutputForm blocked; problem ids one; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm noRange [ProblemId 1] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-one-range"
      "OutputForm blocked; problem ids one; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm r1 [ProblemId 1] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-many-norange"
      "OutputForm blocked; problem ids many; norange; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm noRange [ProblemId 1,ProblemId 2] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocked-many-range"
      "OutputForm blocked; problem ids many; range; comma/parensNonEmpty; src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm r1 [ProblemId 1,ProblemId 2] (UnblockOnMeta (MetaId 1 (ModuleNameHash 0))) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocker-all"
      "nonempty all blocker forwarded to internal renderer (not an Internal root); src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm r2 [ProblemId 3] (UnblockOnAll (Set.fromList [UnblockOnMeta (MetaId 1 (ModuleNameHash 0)),UnblockOnProblem (ProblemId 2)])) oc :: OutputForm C.Expr C.Expr)
  , Case "outputform-blocker-any"
      "nonempty any blocker forwarded to internal renderer (not an Internal root); src/Render/Interaction.hs:25; Agda/Interaction/BasicOps.hs:520"
      (OutputForm r2 [ProblemId 3] (UnblockOnAny (Set.singleton (UnblockOnDef aq))) oc :: OutputForm C.Expr C.Expr)
  , Case "ipface-empty"
      "IPFace equations comma-separated empty; src/Render/Interaction.hs:129; Agda/Interaction/BasicOps.hs:633"
      (IPFace' [] app)
  , Case "ipface-one"
      "IPFace equations comma-separated one; src/Render/Interaction.hs:129; Agda/Interaction/BasicOps.hs:633"
      (IPFace' [(x,y)] app)
  , Case "ipface-many"
      "IPFace equations comma-separated many; src/Render/Interaction.hs:129; Agda/Interaction/BasicOps.hs:633"
      (IPFace' [(x,y),(app,z)] app)
  , Case "position-withoutfile"
      "Position withoutfile line/column separator; src/Render/Position.hs:20; Agda/Syntax/Common/Pretty.hs:161"
      (Pn Strict.Nothing 8 2 4 :: Position)
  , Case "position-withfile"
      "Position withfile line/column separator; src/Render/Position.hs:20; Agda/Syntax/Common/Pretty.hs:161"
      (Pn (Strict.Just rf) 8 2 4)
  , Case "position-unit"
      "PositionWithoutFile line/column separator; src/Render/Position.hs:25; Agda/Syntax/Common/Pretty.hs:166"
      (Pn () 8 2 4)
  , Case "interval-unit-empty"
      "prettyInterval empty; src/Render/Position.hs:28; Agda/Syntax/Common/Pretty.hs:169"
      (Interval () (Pn () 1 1 1) (Pn () 1 1 1))
  , Case "interval-none-empty"
      "interval file prefix none / empty; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186"
      (Interval (Strict.Nothing) (Pn () 1 1 1) (Pn () 1 1 1) :: Interval)
  , Case "range-none-empty"
      "rangeToIntervalWithFile Just / none / empty; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190"
      (intervalToRange (Strict.Nothing) (Interval () (Pn () 1 1 1) (Pn () 1 1 1)) :: Range)
  , Case "interval-file-empty"
      "interval file prefix file / empty; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186"
      (Interval (Strict.Just rf) (Pn () 1 1 1) (Pn () 1 1 1) :: Interval)
  , Case "range-file-empty"
      "rangeToIntervalWithFile Just / file / empty; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190"
      (intervalToRange (Strict.Just rf) (Interval () (Pn () 1 1 1) (Pn () 1 1 1)) :: Range)
  , Case "interval-unit-same-line"
      "prettyInterval same-line; src/Render/Position.hs:28; Agda/Syntax/Common/Pretty.hs:169"
      (Interval () (Pn () 1 1 1) (Pn () 4 1 4))
  , Case "interval-none-same-line"
      "interval file prefix none / same-line; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186"
      (Interval (Strict.Nothing) (Pn () 1 1 1) (Pn () 4 1 4) :: Interval)
  , Case "range-none-same-line"
      "rangeToIntervalWithFile Just / none / same-line; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190"
      (intervalToRange (Strict.Nothing) (Interval () (Pn () 1 1 1) (Pn () 4 1 4)) :: Range)
  , Case "interval-file-same-line"
      "interval file prefix file / same-line; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186"
      (Interval (Strict.Just rf) (Pn () 1 1 1) (Pn () 4 1 4) :: Interval)
  , Case "range-file-same-line"
      "rangeToIntervalWithFile Just / file / same-line; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190"
      (intervalToRange (Strict.Just rf) (Interval () (Pn () 1 1 1) (Pn () 4 1 4)) :: Range)
  , Case "interval-unit-multiline"
      "prettyInterval multiline; src/Render/Position.hs:28; Agda/Syntax/Common/Pretty.hs:169"
      (Interval () (Pn () 1 1 1) (Pn () 8 2 4))
  , Case "interval-none-multiline"
      "interval file prefix none / multiline; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186"
      (Interval (Strict.Nothing) (Pn () 1 1 1) (Pn () 8 2 4) :: Interval)
  , Case "range-none-multiline"
      "rangeToIntervalWithFile Just / none / multiline; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190"
      (intervalToRange (Strict.Nothing) (Interval () (Pn () 1 1 1) (Pn () 8 2 4)) :: Range)
  , Case "interval-file-multiline"
      "interval file prefix file / multiline; src/Render/Position.hs:57; Agda/Syntax/Common/Pretty.hs:186"
      (Interval (Strict.Just rf) (Pn () 1 1 1) (Pn () 8 2 4) :: Interval)
  , Case "range-file-multiline"
      "rangeToIntervalWithFile Just / file / multiline; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190"
      (intervalToRange (Strict.Just rf) (Interval () (Pn () 1 1 1) (Pn () 8 2 4)) :: Range)
  , Case "range-none"
      "rangeToIntervalWithFile Nothing; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190"
      (noRange :: Range)
  , Case "range-disjoint"
      "Range multiple intervals collapsed to covering interval; src/Render/Position.hs:74; Agda/Syntax/Common/Pretty.hs:190"
      (r1 <> r2)
  , Case "rangefile"
      "RangeFile forwards absolute path; src/Render/Position.hs:15; Agda/Syntax/Common/Pretty.hs:155"
      (rf)
  , Case "absolute-path"
      "AbsolutePath; src/Render/Position.hs:12; Agda/Syntax/Common/Pretty.hs:152"
      (path)
  , Case "nameid-zero"
      "NameId zero; src/Render/Common.hs:54; Agda/Syntax/Common.hs:3531"
      (NameId 0 (ModuleNameHash 0))
  , Case "nameid-nonzero"
      "NameId nonzero; src/Render/Common.hs:54; Agda/Syntax/Common.hs:3531"
      (NameId 12 (ModuleNameHash 34))
  , Case "metaid"
      "MetaId module hash; src/Render/Common.hs:58; Agda/Syntax/Common.hs:3561"
      (MetaId 12 (ModuleNameHash 34))
  , Case "interactionid"
      "InteractionId index; src/Render/Concrete.hs:67; Agda/Syntax/Common.hs:3687"
      (InteractionId 17)
  , Case "namedmeta-empty"
      "NamedMeta prefix empty; src/Render/TypeChecking.hs:10; Agda/TypeChecking/Monad/Base.hs:2146"
      (NamedMeta "" (MetaId 12 (ModuleNameHash 34)))
  , Case "namedmeta-underscore"
      "NamedMeta prefix underscore; src/Render/TypeChecking.hs:10; Agda/TypeChecking/Monad/Base.hs:2146"
      (NamedMeta "_" (MetaId 12 (ModuleNameHash 34)))
  , Case "namedmeta-named"
      "NamedMeta prefix named; src/Render/TypeChecking.hs:10; Agda/TypeChecking/Monad/Base.hs:2146"
      (NamedMeta "goal" (MetaId 12 (ModuleNameHash 34)))
  , Case "comparison-cmpeq"
      "constructor CmpEq; src/Render/TypeChecking.hs:28; Agda/TypeChecking/Monad/Base.hs:1812"
      (CmpEq)
  , Case "comparison-cmpleq"
      "constructor CmpLeq; src/Render/TypeChecking.hs:28; Agda/TypeChecking/Monad/Base.hs:1812"
      (CmpLeq)
  , Case "polarity-covariant"
      "constructor Covariant; src/Render/TypeChecking.hs:32; Agda/TypeChecking/Monad/Base.hs:2689"
      (Covariant)
  , Case "polarity-contravariant"
      "constructor Contravariant; src/Render/TypeChecking.hs:32; Agda/TypeChecking/Monad/Base.hs:2689"
      (Contravariant)
  , Case "polarity-invariant"
      "constructor Invariant; src/Render/TypeChecking.hs:32; Agda/TypeChecking/Monad/Base.hs:2689"
      (Invariant)
  , Case "polarity-nonvariant"
      "constructor Nonvariant; src/Render/TypeChecking.hs:32; Agda/TypeChecking/Monad/Base.hs:2689"
      (Nonvariant)
  , Case "occurrence-unused"
      "constructor Unused; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40"
      (Unused)
  , Case "occurrence-mixed"
      "constructor Mixed; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40"
      (Mixed)
  , Case "occurrence-justneg"
      "constructor JustNeg; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40"
      (JustNeg)
  , Case "occurrence-justpos"
      "constructor JustPos; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40"
      (JustPos)
  , Case "occurrence-strictpos"
      "constructor StrictPos; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40"
      (StrictPos)
  , Case "occurrence-guardpos"
      "constructor GuardPos; src/Render/TypeChecking.hs:15; Agda/TypeChecking/Positivity/Occurrence.hs:40"
      (GuardPos)
  , Case "problemid"
      "ProblemId numeric; src/Render/TypeChecking.hs:25; Agda/Syntax/Common.hs:3602"
      (ProblemId 17)
  , Case "list-expr-empty"
      "generic list with C.Expr prettyList / empty; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129"
      ([] :: [C.Expr])
  , Case "list-expr-one"
      "generic list with C.Expr prettyList / one; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129"
      ([x] :: [C.Expr])
  , Case "list-expr-many"
      "generic list with C.Expr prettyList / many; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129"
      ([x,app] :: [C.Expr])
  , Case "list-pattern-empty"
      "generic list with C.Pattern prettyList / empty; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129"
      ([] :: [C.Pattern])
  , Case "list-pattern-one"
      "generic list with C.Pattern prettyList / one; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129"
      ([p] :: [C.Pattern])
  , Case "list-pattern-many"
      "generic list with C.Pattern prettyList / many; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129"
      ([p,p] :: [C.Pattern])
  , Case "list-notationpart-empty"
      "generic list with NotationPart prettyList / empty; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129"
      ([] :: [NotationPart])
  , Case "list-notationpart-one"
      "generic list with NotationPart prettyList / one; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129"
      ([IdPart (Ranged noRange "a")] :: [NotationPart])
  , Case "list-notationpart-many"
      "generic list with NotationPart prettyList / many; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129"
      ([IdPart (Ranged noRange "a"),HolePart noRange (na (Ranged noRange 0))] :: [NotationPart])
  , Case "list1-minimum"
      "generic List1 minimum; src/Render/Class.hs:90; Agda/Syntax/Common/Pretty.hs:132"
      (L1.singleton x)
  , Case "list1-many"
      "generic List1 several; src/Render/Class.hs:90; Agda/Syntax/Common/Pretty.hs:132"
      (L1.fromList [x,app,y] :: L1.List1 C.Expr)
  , Case "list2-minimum"
      "generic List2 minimum; src/Render/Class.hs:93; Agda/Syntax/Common/Pretty.hs:135"
      (L2.List2 x y [])
  , Case "list2-many"
      "generic List2 several; src/Render/Class.hs:93; Agda/Syntax/Common/Pretty.hs:135"
      (L2.List2 x y [app])
  , Case "maybe-nothing"
      "Maybe nothing; src/Render/Class.hs:83; Agda/Syntax/Common/Pretty.hs:121"
      (Nothing :: Maybe C.Expr)
  , Case "maybe-just"
      "Maybe just; src/Render/Class.hs:83; Agda/Syntax/Common/Pretty.hs:121"
      (Just app)
  , Case "either-left"
      "Either Left field assignment; src/Render/Concrete.hs:171; Agda/Syntax/Concrete/Pretty.hs:204"
      (Left (C.FieldAssignment (n "f") app) :: C.RecordAssignment)
  , Case "either-right"
      "Either Right module assignment; src/Render/Concrete.hs:171; Agda/Syntax/Concrete/Pretty.hs:204"
      (Right (C.ModuleAssignment (q "M") [] imp) :: C.RecordAssignment)
  , Case "text-empty"
      "Text primitive empty; src/Render/Class.hs:77; Agda/Syntax/Common/Pretty.hs:99"
      (Text.empty)
  , Case "text-space"
      "Text primitive space; src/Render/Class.hs:77; Agda/Syntax/Common/Pretty.hs:99"
      (Text.pack "a b")
  , Case "text-escape"
      "Text primitive escape; src/Render/Class.hs:77; Agda/Syntax/Common/Pretty.hs:99"
      (Text.pack "a\nb")
  , Case "abstract-name"
      "abstract Name concrete spelling; src/Render/Name.hs:31; Agda/Syntax/Abstract/Name.hs:655"
      (aName)
  , Case "abstract-name-renamed"
      "abstract Name uses concrete spelling even when canonical differs; src/Render/Name.hs:31; Agda/Syntax/Abstract/Name.hs:655"
      (aName { A.nameConcrete = n "renamed" })
  , Case "abstract-qname"
      "abstract QName unqualified; src/Render/Name.hs:34; Agda/Syntax/Abstract/Name.hs:661"
      (aq)
  , Case "abstract-qname-renamed"
      "abstract QName canonical spelling in Pretty versus concrete spelling in Render; src/Render/Name.hs:34; Agda/Syntax/Abstract/Name.hs:661"
      (A.QName (A.MName []) (aName { A.nameConcrete = n "renamed" }))
  , Case "abstract-qname-qualified"
      "abstract QName module list; src/Render/Name.hs:34; Agda/Syntax/Abstract/Name.hs:661"
      (A.QName (A.MName [aName,aName]) aName)
  , Case "int-negative"
      "primitive Int negative; src/Render/Class.hs:62; Agda/Syntax/Common/Pretty.hs:93"
      ((-1) :: Int)
  , Case "int32-minimum"
      "primitive Int32 minimum; src/Render/Class.hs:65; Agda/Syntax/Common/Pretty.hs:94"
      ((-2147483648) :: Int32)
  , Case "word32-maximum"
      "primitive Word32 maximum; src/Render/Class.hs:68; Agda/Syntax/Common/Pretty.hs:96"
      (4294967295 :: Word32)
  , Case "integer-large"
      "primitive Integer large; src/Render/Class.hs:71; Agda/Syntax/Common/Pretty.hs:95"
      (123456789012345678901234567890 :: Integer)
  , Case "bool-false"
      "primitive Bool false; src/Render/Class.hs:74; Agda/Syntax/Common/Pretty.hs:92"
      (False)
  , Case "bool-true"
      "primitive Bool true; src/Render/Class.hs:74; Agda/Syntax/Common/Pretty.hs:92"
      (True)
  , Case "doc-empty"
      "primitive Doc empty; src/Render/Class.hs:80; Agda/Syntax/Common/Pretty.hs:109"
      (mempty :: PP.Doc)
  , Case "doc-nonempty"
      "primitive Doc nonempty; src/Render/Class.hs:80; Agda/Syntax/Common/Pretty.hs:109"
      (PP.text "a b")
  , Case "cputime-negative"
      "CPUTime millisecond truncation / thousands separators negative; src/Render/Utils.hs:10; Agda/Utils/Time.hs:46"
      (CPUTime (-1))
  , Case "cputime-zero"
      "CPUTime millisecond truncation / thousands separators zero; src/Render/Utils.hs:10; Agda/Utils/Time.hs:46"
      (CPUTime (0))
  , Case "cputime-under-group"
      "CPUTime millisecond truncation / thousands separators under-group; src/Render/Utils.hs:10; Agda/Utils/Time.hs:46"
      (CPUTime (999000000000))
  , Case "cputime-group"
      "CPUTime millisecond truncation / thousands separators group; src/Render/Utils.hs:10; Agda/Utils/Time.hs:46"
      (CPUTime (1000000000000))
  , Case "cputime-groups"
      "CPUTime millisecond truncation / thousands separators groups; src/Render/Utils.hs:10; Agda/Utils/Time.hs:46"
      (CPUTime (1000000000000000))
  , Case "expr-section-beginning-before"
      "operator merge/qualification boundary beginning-before; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange (C.QName (parts [C.Id "if",C.Hole,C.Id "then"])) amb (L1.fromList [na (Placeholder Beginning)]))
  , Case "expr-section-beginning-before-noafter"
      "operator merge/qualification boundary beginning-before-noafter; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange (C.QName (parts [C.Id "prefix",C.Hole])) amb (L1.fromList [na (Placeholder Beginning)]))
  , Case "expr-section-qualified-prefix"
      "operator merge/qualification boundary qualified-prefix; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange (C.Qual (n "M") (C.QName (parts [C.Id "prefix",C.Hole]))) amb (L1.fromList [opArg app]))
  , Case "expr-section-hidden-placeholder"
      "operator merge/qualification boundary hidden-placeholder; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131; src/Render/Concrete.hs:872; Agda/Syntax/Concrete/Pretty.hs:622"
      (C.OpApp noRange op amb (L1.fromList [arg Hidden (named "a" (Placeholder Beginning)),opArg y]))
  , Case "expr-knownident-aspect"
      "KnownIdent nonempty aspect; src/Render/Concrete.hs:73; Agda/Syntax/Concrete/Pretty.hs:131"
      (C.KnownIdent asp (q "f"))
  , Case "tbind-meta-attributes"
      "anonymous meta domain takes NamedBinding attributes, not typed helpers; src/Render/Concrete.hs:283; Agda/Syntax/Concrete/Pretty.hs:276"
      (C.TBind noRange (L1.singleton (Arg (setLock (IsLock LockOLock) (setModalPolarity (withStandardLock Negative) defaultArgInfo)) (Named Nothing (C.Binder Nothing UserBinderName ((bn "x") { C.bnameTactic = tac, C.bnameIsFinite = True }))))) meta)
  , Case "decl-record-erased-anonymous"
      "renderErased suppresses quantity on underscore; Agda does not; src/Render/Concrete.hs:405; Agda/Syntax/Concrete/Pretty.hs:381"
      (C.Record noRange (Erased Q0Inferred) anon [] [] x [])
  , Case "list-declaration-empty"
      "Declaration prettyList is vertical; generic Render list empty; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129; Agda/Syntax/Concrete/Pretty.hs:382"
      ([] :: [C.Declaration])
  , Case "list-declaration-one"
      "Declaration prettyList is vertical; generic Render list one; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129; Agda/Syntax/Concrete/Pretty.hs:382"
      ([sig] :: [C.Declaration])
  , Case "list-declaration-many"
      "Declaration prettyList is vertical; generic Render list many; src/Render/Class.hs:87; Agda/Syntax/Common/Pretty.hs:129; Agda/Syntax/Concrete/Pretty.hs:382"
      ([sig,sig] :: [C.Declaration])
  ]
#endif
