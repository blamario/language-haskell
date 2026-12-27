{-# LANGUAGE DataKinds, FlexibleContexts, FlexibleInstances, MultiParamTypeClasses, OverloadedRecordDot,
             OverloadedStrings, QuantifiedConstraints, ScopedTypeVariables, TypeApplications, TypeFamilies,
             TypeOperators, UndecidableInstances #-}

-- | Tests of 'Language.Haskell.TypeSystem', the type checker and inferencer.
--
-- Every test states the type the checker /ought/ to infer. The tests whose expectation the checker does not meet yet
-- are declared with 'brokenExpression' instead of 'expression'; such a test fails if the checker ever starts meeting
-- the expectation, which is the signal to promote it to a regular test.

module Main where

import Control.Applicative (ZipList(ZipList))
import Control.Exception (SomeException, evaluate, try)
import Data.Functor.Compose (Compose, getCompose)
import Data.Functor.Identity (Identity(Identity))
import qualified Data.List as List
import qualified Data.List.NonEmpty as NonEmpty
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Monoid.Instances.PrefixMemory (content)
import Data.Monoid.Textual (fromText)
import Data.Ord (Down)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.ZipNonEmpty (ZipNonEmpty(ZipNonEmpty))
import Test.Tasty (TestTree, defaultMain, localOption, mkTimeout, testGroup)
import Test.Tasty.HUnit (assertEqual, assertFailure, testCase)
import Text.Grampa (ParseResults, failureDescription, parseComplete)

import qualified Transformation.Full as Full
import qualified Transformation.Rank2 as Rank2

import qualified Language.Haskell as Haskell
import Language.Haskell (Input, Parsed, Placed)
import qualified Language.Haskell.Binder as Binder
import qualified Language.Haskell.Extensions as Extensions
import qualified Language.Haskell.Extensions.Abstract as Abstract
import qualified Language.Haskell.Extensions.AST as AST
import Language.Haskell.Extensions.AST (Language)
import qualified Language.Haskell.Extensions.Grammar as Grammar
import qualified Language.Haskell.Grammar as Report (HaskellGrammar(expression))
import qualified Language.Haskell.Reserializer as Reserializer
import qualified Language.Haskell.Template as Template
import qualified Language.Haskell.TypeSystem as TypeSystem
import qualified Language.Haskell.TypeSystem.Constraints as Constraints
import qualified Language.Haskell.TypeSystem.Type as Type
import Language.Haskell.TypeSystem.Type (substituteTypeVariables)

main :: IO ()
main = do
   predefinedModules <- Haskell.predefinedModuleBindings
   preludeBindings <- Haskell.preludeBindings
   defaultMain $ localOption (mkTimeout 10_000_000) $ testGroup "type system" $
      testGroup "substitution" substitutionTests
      : testGroup "constraint discharge" dischargeTests
      : testGroup "declarations" (declarationTests $ inferModule predefinedModules preludeBindings)
      : expressionTests (inferExpression predefinedModules preludeBindings)

-- * Tests of the type variable substitution underlying the constraint solver

substitutionTests :: [TestTree]
substitutionTests = [
   substitution "a bare variable" [("a", char)] (var "a") "Char",
   substitution "a variable the map does not bind" [("b", char)] (var "a") "a",
   substitution "inside a function type" [("a", char)] (var "a" --> var "a") "Char -> Char",
   substitution "inside a list type" [("a", char)] (listOf $ var "a") "[Char]",
   substitution "inside a tuple type" [("a", char), ("b", int)] (tupleOf [var "a", var "b"])
      "(Char, Int)",
   substitution "inside a type application" [("a", char)] (applyTo (var "f") (var "a")) "f Char",
   substitution "chained through another variable" [("a", listOf $ var "b"), ("b", char)] (var "a")
      "[Char]",
   substitution "cyclic, left in place rather than diverging" [("a", listOf $ var "a")] (var "a") "[a]",
   substitution "not applied to a variable bound by a forall" [("a", char)] (quantify ["a"] $ var "a" --> var "a")
      "forall a . a -> a",
   substitution "applied to a variable free under a forall" [("b", char)] (quantify ["a"] $ var "a" --> var "b")
      "forall a . a -> Char"]

substitution :: String -> [(Text, Ty)] -> Ty -> Expectation -> TestTree
substitution name bindings subject expected = testCase name $ do
   let substituted = Template.showViaTH $ Type.toSyntax
                     $ substituteTypeVariables (Map.fromList [(Abstract.name v, t) | (v, t) <- bindings]) subject
   if substituted == expected then pure ()
   else assertFailure ("expected " <> show expected <> ", substituted into " <> show substituted)

-- * Tests of the constraint solver's discharge of the wanted class constraints
--
-- The expression tests below reach the solver with no given constraints at all, so what a given constraint
-- discharges is tested here directly.

dischargeTests :: [TestTree]
dischargeTests = [
   discharge "a given constraint discharges the wanted one it repeats"
      [eq "a"] [eq "a"] [],
   discharge "a given constraint discharges a wanted superclass of itself"
      [ord "a"] [eq "a"] [],
   discharge "a given constraint discharges no wanted one it does not entail"
      [showable "a"] [eq "a"] [eq "a"],
   discharge "a given constraint discharges nothing on another type"
      [eq "b"] [eq "a"] [eq "a"],
   discharge "a wanted constraint another wanted one entails is left out"
      [] [eq "a", ord "a"] [ord "a"],
   discharge "a wanted constraint on another type stands on its own"
      [] [eq "b", ord "a"] [eq "b", ord "a"],
   discharge "an instance discharges a wanted constraint on the type its head matches, leaving its own context"
      [] [classConstraint "Show" (listOf $ var "a")] [showable "a"],
   discharge "no instance is applied to a type the inference has not pinned down"
      [] [Type.ClassConstraint (preludeClassName "Num") (var "a")]
         [Type.ClassConstraint (preludeClassName "Num") (var "a")]]
   where eq = classConstraint "Eq" . var
         ord = classConstraint "Ord" . var
         showable = classConstraint "Show" . var

-- | Checks which of the wanted constraints the solver leaves for the caller to generalize over, given the others
-- and the classes and instances of the test environment.
discharge :: String -> [Type.TyConstraint Language] -> [Type.TyConstraint Language]
          -> [Type.TyConstraint Language] -> TestTree
discharge name given wanted expected = testCase name $ assertEqual name expected residualContext
   where residualContext = fst $ Constraints.toContext residual
         (residual, _bindings, _mismatches) =
            Constraints.simplify global (Constraints.fromContext given) (Constraints.fromContext wanted)
         global :: Constraints.DefaultConstraints Language ()
         global = Constraints.fromInstances testInstances <> Constraints.fromSuperclasses testClasses

-- * Tests of what a module's own declarations tell the constraint solver
--
-- These modules declare the classes and instances they rely on, because what a module imports contributes no
-- types yet. Every type in them is a variable or a list, as a data declaration would need a rule the checker
-- does not have.

declarationTests :: ([Text] -> IO String) -> [TestTree]
declarationTests infer = [
   declarations infer "a wanted constraint the declared context gives"
      ["tally :: Eq a => a -> a", "tally x = x",
       "f :: Eq a => a -> a", "f x = tally x"]
      "f, tally",
   declarations infer "a wanted constraint no declared context gives"
      ["tally :: Eq a => a -> a", "tally x = x",
       "f :: a -> a", "f x = tally x"]
      typeError,
   declarations infer "a wanted constraint the superclass of the declared context gives"
      ["class Eq a", "class Eq a => Ord a",
       "tally :: Eq a => a -> a", "tally x = x",
       "f :: Ord a => a -> a", "f x = tally x"]
      "f, tally",
   declarations infer "a class whose declaration gives no superclass"
      ["class Eq a", "class Show a",
       "tally :: Eq a => a -> a", "tally x = x",
       "f :: Show a => a -> a", "f x = tally x"]
      typeError,
   declarations infer "a wanted constraint an instance of the module settles"
      ["class Eq a", "instance Eq a",
       "tally :: Eq a => a -> a", "tally x = x",
       "f :: a -> a", "f x = tally x"]
      "f, tally",
   declarations infer "a method of the type the class declares for it"
      ["class Eq a where",
       "   eq :: a -> a",
       "instance Eq [a] where",
       "   eq x = x"]
      "eq",
   declarations infer "a method of a type the class declares no method of"
      ["class Eq a where",
       "   eq :: a -> a",
       "instance Eq [a] where",
       "   eq x = [x]"]
      typeError,
   declarations infer "a method whose body wants the context the instance declares"
      ["class Eq a where", "   eq :: a -> a",
       "class Eq a => Ord a",
       "rank :: Ord a => a -> a", "rank x = x",
       "instance Ord a => Eq a where",
       "   eq x = rank x"]
      "eq, rank",
   declarations infer "a method whose body wants a context the instance does not declare"
      ["class Eq a where", "   eq :: a -> a",
       "class Eq a => Ord a",
       "rank :: Ord a => a -> a", "rank x = x",
       "instance Eq a where",
       "   eq x = rank x"]
      typeError,
   -- every method is held to the class, not only the first one
   declarations infer "a later method of a type the class declares no method of"
      ["class Eq a where", "   eq :: a -> a", "   ne :: a -> a",
       "instance Eq [a] where", "   eq x = x", "   ne x = [x]"]
      typeError,
   declarations infer "methods all of the types the class declares for them"
      ["class Eq a where", "   eq :: a -> a", "   ne :: a -> a",
       "instance Eq [a] where", "   eq x = x", "   ne x = x"]
      "eq, ne",
   declarations infer "a method whose body is ill-typed in itself"
      ["class Eq a where", "   eq :: a -> a",
       "instance Eq [a] where", "   eq x = x x"]
      typeError,
   declarations infer "an instance whose own context is wanted in turn"
      ["class Eq a", "instance Eq a => Eq [a]",
       "tally :: Eq a => a -> a", "tally x = x",
       "f :: Eq a => [a] -> [a]", "f x = tally x"]
      "f, tally",
   declarations infer "a constructor of the type its data declaration builds"
      ["data T = MkT", "f = MkT"]
      "MkT, f",
   declarations infer "a constructor applied to a value of the type its argument declares"
      ["data U = MkU", "data T = MkT U", "f = MkT MkU"]
      "MkT, MkU, f",
   declarations infer "a constructor applied to a value of another type"
      ["data T = MkT", "f = MkT MkT"]
      typeError,
   declarations infer "a constructor pattern of a data declaration"
      ["data T = MkT ()", "f x = case x of MkT y -> y"]
      "MkT, f",
   declarations infer "a record constructor, its fields, and a field selector"
      ["data R = MkR {left :: (), right :: ()}",
       "f = MkR {left = (), right = ()}",
       "g = left (MkR () ())"]
      "MkR, f, g, left, right",
   declarations infer "a record field bound to a value of the wrong type"
      ["data R = MkR {left :: (), right :: ()}",
       "f = MkR {left = (), right = MkR}"]
      typeError,
   declarations infer "a field selector applied to a record of the wrong type"
      ["data R = MkR {left :: ()}", "data S = MkS",
       "g = left MkS"]
      typeError,
   declarations infer "a newtype constructor"
      ["newtype N = MkN ()", "f = MkN ()"]
      "MkN, f",
   declarations infer "a newtype constructor applied to a value of the wrong type"
      ["newtype N = MkN ()", "f = MkN MkN"]
      typeError,
   declarations infer "a GADT constructor"
      ["data T a where MkT :: T ()", "f = MkT"]
      "MkT, f"]

-- | A test of the types a module's declarations are inferred to bind.
declarations :: ([Text] -> IO String) -> String -> [Text] -> Expectation -> TestTree
declarations infer name sourceLines expected = testCase name $ do
   inferred <- infer sourceLines
   if inferred == expected then pure ()
   else assertFailure ("expected " <> show expected <> ", inferred " <> show inferred)

-- * The test cases

expressionTests :: (Text -> IO String) -> [TestTree]
expressionTests infer = [
   testGroup "literals" [
      expression infer "'x'" "Prelude.Char",
      expression infer "\"abc\"" "Prelude.String",
      expression infer "1" "Prelude.Num a => a",
      expression infer "1.5" "Prelude.Fractional a => a"],
   testGroup "lambda" [
      expression infer "\\x -> x" "a -> a",
      expression infer "\\x -> \\y -> x" "a -> b -> a",
      expression infer "\\x -> x x" typeError],
   testGroup "references" [
      expression infer "not" "Prelude.Bool -> Prelude.Bool",
      expression infer "undefinedName" typeError],
   -- The type variables generated during the inference are named after the node they belong to, but the ones that
   -- survive the constraint solution are renamed to @a@, @b@, and so on in the order of their appearance.
   testGroup "constraint solving" [
      expression infer "not True" "Prelude.Bool",
      expression infer "\\x -> not x" "Prelude.Bool -> Prelude.Bool",
      expression infer "[1, 2]" "Prelude.Num a => [a]",
      expression infer "(\\x -> x) (\\y -> y)" "a -> a",
      expression infer "let f x = x in f" "a -> a",
      expression infer "(1, \"a\")" "Prelude.Num a => (a, Prelude.String)"],
   -- A local binding is generalized over the type variables that are its own, and only those.
   testGroup "let-polymorphism" [
      expression infer "let f x = x in (f 'c', f True)" "(Prelude.Char, Prelude.Bool)",
      -- the type of y belongs to the lambda around the binding, not to f
      expression infer "\\y -> let f x = y in f 'c'" "a -> a",
      expression infer "\\y -> let f x = (x, y) in (f 'c', f True)" "a -> ((Prelude.Char, a), (Prelude.Bool, a))",
      expression infer "\\y -> let g = not y in y" "Prelude.Bool -> Prelude.Bool",
      -- a generalized constraint is put up by every use, and not by the binding once more
      expression infer "let right = 4 in right" "Prelude.Num a => a",
      expression infer "let f x = [x, 1] in f" "Prelude.Num a => a -> [a]",
      -- a constraint on a variable of the enclosing scope stays with the scope
      expression infer "\\y -> let f x = [x, y] in f 1" "Prelude.Num a => a -> [a]",
      -- there is no monomorphism restriction, so a binding without arguments is generalized too
      expression infer "let n = 4 in (n, n)" "(Prelude.Num a, Prelude.Num b) => (a, b)"],
   testGroup "patterns" [
      expression infer "\\(x, y) -> x" "(a, b) -> a",
      expression infer "\\[x] -> x" "[a] -> a",
      expression infer "\\(Just x) -> x" "Maybe a -> a",
      expression infer "\\both@(x, y) -> both" "(a, b) -> (a, b)",
      expression infer "case 'x' of c -> c" "Prelude.Char"],
   testGroup "records" [
      expression infer "MkPair {left = True}" "Pair",
      expression infer "MkPair {left = True, right = 'b'}" typeError,
      expression infer "\\p -> p {left = True}" "Pair -> Pair",
      expression infer "\\p -> p.left" "Pair -> Prelude.Bool",
      expression infer "(.left)" "Pair -> Prelude.Bool",
      expression infer "MkPair {missingField = True}" typeError,
      -- a function of the right type is still not a field of the record
      expression infer "MkPair {leftish = True}" typeError,
      expression infer "(MkPair {left = True}).left" "Prelude.Bool",
      expression infer "(MkPair {left = True}).leftish" typeError,
      brokenExpression "the checker can tell a field from a function only once it knows the record type"
         infer "\\p -> p {leftish = True}" typeError,
      -- the literal's Num constraint is settled by the type of the field it is bound to
      expression infer "MkPair {left = True, right = 4}" "Pair",
      expression infer "let left = True in MkPair {left}" "Pair",
      expression infer "let left = True; right = 4 in MkPair {left, right}" "Pair",
      -- the head of an update has to be the record, and the head of a construction its constructor
      expression infer "'c' {left = True}" typeError,
      expression infer "Just {left = True}" typeError,
      -- the fields the wildcard stands for go unchecked, the explicit ones do not
      expression infer "MkPair {left = True, ..}" "Pair",
      expression infer "MkPair {left = 'a', ..}" typeError,
      -- a record constructor can be used as a regular constructor
      expression infer "MkPair True" "Int -> Pair"],
   -- The instances are supplied by the caller, see 'testInstances'.
   testGroup "instances" [
      expression infer "isShowable 'x'" "Prelude.Bool",
      -- the instance that matches a list brings a constraint of its own, which is discharged in turn
      expression infer "isShowable ['x']" "Prelude.Bool",
      -- an instance is never committed to a type the inference has not pinned down to one type
      expression infer "\\x -> isShowable x" "Show a => a -> Prelude.Bool",
      expression infer "\\x -> (isShowable x, isShowable [x])" "Show a => a -> (Prelude.Bool, Prelude.Bool)",
      brokenExpression "a constraint no instance in scope settles is assumed satisfied rather than reported"
         infer "isShowable True" typeError],
   -- The superclasses are supplied by the caller as well, see 'testClasses'.
   testGroup "superclasses" [
      expression infer "\\x -> tally x" "Eq a => a -> Int",
      -- Eq is a superclass of Ord, so an Ord constraint on the same type entails the Eq one and it is left out
      expression infer "\\x -> (rank x, tally x)" "Ord a => a -> (Int, Int)",
      -- the entailment holds between constraints on the same type only
      expression infer "\\x -> \\y -> (rank x, tally y)" "(Eq b, Ord a) => a -> b -> (Int, Int)",
      -- The constraints a declared context gives are tested in 'dischargeTests' instead: a declaration inside a
      -- @let@ is checked against its signature, but neither its context nor the error reaches the inferred type.
      brokenExpression "a let declaration is not held to the context its signature declares"
         infer "let f :: Show a => a -> Int; f x = tally x in \\y -> f y" typeError],
   testGroup "constructors" [
      expression infer "(,) 'a' 'b'" "(Prelude.Char, Prelude.Char)",
      expression infer "()" "()"],
   testGroup "more expression forms" [
      expression infer "[x | x <- [1, 2]]" "Prelude.Num a => [a]",
      expression infer "[x | x <- [1, 2], True]" "Prelude.Num a => [a]",
      expression infer "[1 .. 2]" "(Prelude.Enum a, Prelude.Num a) => [a]",
      expression infer "\\case 'x' -> True" "Prelude.Char -> Prelude.Bool",
      -- the constraint on the argument comes from the literal pattern
      expression infer "\\case 1 -> 2" "(Prelude.Num a, Prelude.Num b) => a -> b",
      expression infer "if | True -> 'x' | False -> 'y'" "Prelude.Char",
      -- the Monad constraint the statements put on Maybe constrains no type variable, so it does not survive
      expression infer "do {x <- Just 'c'; Just x}" "Maybe Prelude.Char",
      -- each statement of a do block or a guard sequence is in the scope of the ones before it, and the body or
      -- the guarded expression is in the scope of them all
      expression infer "do {x <- Just 'c'; y <- Just x; Just y}" "Maybe Prelude.Char",
      expression infer "\\x -> if | y <- [x], [z] <- y -> z" "a -> a",
      expression infer "\\x -> case x of c | c, c -> 'y'" "Prelude.Bool -> Prelude.Char",
      brokenExpression "the checker does not expand type synonyms, so String does not match [Char]"
         infer "[x | x <- \"abc\"]" "Prelude.String"],
   testGroup "polymorphic environment" [
      expression infer "id" "a -> a",
      expression infer "id 'x'" "Prelude.Char"]]

-- * The environment the test expressions are checked against

-- | A tiny stand-in for the @Prelude@ type environment.
testValueBindings :: Map (AST.QualifiedName Language) Ty
testValueBindings = Map.fromList $ concat [
   binding "True" bool,
   binding "False" bool,
   binding "not" (bool --> bool),
   binding "ord" (char --> int),
   -- The type constructors are duplicated here because AST.ConstructorType resolves its constructor in the value
   -- namespace; see the AST.Constructor attribution in Language.Haskell.TypeSystem.
   binding "Bool" bool,
   binding "Char" char,
   binding "Int" int,
   binding "id" (forAll ["a"] (var "a" --> var "a")),
   binding "Just" (forAll ["a"] (var "a" --> maybeOf (var "a"))),
   binding "Nothing" (forAll ["a"] (maybeOf (var "a"))),
   binding "MkPair" (bool --> int --> pair),
   binding "left" (pair --> bool),
   binding "right" (pair --> int),
   -- an ordinary function with the type of a field selector of 'pair', but not a field of it
   binding "leftish" (pair --> bool),
   -- functions whose use puts a class constraint on their argument, for 'testInstances' to discharge
   binding "isShowable" (constrained ["a"] [classConstraint "Show" (var "a")] (var "a" --> bool)),
   binding "rank" (constrained ["a"] [classConstraint "Ord" (var "a")] (var "a" --> int)),
   binding "tally" (constrained ["a"] [classConstraint "Eq" (var "a")] (var "a" --> int))]

-- | The superclasses of the classes in scope, as declared by @class Eq a => Ord a@ and by @class Eq a@ and
-- @class Show a@, neither of which has one.
testClasses :: Type.ClassEnvironment Language
testClasses = Map.fromList [
   (className "Ord", Type.Class [classConstraint "Eq" (var "a")] (Abstract.name "a")),
   (className "Eq", Type.Class [] (Abstract.name "a")),
   (className "Show", Type.Class [] (Abstract.name "a"))]

-- | The instances the solver may discharge the class constraints with. The checker has no way to collect any from
-- the source yet, so they are supplied here the same way the bindings are.
testInstances :: Type.InstanceEnvironment Language
testInstances = Map.fromList [
   (preludeClassName "Num", [Type.Instance [] int]),
   (preludeClassName "Monad", [Type.Instance [] (conType "Maybe")]),
   (className "Show", [Type.Instance [] (preludeConType "Char"),
                       -- an instance with a context of its own: a list is showable if its items are
                       Type.Instance [classConstraint "Show" (var "a")] (listOf $ var "a")])]

className, preludeClassName :: Text -> AST.QualifiedName Language
className = Abstract.qualifiedName Nothing . Abstract.name
preludeClassName = Abstract.qualifiedName (Just Abstract.preludeName) . Abstract.name

classConstraint :: Text -> Ty -> Type.TyConstraint Language
classConstraint = Type.ClassConstraint . className

testTypeBindings :: Map (AST.QualifiedName Language) Ty
testTypeBindings = Map.fromList $ concat [
   binding "Bool" bool, binding "Char" char, binding "Int" int, binding "Pair" pairRecord]

-- | The record the name @Pair@ is bound to, as opposed to 'pair' which only names it.
pairRecord :: Ty
pairRecord = Type.RecordType
               (Abstract.qualifiedName Nothing $ Abstract.name "Pair")
               [(Abstract.name "left", bool), (Abstract.name "right", int)]

type Ty = Type.Ty Language

-- | Binds the name both unqualified and qualified by @Prelude@, as the checker looks names up as they are written.
binding :: Text -> Ty -> [(AST.QualifiedName Language, Ty)]
binding n t = [(Abstract.qualifiedName Nothing name, t),
               (Abstract.qualifiedName (Just Abstract.preludeName) name, t)]
   where name = Abstract.name n

infixr 1 -->
(-->) :: Ty -> Ty -> Ty
a --> b = Type.FunctionType a b

var :: Text -> Ty
var = Type.TypeVariable . Abstract.name

listOf :: Ty -> Ty
listOf = Type.ListType

maybeOf :: Ty -> Ty
maybeOf = applyTo (conType "Maybe")

tupleOf :: [Ty] -> Ty
tupleOf items = Type.TupleType (NonEmpty.fromList items)

applyTo :: Ty -> Ty -> Ty
applyTo = Type.ApplyType

-- | Quantifies the type without the context 'forAll' adds.
quantify :: [Text] -> Ty -> Ty
quantify vars body = Type.ForallType (bind <$> vars) body
   where bind v = Type.TyVarBinding False (Abstract.name v) Nothing

-- | Quantifies the type the way 'Language.Haskell.TypeSystem.checkModule' does, with an explicit context, so that
-- the checker recognizes it as a type to instantiate.
forAll :: [Text] -> Ty -> Ty
forAll vars = constrained vars []

-- | Quantifies the type with the given context, which its every use puts up as a wanted constraint.
constrained :: [Text] -> [Type.TyConstraint Language] -> Ty -> Ty
constrained vars context body =
   Type.ForallType (bind <$> vars) (Type.ConstrainedType context body)
   where bind v = Type.TyVarBinding False (Abstract.name v) Nothing

bool, char, int, pair :: Ty
pair = conType "Pair"
-- | The checker constrains conditions and guards to the @Prelude@-qualified 'Bool', so the stand-in environment
-- has to name the type the same way for the two to unify.
bool = preludeConType "Bool"
char = conType "Char"
int = conType "Int"

conType :: Text -> Ty
conType = Type.ConstructorType . Abstract.qualifiedName Nothing . Abstract.name

preludeConType :: Text -> Ty
preludeConType = Type.ConstructorType . Abstract.qualifiedName (Just Abstract.preludeName) . Abstract.name

-- * The test harness

-- | The expected rendering of an inferred type, or 'typeError' if the checker is expected to reject the expression.
type Expectation = String

typeError :: Expectation
typeError = "<type error>"

-- | A test of the type inferred for the given expression.
expression :: (Text -> IO String) -> Text -> Expectation -> TestTree
expression infer source expected = testCase (Text.unpack source) $ do
   inferred <- infer source
   if inferred == expected then pure ()
   else assertFailure ("expected " <> show expected <> ", inferred " <> show inferred)

-- | A test of an expectation the type checker fails to meet, for the given reason. The test fails once the checker
-- does meet the expectation, which is the signal to turn the test into a regular 'expression' test.
brokenExpression :: String -> (Text -> IO String) -> Text -> Expectation -> TestTree
brokenExpression reason infer source expected = testCase (Text.unpack source) $ do
   inferred <- try @SomeException (infer source >>= evaluate . forceString)
   case inferred of
      Right actual | actual == expected ->
         assertFailure ("The known limitation is gone, promote this test to a regular one.\n"
                        <> "Known limitation: " <> reason)
      _ -> pure ()
   where forceString s = length s `seq` s

-- | Parses, resolves, and type-checks the given expression, rendering either the inferred type or 'typeError'.
inferExpression :: Binder.ModuleEnvironment Language -> Binder.Environment Language -> Text -> IO String
inferExpression modEnv env source = case parseExpression modEnv env source of
   Left err -> assertFailure err
   Right parsed ->
      pure $ either (const typeError) Template.showViaTH
           $ TypeSystem.checkExpression defaultExtensions testTypeBindings testValueBindings testInstances testClasses
                                        parsed

-- | Parses, resolves, and type-checks the given module, rendering either the types it binds or 'typeError'. The
-- module is checked on its own: the stand-in @Prelude@ the expressions are checked against is not in scope, so a
-- module can declare and use only what it brings along.
inferModule :: Binder.ModuleEnvironment Language -> Binder.Environment Language -> [Text] -> IO String
inferModule modEnv env sourceLines = case parseModule modEnv env source of
   Left err -> assertFailure err
   Right parsed ->
      pure $ either (const typeError) showTypes $ fst
           $ TypeSystem.checkModule defaultExtensions modEnv env mempty mempty mempty mempty parsed
   where source = Text.unlines ("module M where" : sourceLines)
         -- the names the module binds, not the types: a module binding is wrapped in the whole module's
         -- constraints, unsolved, which says more about the renderer than about the inference
         showTypes bindings = List.intercalate ", " (AST.nameString <$> Map.keys (valuesOf bindings))
         valuesOf :: TypeSystem.LocalTypeMap Language pos con -> Map (AST.Name Language) Ty
         valuesOf (TypeSystem.LocalTypeMap _types values _errors) = values

parseModule :: Binder.ModuleEnvironment Language -> Binder.Environment Language -> Text
            -> Either String (Placed (AST.Module Language Language Placed Placed))
parseModule modEnv env source = case Haskell.parseModule defaultExtensions modEnv env False source of
   Left err -> Left (Text.unpack $ failureDescription source (content <$> err) 4)
   Right [parsed] -> Right (unbind parsed)
   Right trees -> Left (show (length trees) <> " ambiguous parses of " <> show source)
   where unbind = (Full.Outward (Rank2.Map $ snd . getCompose) Full.<$>)

parseExpression :: Binder.ModuleEnvironment Language -> Binder.Environment Language -> Text
                -> Either String (Placed (AST.Expression Language Language Placed Placed))
parseExpression modEnv env source = case parseExpressionSource (fromText source) of
   Left err -> Left (Text.unpack $ failureDescription source (content <$> err) 4)
   Right [parsed] -> Right (unbind $ Haskell.resolvePositions defaultExtensions modEnv env source parsed)
   Right trees -> Left (show (length trees) <> " ambiguous parses of " <> show source)
   where unbind = (Full.Outward (Rank2.Map $ snd . getCompose) Full.<$>)

parseExpressionSource :: forall l w. (Abstract.ExtendedHaskell l,
                                      Abstract.DeeplyFoldable (Reserializer.Serialization (Down Int) Input) l,
                                      w ~ Parsed)
                      => Input -> ParseResults Input [w (Abstract.Expression l l w w)]
parseExpressionSource t = getCompose (snd <$> getCompose grammar.report.expression)
   -- The type of the parsed grammar has to be spelled out because 'parseComplete' returns it under the
   -- non-injective @ResultFunctor@ type family.
   where grammar :: Grammar.ExtendedGrammar l Input w
                       (Compose (Compose (ParseResults Input) []) ((,) [[Reserializer.Lexeme Input]]))
         grammar = parseComplete (Grammar.extendedGrammar @l Extensions.allExtensions) t

defaultExtensions :: Map Extensions.Extension Bool
defaultExtensions = Map.fromSet (const True) Extensions.includedByDefault
                    <> Map.fromList [(Extensions.GADTs, True)]
