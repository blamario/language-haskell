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
import Test.Tasty.HUnit (assertFailure, testCase)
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
import qualified Language.Haskell.TypeSystem.Type as Type
import Language.Haskell.TypeSystem.Type (substituteTypeVariables)

main :: IO ()
main = do
   predefinedModules <- Haskell.predefinedModuleBindings
   preludeBindings <- Haskell.preludeBindings
   defaultMain $ localOption (mkTimeout 10_000_000) $ testGroup "type system" $
      testGroup "substitution" substitutionTests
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
      expression infer "let left = True in MkPair {left}" "Pair",
      -- the head of an update has to be the record, and the head of a construction its constructor
      expression infer "'c' {left = True}" typeError,
      expression infer "Just {left = True}" typeError,
      -- the fields the wildcard stands for go unchecked, the explicit ones do not
      expression infer "MkPair {left = True, ..}" "Pair",
      expression infer "MkPair {left = 'a', ..}" typeError],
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
      expression infer "do {x <- Just 'c'; Just x}" "Prelude.Monad Maybe => Maybe Prelude.Char",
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
   binding "leftish" (pair --> bool)]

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
forAll vars body =
   Type.ForallType (bind <$> vars) (Type.ConstrainedType [] body)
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
           $ TypeSystem.checkExpression defaultExtensions testTypeBindings testValueBindings parsed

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
