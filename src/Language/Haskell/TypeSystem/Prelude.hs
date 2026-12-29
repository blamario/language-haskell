{-# Language ImportQualifiedPost, LambdaCase, OverloadedStrings, NoFieldSelectors, TypeFamilies #-}

-- | A hand-written temporary type environment for the core of the @Prelude@, for type-checking modules that don't
-- declare their own imported types. The shipped @report@ modules import primitive modules (@PreludeBuiltin@,
-- @Numeric@, @Data.Char@, @UnicodePrims@) that aren't in the tree, so they can't be type-checked to derive their
-- environments yet; this module curates the types of the declarations most modules rely on instead.
--
-- Every name is bound both unqualified and qualified by @Prelude@, because the checker looks names up as they are
-- written. Every type constructor is also mirrored into the value namespace, because 'AST.ConstructorType' resolves
-- its constructor there. Class and instance maps are likewise keyed by both the unqualified and the @Prelude@-based
-- class names.

module Language.Haskell.TypeSystem.Prelude (
   typeBindings, valueBindings, instances, classes) where

import Data.List.NonEmpty (NonEmpty((:|)))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)

import Language.Haskell.Abstract qualified as Abstract
import Language.Haskell.Extensions.AST (Language)
import Language.Haskell.Extensions.AST qualified as AST
import Language.Haskell.TypeSystem.Type
import Language.Haskell.TypeSystem.Type qualified as Type

type QualifiedName = AST.QualifiedName Language
type ClassConstraint = Type.TyConstraint Language

-- * Naming

preludeName :: Text -> AST.QualifiedName Language
preludeName = Abstract.qualifiedName (Just Abstract.preludeName) . Abstract.name

localName :: Text -> AST.QualifiedName Language
localName = Abstract.qualifiedName Nothing . Abstract.name

-- | Binds the name both unqualified and qualified by @Prelude@, as the checker looks names up as they are written
binding :: Text -> Type.Ty Language -> [(QualifiedName, Type.Ty Language)]
binding n t = [(localName n, t), (preludeName n, t)]

-- * Types

preludeTy :: Text -> Type.Ty Language
preludeTy = ConstructorType . preludeName

var :: Text -> Type.Ty Language
var = TypeVariable . Abstract.name

infixr 1 -->
(-->) :: Type.Ty Language -> Type.Ty Language -> Type.Ty Language
(-->) = FunctionType

list :: Type.Ty Language -> Type.Ty Language
list = ListType

app :: Type.Ty Language -> Type.Ty Language -> Type.Ty Language
app = ApplyType

bool, char, int, integer, float, double, ordering, io, rational :: Type.Ty Language
bool = preludeTy "Bool"
char = preludeTy "Char"
int = preludeTy "Int"
integer = preludeTy "Integer"
float = preludeTy "Float"
double = preludeTy "Double"
ordering = preludeTy "Ordering"
io = preludeTy "IO"
rational = preludeTy "Rational"

string :: Type.Ty Language
-- the checker has no type-synonym expansion, and its string literals are typed as the Prelude's String
string = preludeTy "String"

tuple :: Type.Ty Language -> Type.Ty Language -> Type.Ty Language
tuple a b = TupleType (a :| [b])

-- | The type variables the given names denote, bound by an explicit @forall@ over the given context
quantified :: [Text] -> [ClassConstraint] -> Type.Ty Language -> Type.Ty Language
quantified vars context body =
   ForallType (bind <$> vars) (ConstrainedType context body)
   where bind v = TyVarBinding False (Abstract.name v) Nothing

classConstraint :: Text -> Type.Ty Language -> ClassConstraint
classConstraint c t = ClassConstraint (preludeName c) t

-- * The type environment

-- | The types of the @Prelude@'s own type constructors
typeBindings :: Map (AST.QualifiedName Language) (Type.Ty Language)
typeBindings = Map.fromList $ concat
   [ binding "Bool" bool, binding "Char" char, binding "Int" int, binding "Integer" integer
   , binding "Float" float, binding "Double" double, binding "Ordering" ordering, binding "IO" io
   , binding "Rational" rational, binding "String" string
   , binding "Maybe" (preludeTy "Maybe"), binding "Either" (preludeTy "Either")]

-- | The types of the @Prelude@'s data constructors, class methods, and functions, plus the type constructors
-- mirrored into the value namespace
valueBindings :: Map (AST.QualifiedName Language) (Type.Ty Language)
valueBindings = Map.fromList $ concat [typeMirrors, dataConstructors, classMethods, functions]

typeMirrors :: [(QualifiedName, Type.Ty Language)]
typeMirrors = concat
   [ binding "Bool" bool, binding "Char" char, binding "Int" int, binding "Integer" integer
   , binding "Float" float, binding "Double" double, binding "Ordering" ordering, binding "IO" io
   , binding "Rational" rational
   , binding "Maybe" (preludeTy "Maybe"), binding "Either" (preludeTy "Either")
   , binding "()" UnitType, binding "String" string]

dataConstructors :: [(QualifiedName, Type.Ty Language)]
dataConstructors = concat
   [ binding "True" bool, binding "False" bool
   , binding "Nothing" (quantified ["a"] [] (app (preludeTy "Maybe") (var "a")))
   , binding "Just" (quantified ["a"] [] (var "a" --> app (preludeTy "Maybe") (var "a")))
   , binding "Left" (quantified ["a", "b"] [] (var "a" --> app (app (preludeTy "Either") (var "a")) (var "b")))
   , binding "Right" (quantified ["a", "b"] [] (var "b" --> app (app (preludeTy "Either") (var "a")) (var "b")))
   , binding "LT" ordering, binding "EQ" ordering, binding "GT" ordering
   , binding ":" (quantified ["a"] [] (var "a" --> list (var "a") --> list (var "a")))
   , binding "(,)" (quantified ["a", "b"] [] (var "a" --> var "b" --> tuple (var "a") (var "b")))]

classMethods :: [(QualifiedName, Type.Ty Language)]
classMethods = concat
   [ binding "==" (quantified ["a"] [classConstraint "Eq" (var "a")] (var "a" --> var "a" --> bool))
   , binding "/=" (quantified ["a"] [classConstraint "Eq" (var "a")] (var "a" --> var "a" --> bool))
   , binding "compare" (quantified ["a"] [classConstraint "Ord" (var "a")] (var "a" --> var "a" --> ordering))
   , binding "<" (quantified ["a"] [classConstraint "Ord" (var "a")] (var "a" --> var "a" --> bool))
   , binding "<=" (quantified ["a"] [classConstraint "Ord" (var "a")] (var "a" --> var "a" --> bool))
   , binding ">" (quantified ["a"] [classConstraint "Ord" (var "a")] (var "a" --> var "a" --> bool))
   , binding ">=" (quantified ["a"] [classConstraint "Ord" (var "a")] (var "a" --> var "a" --> bool))
   , binding "max" (quantified ["a"] [classConstraint "Ord" (var "a")] (var "a" --> var "a" --> var "a"))
   , binding "min" (quantified ["a"] [classConstraint "Ord" (var "a")] (var "a" --> var "a" --> var "a"))
   , binding "succ" (quantified ["a"] [classConstraint "Enum" (var "a")] (var "a" --> var "a"))
   , binding "pred" (quantified ["a"] [classConstraint "Enum" (var "a")] (var "a" --> var "a"))
   , binding "toEnum" (quantified ["a"] [classConstraint "Enum" (var "a")] (int --> var "a"))
   , binding "fromEnum" (quantified ["a"] [classConstraint "Enum" (var "a")] (var "a" --> int))
   , binding "enumFrom" (quantified ["a"] [classConstraint "Enum" (var "a")] (var "a" --> list (var "a")))
   , binding "enumFromThen" (quantified ["a"] [classConstraint "Enum" (var "a")] (var "a" --> var "a" --> list (var "a")))
   , binding "enumFromTo" (quantified ["a"] [classConstraint "Enum" (var "a")] (var "a" --> var "a" --> list (var "a")))
   , binding "enumFromThenTo" (quantified ["a"] [classConstraint "Enum" (var "a")]
                                  (var "a" --> var "a" --> var "a" --> list (var "a")))
   , binding "minBound" (quantified ["a"] [classConstraint "Bounded" (var "a")] (var "a"))
   , binding "maxBound" (quantified ["a"] [classConstraint "Bounded" (var "a")] (var "a"))
   , binding "+" (quantified ["a"] [classConstraint "Num" (var "a")] (var "a" --> var "a" --> var "a"))
   , binding "-" (quantified ["a"] [classConstraint "Num" (var "a")] (var "a" --> var "a" --> var "a"))
   , binding "*" (quantified ["a"] [classConstraint "Num" (var "a")] (var "a" --> var "a" --> var "a"))
   , binding "negate" (quantified ["a"] [classConstraint "Num" (var "a")] (var "a" --> var "a"))
   , binding "abs" (quantified ["a"] [classConstraint "Num" (var "a")] (var "a" --> var "a"))
   , binding "signum" (quantified ["a"] [classConstraint "Num" (var "a")] (var "a" --> var "a"))
   , binding "fromInteger" (quantified ["a"] [classConstraint "Num" (var "a")] (integer --> var "a"))
   , binding "toRational" (quantified ["a"] [classConstraint "Real" (var "a")] (var "a" --> rational))
   , binding "quot" (quantified ["a"] [classConstraint "Integral" (var "a")] (var "a" --> var "a" --> var "a"))
   , binding "rem" (quantified ["a"] [classConstraint "Integral" (var "a")] (var "a" --> var "a" --> var "a"))
   , binding "div" (quantified ["a"] [classConstraint "Integral" (var "a")] (var "a" --> var "a" --> var "a"))
   , binding "mod" (quantified ["a"] [classConstraint "Integral" (var "a")] (var "a" --> var "a" --> var "a"))
   , binding "quotRem" (quantified ["a"] [classConstraint "Integral" (var "a")]
                          (var "a" --> var "a" --> tuple (var "a") (var "a")))
   , binding "divMod" (quantified ["a"] [classConstraint "Integral" (var "a")]
                          (var "a" --> var "a" --> tuple (var "a") (var "a")))
   , binding "toInteger" (quantified ["a"] [classConstraint "Integral" (var "a")] (var "a" --> integer))
   , binding "/" (quantified ["a"] [classConstraint "Fractional" (var "a")] (var "a" --> var "a" --> var "a"))
   , binding "recip" (quantified ["a"] [classConstraint "Fractional" (var "a")] (var "a" --> var "a"))
   , binding "fromRational" (quantified ["a"] [classConstraint "Fractional" (var "a")] (rational --> var "a"))
   , binding ">>=" (quantified ["m", "a", "b"] [classConstraint "Monad" (app (var "m") (var "a"))]
                      ((app (var "m") (var "a")) --> (var "a" --> app (var "m") (var "b")) --> app (var "m") (var "b")))
   , binding ">>" (quantified ["m", "a", "b"] [classConstraint "Monad" (app (var "m") (var "a"))]
                     ((app (var "m") (var "a")) --> (app (var "m") (var "b")) --> app (var "m") (var "b")))
   , binding "return" (quantified ["m", "a"] [classConstraint "Monad" (app (var "m") (var "a"))]
                         (var "a" --> app (var "m") (var "a")))
   , binding "fail" (quantified ["m", "a"] [classConstraint "Monad" (app (var "m") (var "a"))]
                       (string --> app (var "m") (var "a")))
   , binding "fmap" (quantified ["f", "a", "b"] [classConstraint "Functor" (var "f")]
                       ((var "a" --> var "b") --> app (var "f") (var "a") --> app (var "f") (var "b")))
   , binding "show" (quantified ["a"] [classConstraint "Show" (var "a")] (var "a" --> string))]

functions :: [(QualifiedName, Type.Ty Language)]
functions = concat
   [ binding "print" (quantified ["a"] [classConstraint "Show" (var "a")] (var "a" --> app io UnitType))
   , binding "putStr" (string --> app io UnitType), binding "putStrLn" (string --> app io UnitType)
   , binding "getLine" (app io string)
   , binding "id" (quantified ["a"] [] (var "a" --> var "a"))
   , binding "const" (quantified ["a", "b"] [] (var "a" --> var "b" --> var "a"))
   , binding "flip" (quantified ["a", "b", "c"] [] ((var "a" --> var "b" --> var "c") --> var "b" --> var "a" --> var "c"))
   , binding "." (quantified ["a", "b", "c"] [] ((var "b" --> var "c") --> (var "a" --> var "b") --> var "a" --> var "c"))
   , binding "$" (quantified ["a", "b"] [] ((var "a" --> var "b") --> var "a" --> var "b"))
   , binding "curry" (quantified ["a", "b", "c"] [] (tuple (var "a") (var "b") --> var "a" --> var "b" --> var "c"))
   , binding "uncurry" (quantified ["a", "b", "c"] [] ((var "a" --> var "b" --> var "c") --> tuple (var "a") (var "b") --> var "c"))
   , binding "fst" (quantified ["a", "b"] [] (tuple (var "a") (var "b") --> var "a"))
   , binding "snd" (quantified ["a", "b"] [] (tuple (var "a") (var "b") --> var "b"))
   , binding "maybe" (quantified ["a", "b"] [] (var "b" --> (var "a" --> var "b") --> app (preludeTy "Maybe") (var "a") --> var "b"))
   , binding "either" (quantified ["a", "b", "c"] [] ((var "a" --> var "c") --> (var "b" --> var "c") --> app (app (preludeTy "Either") (var "a")) (var "b") --> var "c"))
   , binding "not" (bool --> bool), binding "&&" (bool --> bool --> bool), binding "||" (bool --> bool --> bool)
   , binding "otherwise" bool
   , binding "seq" (quantified ["a", "b"] [] (var "a" --> var "b" --> var "b"))
   , binding "error" (quantified ["a"] [] (string --> var "a"))
   , binding "undefined" (quantified ["a"] [] (var "a"))
   , binding "until" (quantified ["a"] [] ((var "a" --> bool) --> (var "a" --> var "a") --> var "a" --> var "a"))
   , binding "map" (quantified ["a", "b"] [] ((var "a" --> var "b") --> list (var "a") --> list (var "b")))
   , binding "filter" (quantified ["a"] [] ((var "a" --> bool) --> list (var "a") --> list (var "a")))
   , binding "++" (quantified ["a"] [] (list (var "a") --> list (var "a") --> list (var "a")))
   , binding "concat" (quantified ["a"] [] (list (list (var "a")) --> list (var "a")))
   , binding "concatMap" (quantified ["a", "b"] [] ((var "a" --> list (var "b")) --> list (var "a") --> list (var "b")))
   , binding "head" (quantified ["a"] [] (list (var "a") --> var "a"))
   , binding "last" (quantified ["a"] [] (list (var "a") --> var "a"))
   , binding "tail" (quantified ["a"] [] (list (var "a") --> list (var "a")))
   , binding "init" (quantified ["a"] [] (list (var "a") --> list (var "a")))
   , binding "null" (quantified ["a"] [] (list (var "a") --> bool))
   , binding "length" (quantified ["a"] [] (list (var "a") --> int))
   , binding "reverse" (quantified ["a"] [] (list (var "a") --> list (var "a")))
   , binding "foldr" (quantified ["a", "b"] [] ((var "a" --> var "b" --> var "b") --> var "b" --> list (var "a") --> var "b"))
   , binding "foldl" (quantified ["b", "a"] [] ((var "b" --> var "a" --> var "b") --> var "b" --> list (var "a") --> var "b"))
   , binding "and" (list bool --> bool), binding "or" (list bool --> bool)
   , binding "any" (quantified ["a"] [] ((var "a" --> bool) --> list (var "a") --> bool))
   , binding "all" (quantified ["a"] [] ((var "a" --> bool) --> list (var "a") --> bool))
   , binding "sum" (quantified ["a"] [classConstraint "Num" (var "a")] (list (var "a") --> var "a"))
   , binding "product" (quantified ["a"] [classConstraint "Num" (var "a")] (list (var "a") --> var "a"))
   , binding "maximum" (quantified ["a"] [classConstraint "Ord" (var "a")] (list (var "a") --> var "a"))
   , binding "minimum" (quantified ["a"] [classConstraint "Ord" (var "a")] (list (var "a") --> var "a"))
   , binding "elem" (quantified ["a"] [classConstraint "Eq" (var "a")] (var "a" --> list (var "a") --> bool))
   , binding "notElem" (quantified ["a"] [classConstraint "Eq" (var "a")] (var "a" --> list (var "a") --> bool))
   , binding "lookup" (quantified ["a", "b"] [classConstraint "Eq" (var "a")]
                         (var "a" --> list (tuple (var "a") (var "b")) --> app (preludeTy "Maybe") (var "b")))
   , binding "take" (quantified ["a"] [] (int --> list (var "a") --> list (var "a")))
   , binding "drop" (quantified ["a"] [] (int --> list (var "a") --> list (var "a")))
   , binding "splitAt" (quantified ["a"] [] (int --> list (var "a") --> tuple (list (var "a")) (list (var "a"))))
   , binding "replicate" (quantified ["a"] [] (int --> var "a" --> list (var "a")))
   , binding "repeat" (quantified ["a"] [] (var "a" --> list (var "a")))
   , binding "iterate" (quantified ["a"] [] ((var "a" --> var "a") --> var "a" --> list (var "a")))
   , binding "zip" (quantified ["a", "b"] [] (list (var "a") --> list (var "b") --> list (tuple (var "a") (var "b"))))
   , binding "unzip" (quantified ["a", "b"] [] (list (tuple (var "a") (var "b")) --> tuple (list (var "a")) (list (var "b"))))
   , binding "even" (quantified ["a"] [classConstraint "Integral" (var "a")] (var "a" --> bool))
   , binding "odd" (quantified ["a"] [classConstraint "Integral" (var "a")] (var "a" --> bool))
   , binding "gcd" (quantified ["a"] [classConstraint "Integral" (var "a")] (var "a" --> var "a" --> var "a"))
   , binding "fromIntegral" (quantified ["a", "b"] [classConstraint "Integral" (var "a"), classConstraint "Num" (var "b")]
                               (var "a" --> var "b"))
   , binding "^" (quantified ["a", "b"] [classConstraint "Num" (var "b"), classConstraint "Integral" (var "a")]
                    (var "a" --> var "b" --> var "b"))]

-- * Classes and instances

-- | The @Prelude@ classes with their superclass contexts, keyed both unqualified and @Prelude@-qualified
classes :: Map (AST.QualifiedName Language) (Type.Class Language)
classes = Map.fromList $ concat
   [ classEnv "Eq" []
   , classEnv "Ord" [classConstraint "Eq" (var "a")]
   , classEnv "Enum" []
   , classEnv "Bounded" []
   , classEnv "Num" []
   , classEnv "Real" []
   , classEnv "Integral" [classConstraint "Real" (var "a")]
   , classEnv "Fractional" []
   , classEnv "Show" []
   , classEnv "Functor" []
   , classEnv "Monad" []]
   where
      classEnv c context =
         [(localName c, Class context (Abstract.name "a")), (preludeName c, Class context (Abstract.name "a"))]

-- | The instances of the ground and structural types most modules use, keyed both unqualified and
-- @Prelude@-qualified by class
instances :: Map (AST.QualifiedName Language) [Type.Instance Language]
instances = Map.fromListWith (<>) $ concat
   [ instanceEnv "Eq"
        [([], bool), ([], char), ([], int), ([], integer), ([], float), ([], double), ([], ordering),
         ([], UnitType), ([], string),
         ([classConstraint "Eq" (var "a")], list (var "a")),
         ([classConstraint "Eq" (var "a")], app (preludeTy "Maybe") (var "a")),
         ([classConstraint "Eq" (var "a"), classConstraint "Eq" (var "b")], tuple (var "a") (var "b"))]
   , instanceEnv "Ord"
        [([], bool), ([], char), ([], int), ([], integer), ([], float), ([], double), ([], ordering),
         ([], UnitType), ([], string),
         ([classConstraint "Ord" (var "a")], list (var "a")),
         ([classConstraint "Ord" (var "a")], app (preludeTy "Maybe") (var "a")),
         ([classConstraint "Ord" (var "a"), classConstraint "Ord" (var "b")], tuple (var "a") (var "b"))]
   , instanceEnv "Show"
        [([], bool), ([], char), ([], int), ([], integer), ([], float), ([], double), ([], ordering),
         ([], UnitType), ([], string),
         ([classConstraint "Show" (var "a")], list (var "a")),
         ([classConstraint "Show" (var "a")], app (preludeTy "Maybe") (var "a")),
         ([classConstraint "Show" (var "a"), classConstraint "Show" (var "b")], tuple (var "a") (var "b"))]
   , instanceEnv "Num" [([], int), ([], integer), ([], float), ([], double)]
   , instanceEnv "Fractional" [([], float), ([], double)]
   , instanceEnv "Enum" [([], bool), ([], char), ([], int), ([], integer)]
   , instanceEnv "Bounded" [([], bool), ([], char), ([], int), ([], UnitType)]
   , instanceEnv "Functor" [([], app (preludeTy "Maybe") (var "a")), ([], list (var "a")), ([], app io (var "a"))]
   , instanceEnv "Monad" [([], app (preludeTy "Maybe") (var "a")), ([], list (var "a")), ([], app io (var "a"))]]
   where
      classKeys c = [localName c, preludeName c]
      instanceEnv c insts =
         [(key, [Instance context headTy | (context, headTy) <- insts]) | key <- classKeys c]
