{-# Language FlexibleContexts, FlexibleInstances, ImportQualifiedPost, LambdaCase, OverloadedStrings,
             ScopedTypeVariables, StandaloneDeriving, TypeFamilies, TypeOperators, UndecidableInstances #-}

-- | The type definitions for the type system, more convenient than the AST 'AST.Type' of the surface language.
--
-- A 'Ty' is converted from the AST by 'fromSyntax' as the checker walks a signature, and back by 'toSyntax'
-- once a type has been inferred and is handed out to be printed.

-- The comments cite the bibliography listed in "Language.Haskell.TypeSystem".

module Language.Haskell.TypeSystem.Type (
  Ty(..), TyConstraint(..), TyVarBinding(..), Instance(..), InstanceEnvironment, Class(..), ClassEnvironment,
  -- * Conversion to and from the type syntax
  fromSyntax, toSyntax, contextToSyntax,
  -- * Traversals
  freeVariables, freeVariableList, substituteTypeVariables, boundVariables, matchType) where

import Control.Applicative (ZipList(ZipList))
import Control.Monad (foldM)
import Data.Foldable (toList)
import Data.Functor.Compose (Compose (Compose, getCompose))
import Data.Functor.Identity (Identity(Identity, runIdentity))
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromJust)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.ZipNonEmpty (ZipNonEmpty(ZipNonEmpty))

import Language.Haskell.Abstract qualified as Abstract
import Language.Haskell.Extensions.Abstract qualified as Abstract (Kind, TypeVarBinding)
import Language.Haskell.Extensions.AST qualified as AST

-- Outside In §3.1, Figure 1, monotypes τ and type schemes σ ::= ∀a.Q ⇒ τ
-- | A type, as the type system understands it
data Ty l =
   TypeVariable (Abstract.Name l)
   | ConstructorType (Abstract.QualifiedName l)
   | ApplyType (Ty l) (Ty l)
   | FunctionType (Ty l) (Ty l)
   | ListType (Ty l)
   | TupleType (NonEmpty (Ty l))
   | UnitType
   | RecordType (Abstract.QualifiedName l) [(Abstract.Name l, Ty l)]
   | StrictType (Ty l)                       -- ^ a strict field's type, @!t@
   | ForallType [TyVarBinding l] (Ty l)
   | ConstrainedType [TyConstraint l] (Ty l) -- ^ a type with constrained context, @con => t@ 
   | WildcardType                            -- ^ a type of no interest, @_@
   | GroundKind                              -- ^ the kind of an ordinary value type
   | FunctionConstructor                     -- ^ the function type constructor, @(->)@

-- Outside In §3.1, Figure 1, constraints τ1 ∼ τ2, and §7.1, Figure 17, class constraints D τ
-- | A single type constraint to build up the type context
data TyConstraint l =
   ClassConstraint (Abstract.QualifiedName l) (Ty l)
   | TypeEquality (Ty l) (Ty l)

-- | A type variable bound by a @forall@, with its kind if declared and whether it is inferred
data TyVarBinding l = TyVarBinding Bool (Abstract.Name l) (Maybe (Ty l))

-- Outside In §7.1, Figure 17, class instance axiom ∀a.Q ⇒ D τ
-- | One instance of a class, with the type and the required context. There's an implicit @forall@ binding all free
-- variables.
data Instance l = Instance [TyConstraint l] (Ty l)

-- | The instances of every class in scope, keyed by the class name
type InstanceEnvironment l = Map (Abstract.QualifiedName l) [Instance l]

-- Typing Haskell in Haskell §7.2, Class Environments (Outside In §7 leaves superclasses out)
-- | One class declaration, reduced to what the constraint solver needs of it: the parameter the class is declared
-- for, and the superclass context that a constraint on the class entails for whatever the parameter stands for.
data Class l = Class [TyConstraint l] (Abstract.Name l)

-- | The superclasses of every class in scope, keyed by the class name
type ClassEnvironment l = Map (Abstract.QualifiedName l) (Class l)

deriving instance (Eq (Abstract.Name l), Eq (Abstract.QualifiedName l)) => Eq (Ty l)
deriving instance (Eq (Abstract.Name l), Eq (Abstract.QualifiedName l)) => Eq (TyConstraint l)
deriving instance (Eq (Abstract.Name l), Eq (Abstract.QualifiedName l)) => Eq (TyVarBinding l)
deriving instance (Show (Abstract.Name l), Show (Abstract.QualifiedName l)) => Show (Ty l)
deriving instance (Show (Abstract.Name l), Show (Abstract.QualifiedName l)) => Show (TyConstraint l)
deriving instance (Show (Abstract.Name l), Show (Abstract.QualifiedName l)) => Show (TyVarBinding l)
deriving instance (Eq (Abstract.Name l), Eq (Abstract.QualifiedName l)) => Eq (Instance l)
deriving instance (Show (Abstract.Name l), Show (Abstract.QualifiedName l)) => Show (Instance l)
deriving instance (Eq (Abstract.Name l), Eq (Abstract.QualifiedName l)) => Eq (Class l)
deriving instance (Show (Abstract.Name l), Show (Abstract.QualifiedName l)) => Show (Class l)

-- | Converts the surface type syntax to the type system's type.
fromSyntax :: (Abstract.Name l ~ AST.Name l, Abstract.QualifiedName l ~ AST.QualifiedName l,
               Abstract.Type l ~ AST.Type l, Abstract.Kind l ~ AST.Type l,
               Abstract.Context l ~ AST.Context l, Abstract.Constructor l ~ AST.Constructor l,
               Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
               Show (AST.Constructor l l Identity Identity),
               Show (AST.Context l l Identity Identity),
               Show (AST.TypeVarBinding l l Identity Identity),
               Show (AST.Type l l Identity Identity))
           => AST.Type l l Identity Identity -> Ty l
fromSyntax = \case
  AST.TypeVariable name -> TypeVariable name
  AST.ConstructorType (Identity con) -> constructorFromSyntax con
  AST.FunctionType (Identity from) (Identity to) -> FunctionType (fromSyntax from) (fromSyntax to)
  AST.LinearFunctionType (Identity from) (Identity to) -> FunctionType (fromSyntax from) (fromSyntax to)
  AST.TypeApplication (Identity f) (Identity arg) -> ApplyType (fromSyntax f) (fromSyntax arg)
  AST.InfixTypeApplication (Identity left) op (Identity right)
    -> ConstructorType op `ApplyType` fromSyntax left `ApplyType` fromSyntax right
  AST.ListType (Identity item) -> ListType $ fromSyntax item
  AST.TupleType (ZipNonEmpty items) -> TupleType (fromSyntax . runIdentity <$> items)
  AST.StrictType (Identity t) -> StrictType $ fromSyntax t
  AST.LazyType _ (Identity t) -> fromSyntax t
  AST.ForallType bindings (Identity body)
    -> ForallType (bindingFromSyntax . runIdentity <$> toList bindings) (fromSyntax body)
  AST.ConstrainedType (Identity context) (Identity body)
    -> ConstrainedType (contextFromSyntax context) (fromSyntax body)
  AST.TypeWildcard -> WildcardType
  AST.GroundTypeKind -> GroundKind
  AST.FunctionConstructorType -> FunctionConstructor
  AST.TypeKind (Identity t) -> fromSyntax t
  AST.KindedType (Identity t) _kind -> fromSyntax t
  t -> error ("Unsupported type " <> show t)

constructorFromSyntax :: (Abstract.QualifiedName l ~ AST.QualifiedName l,
                      Show (AST.Constructor l l Identity Identity))
                      => AST.Constructor l l Identity Identity -> Ty l
constructorFromSyntax = \case
  AST.ConstructorReference name -> ConstructorType name
  AST.UnitConstructor -> UnitType
  con -> error ("Unsupported constructor " <> show con)

bindingFromSyntax :: (Abstract.Name l ~ AST.Name l, Abstract.QualifiedName l ~ AST.QualifiedName l,
                      Abstract.Type l ~ AST.Type l, Abstract.Kind l ~ AST.Type l,
                      Abstract.Context l ~ AST.Context l, Abstract.Constructor l ~ AST.Constructor l,
                      Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
                      Show (AST.Constructor l l Identity Identity),
                      Show (AST.Context l l Identity Identity),
                      Show (AST.TypeVarBinding l l Identity Identity),
                      Show (AST.Type l l Identity Identity))
                  => AST.TypeVarBinding l l Identity Identity -> TyVarBinding l
bindingFromSyntax = \case
  AST.ImplicitlyKindedTypeVariable inferred name -> TyVarBinding inferred name Nothing
  AST.ExplicitlyKindedTypeVariable inferred name (Identity kind)
    -> TyVarBinding inferred name $ Just $ fromSyntax kind
  binding -> error ("Unsupported binding " <> show binding)

contextFromSyntax :: (Abstract.Name l ~ AST.Name l, Abstract.QualifiedName l ~ AST.QualifiedName l,
                      Abstract.Type l ~ AST.Type l, Abstract.Kind l ~ AST.Type l,
                      Abstract.Context l ~ AST.Context l, Abstract.Constructor l ~ AST.Constructor l,
                      Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
                      Show (AST.Constructor l l Identity Identity),
                      Show (AST.Context l l Identity Identity),
                      Show (AST.TypeVarBinding l l Identity Identity),
                      Show (AST.Type l l Identity Identity))
                  => AST.Context l l Identity Identity -> [TyConstraint l]
contextFromSyntax = \case
  AST.NoContext -> []
  AST.ClassConstraint name (Identity arg) -> [ClassConstraint name $ fromSyntax arg]
  AST.TypeEquality (Identity left) (Identity right) -> [TypeEquality (fromSyntax left) (fromSyntax right)]
  AST.Constraints cons -> foldMap (contextFromSyntax . runIdentity) (toList cons)
  context -> error ("Unsupported context " <> show context)

-- | Converts a type back into the syntax, so that it can be printed the way the parser would have read it
toSyntax :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l, Abstract.QualifiedName l ~ AST.QualifiedName l,
             Abstract.Type l ~ AST.Type l, Abstract.Kind l ~ AST.Type l, Abstract.Context l ~ AST.Context l,
             Abstract.Constructor l ~ AST.Constructor l, Abstract.TypeVarBinding l ~ AST.TypeVarBinding l)
         => Ty l -> AST.Type l l Identity Identity
toSyntax = \case
  TypeVariable name -> AST.TypeVariable name
  ConstructorType name -> constructorType name
  ApplyType f arg -> AST.TypeApplication (Identity $ toSyntax f) (Identity $ toSyntax arg)
  FunctionType from to -> AST.FunctionType (Identity $ toSyntax from) (Identity $ toSyntax to)
  ListType item -> AST.ListType (Identity $ toSyntax item)
  TupleType items -> AST.TupleType (ZipNonEmpty $ Identity . toSyntax <$> items)
  UnitType -> AST.ConstructorType (Identity AST.UnitConstructor)
  RecordType name _fields -> constructorType name
  StrictType t -> AST.StrictType (Identity $ toSyntax t)
  ForallType bindings body ->
    AST.ForallType (ZipList $ Identity . bindingToSyntax <$> bindings) (Identity $ toSyntax body)
  ConstrainedType constraints body ->
    AST.ConstrainedType (Identity $ contextToSyntax constraints) (Identity $ toSyntax body)
  WildcardType -> AST.TypeWildcard
  GroundKind -> AST.GroundTypeKind
  FunctionConstructor -> AST.FunctionConstructorType
  where constructorType = AST.ConstructorType . Identity . AST.ConstructorReference

bindingToSyntax :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l,
                    Abstract.QualifiedName l ~ AST.QualifiedName l, Abstract.Type l ~ AST.Type l,
                    Abstract.Kind l ~ AST.Type l,
                    Abstract.Context l ~ AST.Context l, Abstract.Constructor l ~ AST.Constructor l,
                    Abstract.TypeVarBinding l ~ AST.TypeVarBinding l)
                => TyVarBinding l -> AST.TypeVarBinding l l Identity Identity
bindingToSyntax (TyVarBinding inferred name Nothing) = AST.ImplicitlyKindedTypeVariable inferred name
bindingToSyntax (TyVarBinding inferred name (Just kind)) =
  AST.ExplicitlyKindedTypeVariable inferred name (Identity $ toSyntax kind)

-- | Converts a context back into the syntax
contextToSyntax :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l,
                    Abstract.QualifiedName l ~ AST.QualifiedName l, Abstract.Type l ~ AST.Type l,
                    Abstract.Kind l ~ AST.Type l,
                    Abstract.Context l ~ AST.Context l, Abstract.Constructor l ~ AST.Constructor l,
                    Abstract.TypeVarBinding l ~ AST.TypeVarBinding l)
                => [TyConstraint l] -> AST.Context l l Identity Identity
contextToSyntax [] = AST.NoContext
contextToSyntax constraints = AST.Constraints (ZipList $ Identity . constraintToSyntax <$> constraints)
  where constraintToSyntax (ClassConstraint name arg) = AST.ClassConstraint name (Identity $ toSyntax arg)
        constraintToSyntax (TypeEquality left right) =
          AST.TypeEquality (Identity $ toSyntax left) (Identity $ toSyntax right)

-- Outside In §3.1, Figure 1, ftv(·)
-- | The type variables free in the given type
freeVariables :: Ord (Abstract.Name l) => Ty l -> Set (Abstract.Name l)
freeVariables = Set.fromList . freeVariableList

-- | The type variables free in the given type, in the order of their first appearance and with repetitions
freeVariableList :: Eq (Abstract.Name l) => Ty l -> [Abstract.Name l]
freeVariableList = \case
  TypeVariable name -> [name]
  ConstructorType{} -> []
  ApplyType f arg -> freeVariableList f <> freeVariableList arg
  FunctionType from to -> freeVariableList from <> freeVariableList to
  ListType item -> freeVariableList item
  TupleType items -> foldMap freeVariableList items
  UnitType -> []
  RecordType _ fields -> foldMap freeVariableList (Compose fields)
  StrictType t -> freeVariableList t
  ForallType bindings body ->
    filter (`notElem` boundVariables bindings) (foldMap bindingKindVariables bindings <> freeVariableList body)
  ConstrainedType constraints body -> foldMap constraintVariables constraints <> freeVariableList body
  WildcardType -> []
  GroundKind -> []
  FunctionConstructor -> []
  where constraintVariables (ClassConstraint _ arg) = freeVariableList arg
        constraintVariables (TypeEquality left right) = freeVariableList left <> freeVariableList right
        bindingKindVariables (TyVarBinding _ _ kind) = foldMap freeVariableList kind

-- | The type variables the given @forall@ bindings bind
boundVariables :: [TyVarBinding l] -> [Abstract.Name l]
boundVariables bindings = [name | TyVarBinding _ name _ <- bindings]

-- Typing Haskell in Haskell §6, Unification and Matching, match
-- | Matches the given type pattern against the argument type, returning the bindings of the pattern's type variables
-- that turn the pattern into the type. The matching is one-way: a variable of the /pattern/ stands for any type, but
-- a variable of the matched type is matched only by the same variable in the pattern.
matchType :: (Ord (Abstract.Name l), Eq (Abstract.QualifiedName l))
          => Ty l -> Ty l -> Maybe (Map (Abstract.Name l) (Ty l))
matchType = match Map.empty
  where
    match bindings pattern t = case (pattern, t) of
      (TypeVariable name, _) -> case Map.lookup name bindings of
        Nothing -> Just (Map.insert name t bindings)
        -- a variable the pattern repeats must stand for the same type throughout
        Just bound | bound == t -> Just bindings
                   | otherwise -> Nothing
      (ConstructorType name, _) | Just name' <- typeConstructorName t, name == name' -> Just bindings
      (RecordType name _, _) | Just name' <- typeConstructorName t, name == name' -> Just bindings
      (ApplyType p1 p2, ApplyType t1 t2) -> match bindings p1 t1 >>= \bs-> match bs p2 t2
      (FunctionType p1 p2, FunctionType t1 t2) -> match bindings p1 t1 >>= \bs-> match bs p2 t2
      (ListType p1, ListType t1) -> match bindings p1 t1
      (StrictType p1, StrictType t1) -> match bindings p1 t1
      (TupleType ps, TupleType ts)
        | length ps == length ts -> foldM (\bs (p, t')-> match bs p t') bindings (NonEmpty.zip ps ts)
      (UnitType, UnitType) -> Just bindings
      (GroundKind, GroundKind) -> Just bindings
      (FunctionConstructor, FunctionConstructor) -> Just bindings
      _ -> Nothing
    -- a record type is nominal, so it is the same type as the plain constructor type of the same name
    typeConstructorName (ConstructorType name) = Just name
    typeConstructorName (RecordType name _) = Just name
    typeConstructorName _ = Nothing

-- Typing Haskell in Haskell §5, Substitutions
-- | Replaces every /free/ occurrence of a type variable bound by the given map with the type it is bound to, and
-- then substitutes inside the replacement as well. A variable is never expanded within its own replacement, so a
-- cyclic map leaves the variable in place instead of diverging.
substituteTypeVariables :: Ord (Abstract.Name l) => Map (Abstract.Name l) (Ty l) -> Ty l -> Ty l
substituteTypeVariables substitution = substitute
  where substitute t@(TypeVariable name) =
          maybe t (substituteTypeVariables $ Map.delete name substitution) (Map.lookup name substitution)
        substitute (ApplyType f arg) = ApplyType (substitute f) (substitute arg)
        substitute (FunctionType from to) = FunctionType (substitute from) (substitute to)
        substitute (ListType item) = ListType (substitute item)
        substitute (TupleType items) = TupleType (substitute <$> items)
        substitute (RecordType name fields) = RecordType name (getCompose $ substitute <$> Compose fields)
        substitute (StrictType t) = StrictType (substitute t)
        substitute (ForallType bindings body) =
          -- the bound variables shadow the substitution inside the quantified type
          ForallType (substituteBinding <$> bindings) (substituteTypeVariables unshadowed body)
          where unshadowed = substitution `Map.withoutKeys` Set.fromList (boundVariables bindings)
                substituteBinding (TyVarBinding inferred name kind) =
                  TyVarBinding inferred name (substituteTypeVariables unshadowed <$> kind)
        substitute (ConstrainedType constraints body) =
          ConstrainedType (substituteConstraint <$> constraints) (substitute body)
          where substituteConstraint (ClassConstraint name arg) = ClassConstraint name (substitute arg)
                substituteConstraint (TypeEquality left right) = TypeEquality (substitute left) (substitute right)
        substitute t@ConstructorType{} = t
        substitute t@UnitType = t
        substitute t@WildcardType = t
        substitute t@GroundKind = t
        substitute t@FunctionConstructor = t
