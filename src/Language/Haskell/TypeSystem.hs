{-# Language DataKinds, DuplicateRecordFields, FlexibleContexts, FlexibleInstances, ImportQualifiedPost, LambdaCase,
             MultiParamTypeClasses, NamedFieldPuns, NoFieldSelectors, OverloadedRecordDot, OverloadedStrings,
             ScopedTypeVariables, StandaloneDeriving, TypeApplications, TypeFamilies, TypeOperators,
             UndecidableInstances #-}

-- | Type system, OutsideIn(X) formulated as an attribute grammar

-- The comments in this module and in "Language.Haskell.TypeSystem.Constraints" and
-- "Language.Haskell.TypeSystem.Type" cite the sections, figures, and rules of the following works:
--
-- [Outside In] Dimitrios Vytiniotis, Simon Peyton Jones, Tom Schrijvers, and Martin Sulzmann.
--   /OutsideIn(X): Modular type inference with local assumptions./ Journal of Functional Programming 21(4–5),
--   2011. The section and figure numbers follow the version of 24 March 2011,
--   <https://www.microsoft.com/en-us/research/wp-content/uploads/2016/02/jfp-outsidein.pdf>
--
-- [Typing Haskell in Haskell] Mark P. Jones. /Typing Haskell in Haskell./ Haskell Workshop, 1999; the section
--   numbers follow the revised version of November 2000, <https://web.cecs.pdx.edu/~mpj/thih/>
--
-- [Haskell 2010] Simon Marlow (editor). /Haskell 2010 Language Report./ 2010,
--   <https://www.haskell.org/onlinereport/haskell2010/>

module Language.Haskell.TypeSystem (
  checkExpression, checkModule,
  TypeMap(..), LocalTypeMap(..), TypeErrors,
  InstanceEnvironment, ClassEnvironment) where

import Control.Applicative (ZipList(ZipList, getZipList), liftA3)
import Data.Bifunctor (bimap, first)
import Data.Coerce (coerce)
import Data.Either.Validation (Validation(Failure, Success), validationToEither)
import Data.Foldable (fold, toList)
import Data.Functor ((<&>))
import Data.Functor.Compose (Compose(Compose, getCompose))
import Data.Functor.Identity (Identity(Identity, runIdentity))
import Data.Kind (Type)
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty((:|)), nonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Monoid (Ap(Ap), Endo(Endo), Sum(Sum))
import Data.Semigroup.Union (UnionWith(..))
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Data.ZipNonEmpty (ZipNonEmpty(ZipNonEmpty))
import Rank2 qualified
import Transformation qualified
import Transformation (Transformation)
import Transformation.AG qualified as AG
import Transformation.AG.Dimorphic qualified as Di
import Transformation.Deep qualified as Deep
import Transformation.Full qualified as Full
import Transformation.Rank2 qualified

import Language.Haskell.Binder (Binder(Binder))
import Language.Haskell.Binder qualified as Binder
import Language.Haskell.Extensions.Abstract qualified as Abstract
import Language.Haskell.Reserializer qualified as Reserializer
import Language.Haskell.Extensions as Extensions (Extension(OverloadedStrings, RebindableSyntax))
import Language.Haskell.Extensions.AST qualified as AST
import Language.Haskell.TypeSystem.Constraints (
  ConstraintCollection, DefaultConstraints, TypeError(..), TypeErrors)
import Language.Haskell.TypeSystem.Constraints qualified as Constraints
import Language.Haskell.TypeSystem.Type (
  Class(Class), ClassEnvironment, Instance(Instance), InstanceEnvironment,
  Ty(..), TyConstraint(..), TyVarBinding(..),
  freeVariableList, freeVariables, substituteTypeVariables, toSyntax)

checkModule :: forall l pos s con. (
  Abstract.Haskell l,
  Abstract.Name l ~ AST.Name l,
  Abstract.ModuleName l ~ AST.ModuleName l,
  Abstract.QualifiedName l ~ AST.QualifiedName l,
  Abstract.Module l ~ AST.Module l,
  Abstract.Export l ~ AST.Export l,
  Abstract.Import l ~ AST.Import l,
  Abstract.ImportSpecification l ~ AST.ImportSpecification l,
  Abstract.ImportItem l ~ AST.ImportItem l,
  Abstract.Declaration l ~ AST.Declaration l,
  Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
  Abstract.Type l ~ AST.Type l,
  Abstract.Kind l ~ AST.Type l,
  Abstract.Context l ~ AST.Context l,
  Abstract.Expression l ~ AST.Expression l,
  Abstract.FieldBinding l ~ AST.FieldBinding l,
  Abstract.Value l ~ AST.Value l,
  Abstract.CaseAlternative l ~ AST.CaseAlternative l,
  Abstract.LambdaCasesAlternative l ~ AST.LambdaCasesAlternative l,
  Abstract.Statement l ~ AST.Statement l,
  Abstract.EquationLHS l ~ AST.EquationLHS l,
  Abstract.EquationRHS l ~ AST.EquationRHS l,
  Abstract.GuardedExpression l ~ AST.GuardedExpression l,
  Abstract.FieldDeclaration l ~ AST.FieldDeclaration l,
  Abstract.TypeLHS l ~ AST.TypeLHS l,
  Abstract.ClassInstanceLHS l ~ AST.ClassInstanceLHS l,
  Abstract.PatternLHS l ~ AST.PatternLHS l,
  Abstract.PatternEquationLHS l ~ AST.PatternEquationLHS l,
  Abstract.PatternEquationClause l ~ AST.PatternEquationClause l,
  Abstract.FunctionalDependency l ~ AST.FunctionalDependency l,
  Abstract.DerivingClause l ~ AST.DerivingClause l,
  Abstract.DerivingStrategy l ~ AST.DerivingStrategy l,
  Abstract.DataConstructor l ~ AST.DataConstructor l,
  Abstract.GADTConstructor l ~ AST.GADTConstructor l,
  Abstract.Constructor l ~ AST.Constructor l,
  Abstract.Pattern l ~ AST.Pattern l,
  Abstract.FieldPattern l ~ AST.FieldPattern l,
  Show pos,
  l ~ AST.Language,
  con ~ DefaultConstraints l pos)
  => Map Extension Bool
  -> Binder.ModuleEnvironment l
  -> Binder.Environment l
  -> Map (AST.ModuleName l) (LocalTypeMap l pos con)
  -> TypeMap l pos con
  -> InstanceEnvironment l
  -> ClassEnvironment l
  -> Wrap l pos s (AST.Module l l (Wrap l pos s) (Wrap l pos s))
  -> (Either (TypeErrors l pos con) (LocalTypeMap l pos con), Binder.LocalEnvironment l)
checkModule extensions binderModuleEnv binderEnv moduleBindings bindings instances superclasses m =
  bimap validationToEither Binder.localBindings $ AG.syn
  $ (transformation Full.<$> m) Rank2.$ AG.Inherited ((moduleBindings, env), (extensions, binderEnv))
  where env = TypeEnv{
          bindings,
          instances,
          superclasses,
          freshVarPrefix = "",
          constraints = mempty :: DefaultConstraints l pos}
        transformation = AG.Knit (TypeCheck{extensions} :: TypeCheck l pos s con, Di.Auto $ Binder binderModuleEnv)

checkExpression :: forall l pos s con. (
  Abstract.Haskell l,
  Abstract.Name l ~ AST.Name l,
  Abstract.ModuleName l ~ AST.ModuleName l,
  Abstract.QualifiedName l ~ AST.QualifiedName l,
  Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
  Abstract.Type l ~ AST.Type l,
  Abstract.Kind l ~ AST.Type l,
  Abstract.Context l ~ AST.Context l,
  Abstract.Expression l ~ AST.Expression l,
  Abstract.FieldBinding l ~ AST.FieldBinding l,
  Abstract.Value l ~ AST.Value l,
  Abstract.CaseAlternative l ~ AST.CaseAlternative l,
  Abstract.LambdaCasesAlternative l ~ AST.LambdaCasesAlternative l,
  Abstract.Statement l ~ AST.Statement l,
  Abstract.EquationLHS l ~ AST.EquationLHS l,
  Abstract.EquationRHS l ~ AST.EquationRHS l,
  Abstract.GuardedExpression l ~ AST.GuardedExpression l,
  Abstract.Declaration l ~ AST.Declaration l,
  Abstract.FieldDeclaration l ~ AST.FieldDeclaration l,
  Abstract.TypeLHS l ~ AST.TypeLHS l,
  Abstract.ClassInstanceLHS l ~ AST.ClassInstanceLHS l,
  Abstract.PatternLHS l ~ AST.PatternLHS l,
  Abstract.PatternEquationLHS l ~ AST.PatternEquationLHS l,
  Abstract.PatternEquationClause l ~ AST.PatternEquationClause l,
  Abstract.FunctionalDependency l ~ AST.FunctionalDependency l,
  Abstract.DerivingClause l ~ AST.DerivingClause l,
  Abstract.DerivingStrategy l ~ AST.DerivingStrategy l,
  Abstract.DataConstructor l ~ AST.DataConstructor l,
  Abstract.GADTConstructor l ~ AST.GADTConstructor l,
  Abstract.Constructor l ~ AST.Constructor l,
  Abstract.Pattern l ~ AST.Pattern l,
  Abstract.FieldPattern l ~ AST.FieldPattern l,
  Show pos,
  l ~ AST.Language,
  con ~ DefaultConstraints l pos)
  => Map Extension Bool
  -> Map (AST.QualifiedName l) (Ty l)
  -> Map (AST.QualifiedName l) (Ty l)
  -> InstanceEnvironment l
  -> ClassEnvironment l
  -> Wrap l pos s (AST.Expression l l (Wrap l pos s) (Wrap l pos s))
  -> Either (TypeErrors l pos con) (AST.Type l l Identity Identity)
checkExpression extensions typeBindings valueBindings instances superclasses e@((pos, _, _), _) =
  toSyntax <$> (validationToEither (AG.syn $ (transformation Full.<$> e) Rank2.$ AG.Inherited env) >>= solveType)
  where env :: TypeEnv l pos con
        env = TypeEnv{
          bindings = TypeMap{
              typeBindings,
              valueBindings,
              errors= mempty},
          instances,
          superclasses,
          freshVarPrefix = "a",
          constraints = mempty}
        transformation = AG.Knit (TypeCheck{extensions} :: TypeCheck l pos s con)
        -- Outside In §3.5.3, Figure 7, Bind rule, with Qgiven = ε
        solveType (t, con) = case Constraints.simplify (globalConstraints env) mempty con of
          (con', bindings, [])
            | solved <- substituteTypeVariables bindings t,
              renamings <- Constraints.canonicalRenaming solved
            -> Right
               $ ConstrainedType
                  (fst $ Constraints.toContext $ Constraints.renameTypeVariables renamings con')
                  (substituteTypeVariables (TypeVariable <$> renamings) solved)
          (_, _, mismatch : mismatches) -> Left ((pos, mismatch) :| [(pos, m) | m <- mismatches])

-- | Transformation for checking and inference of types. The @con@ parameter is for constraints.
data TypeCheck l pos s con = TypeCheck{
  extensions :: Map Extension Bool}

data TypeMap l pos con = TypeMap{
  typeBindings :: Map (AST.QualifiedName l) (Ty l),
  valueBindings :: Map (AST.QualifiedName l) (Ty l),
  errors :: [(pos, TypeError l con)]}

instance Semigroup (TypeMap l pos con) where
  m1 <> m2 = TypeMap{
    typeBindings = m1.typeBindings <> m2.typeBindings,
    valueBindings = m1.valueBindings <> m2.valueBindings,
    errors = m1.errors <> m2.errors}

instance Monoid (TypeMap l pos con) where
  mempty = TypeMap{
    typeBindings = mempty,
    valueBindings = mempty,
    errors = mempty}

data LocalTypeMap l pos con = LocalTypeMap{
  typeBindings :: Map (AST.Name l) (Ty l),
  valueBindings :: Map (AST.Name l) (Ty l),
  errors :: [(pos, TypeError l con)]}

instance Semigroup (LocalTypeMap l pos con) where
  m1 <> m2 = LocalTypeMap{
    typeBindings = m1.typeBindings <> m2.typeBindings,
    valueBindings = m1.valueBindings <> m2.valueBindings,
    errors = m1.errors <> m2.errors}

instance Monoid (LocalTypeMap l pos con) where
  mempty = LocalTypeMap{
    typeBindings = mempty,
    valueBindings = mempty,
    errors = mempty}

-- | The type environment maps variables to their types
data TypeEnv l pos con = TypeEnv{
  freshVarPrefix :: String,
  bindings :: TypeMap l pos con,
  -- Outside In §3.1, Figure 1, top-level axiom schemes Q
  -- | the instances the constraint solver can discharge the class constraints with. Unlike the bindings they are
  -- not scoped by name, so they are kept apart from them.
  instances :: InstanceEnvironment l,
  -- | the superclasses of the classes in scope
  superclasses :: ClassEnvironment l,
  constraints :: con}

type Wrap l pos s = Reserializer.Wrapped pos s

instance AG.Attribution (TypeCheck l pos s con) where
  type Origin (TypeCheck l pos s con) = Wrap l pos s

type instance AG.Atts (AG.Inherited (TypeCheck l pos s con)) g = InhAtts pos s con g
type instance AG.Atts (AG.Synthesized (TypeCheck l pos s con)) g = SynAtts l pos s con g

type family InhAtts pos s con (g :: (Type -> Type) -> (Type -> Type) -> Type) where
  InhAtts pos s con (AST.Module l l) = (Map (AST.ModuleName l) (LocalTypeMap l pos con), TypeEnv l pos con)
  InhAtts pos s con (AST.Import l l) = Map (AST.ModuleName l) (LocalTypeMap l pos con)
  InhAtts pos s con (AST.ImportSpecification l l) = ()
  InhAtts pos s con (AST.ImportItem l l) = ()
  InhAtts pos s con (Deep.Const2 (AST.Members l)) = ()
  InhAtts pos s con (AST.Declaration l l) = (TypeEnv l pos con, DeclarationAttributes l pos s con)
  InhAtts pos s con (AST.DataConstructor l l) = (Ty l, [TyVarBinding l], TypeEnv l pos con)
  InhAtts pos s con (AST.GuardedExpression l l) = (StatementConstraintBuilder l pos con, TypeEnv l pos con)
  InhAtts pos s con (AST.Statement l l) = (StatementConstraintBuilder l pos con, TypeEnv l pos con)
  InhAtts pos s con _ = TypeEnv (Constraints.Language con) pos con

type family SynAtts l pos s con g where
  SynAtts l pos s con (AST.Module l l) = Validation (TypeErrors l pos con) (LocalTypeMap l pos con)
  SynAtts l pos s con (AST.Export l l) = LocalTypeMap l pos con
  SynAtts l pos s con (AST.Import l l) = TypeMap l pos con
  SynAtts l pos s con (AST.ImportSpecification l l) = ()
  SynAtts l pos s con (AST.ImportItem l l) = ()
  SynAtts l pos s con (Deep.Const2 (AST.Members l)) = ()
  SynAtts l pos s con (AST.Expression l l) = Validation (TypeErrors l pos con) (Ty l, con)
  SynAtts l pos s con (AST.Value l l) = Validation (TypeErrors l pos con) (Ty l, con)
  SynAtts l pos s con (AST.FieldBinding l l) = Validation (TypeErrors l pos con) (AST.QualifiedName l, Ty l, con)
  SynAtts l pos s con (AST.Constructor l l) = Validation (TypeErrors l pos con) (Ty l, con)
  SynAtts l pos s con (AST.Pattern l l) = (AST.Name l, LocalTypeMap l pos con, con)
  SynAtts l pos s con (AST.PatternEquationLHS l l) = (LocalTypeMap l pos con, con)
  SynAtts l pos s con (AST.PatternEquationClause l l) = Validation (TypeErrors l pos con) (LocalTypeMap l pos con, con)
  SynAtts l pos s con (AST.FieldPattern l l) = (AST.QualifiedName l, LocalTypeMap l pos con, con)
  SynAtts l pos s con (AST.GuardedExpression l l) =
    Validation (TypeErrors l pos con) (Ty l, con)
  SynAtts l pos s con (AST.LambdaCasesAlternative l l) =
    Validation (TypeErrors l pos con) ([AST.Name l], LocalTypeMap l pos con, Ty l, con)
  SynAtts l pos s con (AST.CaseAlternative l l) =
    Validation (TypeErrors l pos con) (Ty l, Ty l, con)
  SynAtts l pos s con (AST.Statement l l) = Validation (TypeErrors l pos con) (LocalTypeMap l pos con, con)
  SynAtts l pos s con (AST.EquationLHS l l) = EquationLHSAttributes l pos con
  SynAtts l pos s con (AST.EquationRHS l l) = Validation (TypeErrors l pos con) (Ty l, con)
  SynAtts l pos s con (AST.Declaration l l) = DeclarationAttributes l pos s con
  SynAtts l pos s con (AST.FieldDeclaration l l) = LocalTypeMap l pos con
  SynAtts l pos s con (AST.DataConstructor l l) =
    Validation (TypeErrors l pos con) (AST.Name l, Ty l, LocalTypeMap l pos con)
  SynAtts l pos s con (AST.GADTConstructor l l) = LocalTypeMap l pos con
  SynAtts l pos s con (AST.Type l l) = Validation (TypeErrors l pos con) (Ty l)
  SynAtts l pos s con (AST.TypeLHS l l) =
    Validation (TypeErrors l pos con) (AST.Name l, [(AST.Name l, Bool, Maybe (Ty l))])
  SynAtts l pos s con (AST.TypeVarBinding l l) =
    Validation (TypeErrors l pos con) (AST.Name l, Bool, Maybe (Ty l))
  SynAtts l pos s con (AST.Context l l) = Validation (TypeErrors l pos con) ([TyConstraint l], con)
  SynAtts l pos s con (AST.ClassInstanceLHS l l) =
    Validation (TypeErrors l pos con) (AST.QualifiedName l, [Ty l])
  SynAtts l pos s con _ = Validation (TypeErrors l pos con) ()

type StatementConstraintBuilder l pos con =
  TypeEnv l pos con -> Maybe (Ty l) -> Ty l -> con

data DeclarationAttributes l pos s con = DeclarationAttributes{
  initial :: LocalTypeMap l pos con,
  declared :: LocalTypeMap l pos con,
  -- | Inferred types and constraints
  inferred :: LocalTypeMap l pos con,
  constraints :: con}

data EquationLHSAttributes l pos con = EquationLHSAttributes {
  lhsTypeName :: AST.Name l,
  argTypeNames :: [AST.Name l],
  globalBindings :: Map (AST.Name l) (Ty l),
  localBindings :: LocalTypeMap l pos con,
  constraints :: con}

instance Semigroup con => Semigroup (DeclarationAttributes l pos s con) where
  atts1 <> atts2 = DeclarationAttributes{
    initial = atts1.initial <> atts2.initial,
    declared = atts1.declared <> atts2.declared,
    inferred = atts1.inferred <> atts2.inferred,
    constraints = atts1.constraints <> atts2.constraints}

instance Monoid con => Monoid (DeclarationAttributes l pos s con) where
  mempty = DeclarationAttributes{
    initial = mempty,
    declared = mempty,
    inferred = mempty,
    constraints = mempty}

instance {-# OVERLAPS #-} (
  Abstract.Haskell l, Abstract.Name l ~ AST.Name l,
  Abstract.ModuleName l ~ AST.ModuleName l,
  Abstract.QualifiedName l ~ AST.QualifiedName l,
  ConstraintCollection con,
  Constraints.Language con ~ l
  ) => AG.At (TypeCheck l pos s con, Di.Auto (Binder l (Wrap l pos s))) (AST.Export l l) where
  attribution (TypeCheck{}, b) node@(_, x) (AG.Inherited (TypeEnv{bindings}, binds), expSyn) =
    (AG.Synthesized (Map.foldMapWithKey replicate binderExports, binderSyn), error "AST.Export node has no children")
    where (AG.Synthesized binderSyn, _) =
            AG.attribution b node (AG.Inherited binds, AG.Synthesized . snd . AG.syn Rank2.<$> expSyn)
          UnionWith binderExports = Binder.boundNames (Binder.exportedNames binderSyn)
          replicate name Binder.TypeBinding{} = LocalTypeMap{
            typeBindings = foldMap (Map.singleton $ Binder.baseName name) (Map.lookup name bindings.typeBindings),
            valueBindings = mempty,
            errors = mempty}
          replicate name Binder.ValueBinding{} = LocalTypeMap{
            typeBindings = mempty,
            valueBindings = foldMap (Map.singleton $ Binder.baseName name) (Map.lookup name bindings.valueBindings),
            errors = mempty}
          replicate name Binder.PatternBinding{} = LocalTypeMap{
            typeBindings = mempty,
            valueBindings = foldMap (Map.singleton $ Binder.baseName name) (Map.lookup name bindings.valueBindings),
            errors = mempty}
          replicate name _ = LocalTypeMap{
            typeBindings = foldMap (Map.singleton $ Binder.baseName name) (Map.lookup name bindings.typeBindings),
            valueBindings = foldMap (Map.singleton $ Binder.baseName name) (Map.lookup name bindings.valueBindings),
            errors = mempty}

instance {-# OVERLAPS #-} (
  Abstract.Haskell l,
  Abstract.Name l ~ AST.Name l, Abstract.ModuleName l ~ AST.ModuleName l,
  Abstract.QualifiedName l ~ AST.QualifiedName l,
  Abstract.ImportSpecification l ~ AST.ImportSpecification l
  ) => AG.At (TypeCheck l pos s con, Di.Auto (Binder l (Wrap l pos s))) (AST.Import l l) where
  attribution (t1, t2) x@(_, AST.Import safe qualified package name alias spec) (AG.Inherited (i1, i2), s) =
    (AG.Synthesized $ crossSyn s1 s2, Rank2.liftA2 pairInh i1' i2')
    where (AG.Synthesized s1, i1') = AG.attribution t1 x (AG.Inherited i1, AG.Synthesized . fst . AG.syn Rank2.<$> s)
          (AG.Synthesized s2, i2') = AG.attribution t2 x (AG.Inherited i2, AG.Synthesized . snd . AG.syn Rank2.<$> s)
          pairInh (AG.Inherited inh1) (AG.Inherited inh2) = AG.Inherited (inh1, inh2)
          crossSyn _ bsyn =
            (intersect (Map.findWithDefault mempty name i1) (Binder.boundNames $ Binder.importedNames bsyn), bsyn)
          intersect LocalTypeMap{typeBindings, valueBindings} (UnionWith boundEnv) =
            Map.foldMapWithKey importBinding boundEnv
            where importBinding name Binder.TypeBinding{} = TypeMap{
                    typeBindings= foldMap (Map.singleton name) (Map.lookup (Binder.baseName name) typeBindings),
                    valueBindings= mempty,
                    errors = mempty}
                  importBinding name Binder.ValueBinding{} = TypeMap{
                    typeBindings= mempty,
                    valueBindings= foldMap (Map.singleton name) (Map.lookup (Binder.baseName name) valueBindings),
                    errors = mempty}
                  importBinding name Binder.PatternBinding{} = TypeMap{
                    typeBindings= mempty,
                    valueBindings= foldMap (Map.singleton name) (Map.lookup (Binder.baseName name) valueBindings),
                    errors = mempty}
                  importBinding name _ = TypeMap{
                    typeBindings= foldMap (Map.singleton name) (Map.lookup (Binder.baseName name) typeBindings),
                    valueBindings= foldMap (Map.singleton name) (Map.lookup (Binder.baseName name) valueBindings),
                    errors = mempty}

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Module l ~ AST.Module l,
          Abstract.Export l ~ AST.Export l,
          Abstract.Import l ~ AST.Import l,
          Abstract.Declaration l ~ AST.Declaration l,
          Abstract.Context l ~ AST.Context l,
          Abstract.Type l ~ AST.Type l,
          ConstraintCollection con,
          Constraints.Language con ~ l,
          Constraints.Position con ~ pos) =>
         AG.At (TypeCheck l pos s con) (AST.Module l l) where
  attribution
    t@TypeCheck{}
    (_, AST.AnonymousModule imports declarations)
    (AG.Inherited env, AST.AnonymousModule impSyns bodySyns)
    =
    -- Haskell 2010 §5.1: a module without a header exports only main, but all its declarations are checked
    (AG.Synthesized $ case nonEmpty (fst bodySyn).errors <> nonEmpty (Constraints.errors $ snd bodySyn) of
        Nothing -> Success LocalTypeMap{
          typeBindings= mempty,
          valueBindings= Map.mapKeysMonotonic Binder.baseName
                         $ Map.filterWithKey (const . (== mainName)) topEnv.bindings.valueBindings,
          errors= mempty}
        Just es -> Failure es,
     AST.AnonymousModule (AG.Inherited (fst env) <$ imports) bodyEnvs)
    where importedEnv = TypeEnv{
            bindings = (snd env).bindings <> foldMap AG.syn impSyns,
            instances = (snd env).instances,
            superclasses = (snd env).superclasses,
            freshVarPrefix = mempty,
            constraints = mempty}
          topEnv = TypeEnv{
            bindings = (snd env).bindings <> foldMap AG.syn impSyns <> solve bodySyn,
            instances = (snd env).instances,
            superclasses = (snd env).superclasses,
            freshVarPrefix = mempty,
            constraints = mempty}
          (bodySyn, bodyEnvs) = whereAttribution t declarations importedEnv bodySyns
          -- a stand-in for Outside In §3.5.3, Figure 7, Bind rule: the constraints are not simplified yet
          solve (LocalTypeMap{typeBindings= ts, valueBindings= vs}, con) = TypeMap{
            typeBindings = Map.mapKeysMonotonic Abstract.unqualifiedName (constrainType <$> ts),
            valueBindings = Map.mapKeysMonotonic Abstract.unqualifiedName (constrainType <$> vs),
            errors = mempty}
            where constrainType t = ConstrainedType (fst $ Constraints.toContext con) (t)
          mainName = Abstract.qualifiedName Nothing (Abstract.name "main")
  attribution
    t@TypeCheck{}
    (_, AST.NamedModule name exports imports declarations)
    (AG.Inherited env, AST.NamedModule _ expSyns impSyns bodySyns)
    =
    (AG.Synthesized
     $ case nonEmpty solvedBodySyn.errors of
        Nothing -> Success $ maybe solvedBodySyn (const $ foldMap AG.syn $ Compose expSyns) exports
        Just es -> Failure es,
     AST.NamedModule name
      (getCompose $ AG.Inherited topEnv <$ Compose exports)
      (AG.Inherited (fst env) <$ imports)
      bodyEnvs)
    where importedEnv = TypeEnv{
            bindings = (snd env).bindings <> foldMap AG.syn impSyns,
            instances = (snd env).instances,
            superclasses = (snd env).superclasses,
            freshVarPrefix = mempty,
            constraints = mempty}
          topEnv = TypeEnv{
            bindings = (snd env).bindings <> foldMap AG.syn impSyns <> globalized solvedBodySyn,
            instances = (snd env).instances,
            superclasses = (snd env).superclasses,
            freshVarPrefix = mempty,
            constraints = mempty}
          (bodySyn, bodyEnvs) = whereAttribution t declarations importedEnv bodySyns
          solvedBodySyn :: LocalTypeMap l pos con
          solvedBodySyn = solve bodySyn
          -- a stand-in for Outside In §3.5.3, Figure 7, Bind rule: the constraints are not simplified yet
          solve (LocalTypeMap{typeBindings= ts, valueBindings= vs, errors}, con) = LocalTypeMap{
            typeBindings = constrainType <$> ts,
            valueBindings = constrainType <$> vs,
            errors = errors <> Constraints.errors con}
            where constrainType :: Ty l -> Ty l
                  constrainType t = ConstrainedType (fst $ Constraints.toContext $ Constraints.filterRelevant (freeVariables t) con) (t)
          globalized l@LocalTypeMap{typeBindings, valueBindings} = TypeMap{
            typeBindings = Map.mapKeysMonotonic Abstract.unqualifiedName l.typeBindings,
            valueBindings = Map.mapKeysMonotonic Abstract.unqualifiedName l.valueBindings,
            errors = l.errors}
          mainName = Abstract.qualifiedName @l Nothing (Abstract.name "main")
  attribution
    TypeCheck{}
    (_, AST.ExtendedModule extensions _)
    (AG.Inherited env, AST.ExtendedModule _ bodySyn)
    =
    (bodySyn, AST.ExtendedModule extensions $ AG.Inherited env)

instance (Abstract.Haskell l, Abstract.Name l ~ AST.Name l,
          Abstract.ImportSpecification l ~ AST.ImportSpecification l) =>
         AG.At (TypeCheck l pos s con) (AST.Import l l) where
  attribution TypeCheck{} (_, AST.Import safe qualified package name alias spec) (AG.Inherited env, _) =
    -- The actual imports are done by the pair instance above
    (AG.Synthesized mempty, AST.Import safe qualified package name alias $ AG.Inherited mempty <$ spec)

instance (Abstract.Haskell l, Abstract.Name l ~ AST.Name l, Abstract.ImportItem l ~ AST.ImportItem l) =>
  AG.At (TypeCheck l pos s con) (AST.ImportSpecification l l) where
  attribution TypeCheck{} (_, AST.ImportSpecification hiding items) (AG.Inherited env, _) =
    (AG.Synthesized (), AST.ImportSpecification hiding $ AG.Inherited env <$ items)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.Members l ~ AST.Members l) => AG.At (TypeCheck l pos s con) (AST.ImportItem l l) where
  attribution TypeCheck{} (_, AST.ImportVar name) (AG.Inherited env, _) = (AG.Synthesized (), AST.ImportVar name)
  attribution TypeCheck{} (_, AST.ImportClassOrType con members) (AG.Inherited env, _) =
     (AG.Synthesized (), AST.ImportClassOrType con $ AG.Inherited () <$ members)

instance (Abstract.Name l ~ AST.Name l) => AG.At (TypeCheck l pos s con) (Deep.Const2 (AST.Members l)) where
  attribution TypeCheck{} (_, node) _ = (AG.Synthesized (), coerce node)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          Abstract.TypeLHS l ~ AST.TypeLHS l,
          Abstract.Context l ~ AST.Context l,
          Abstract.EquationLHS l ~ AST.EquationLHS l,
          Abstract.EquationRHS l ~ AST.EquationRHS l,
          Abstract.Declaration l ~ AST.Declaration l,
          Abstract.ClassInstanceLHS l ~ AST.ClassInstanceLHS l,
          Abstract.DataConstructor l ~ AST.DataConstructor l,
          Abstract.GADTConstructor l ~ AST.GADTConstructor l,
          Abstract.DerivingClause l ~ AST.DerivingClause l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Kind l ~ AST.Type l,
          ConstraintCollection con,
          Constraints.Language con ~ l,
          Constraints.Position con ~ pos,
          InhAtts pos s con (Abstract.DataConstructor l l) ~ (Ty l, [TyVarBinding l], TypeEnv l pos con),
          InhAtts pos s con (Abstract.DerivingClause l l) ~ TypeEnv l pos con,
          InhAtts pos s con (Abstract.GADTConstructor l l) ~ TypeEnv l pos con,
          SynAtts l pos s con (Abstract.DataConstructor l l)
            ~ Validation (TypeErrors l pos con) (AST.Name l, Ty l, LocalTypeMap l pos con),
          SynAtts l pos s con (Abstract.GADTConstructor l l) ~ LocalTypeMap l pos con) =>
         AG.At (TypeCheck l pos s con) (AST.Declaration l l) where
  attribution
    TypeCheck{}
    -- Haskell 2010 §4.4.1; Outside In §3.1, Figure 1, f ::σ = e
    (_, AST.TypeSignature names _ _)
    (AG.Inherited (env, _inheritance),
     AST.TypeSignature _ (AG.Synthesized ctxSyn) (AG.Synthesized tySyn))
    =
    (AG.Synthesized
     DeclarationAttributes{initial= initialTypeMap, declared= declaredTypeMap, inferred= declaredTypeMap, constraints= mempty},
     AST.TypeSignature names (AG.Inherited $ forkFresh 'c' env) (AG.Inherited $ forkFresh 't' env))
    where tv = freshTV env
          initialTypeMap = LocalTypeMap{
            typeBindings= mempty,
            valueBindings= Map.fromList [(name, TypeVariable tv) | name <- toList names],
            errors= mempty}
          declaredTypeMap = case tySyn of
            Success t -> LocalTypeMap{
              typeBindings= mempty,
              valueBindings= Map.fromList [(name, t) | name <- toList names],
              errors= mempty}
            Failure errs -> LocalTypeMap{
              typeBindings= mempty,
              valueBindings= mempty,
              errors= toList errs}
  attribution
    t@TypeCheck{}
    -- Outside In §3.5.3, Figure 7, rules Bind and BindA; Haskell 2010 §4.4.3
    ((pos, _, _), AST.EquationDeclaration _ _ wheres)
    (AG.Inherited (env, inheritance),
     AST.EquationDeclaration (AG.Synthesized lhsSyn) (AG.Synthesized rhsSyn) whereSyns)
    =
    (AG.Synthesized eqSyn,
     AST.EquationDeclaration (AG.Inherited lhsEnv) (AG.Inherited rhsEnv) whereEnvs)
    where
      tv = freshTV env
      eqSyn = DeclarationAttributes{
        initial = mempty,
        declared = LocalTypeMap{
            typeBindings = Map.singleton tv typeKind,
            valueBindings = globalBindings,
            errors = mempty},
        inferred = simplifiedBindings <> ownDeclared,
        -- Typing Haskell in Haskell §11.5, split: only the deferred predicates flow outwards
        constraints = Constraints.generalizeOver generalizedVariables synConstraints}
      ownDeclared =
        setLocalValues (inheritance.declared.valueBindings `Map.intersection` globalBindings) inheritance.declared
      synConstraints = mconcat [
        lhsAssignment,
        Map.foldMapWithKey unifyWithDeclared globalBindings,
        foldMap (Constraints.assignType tv . fst) rhsSyn,
        lhsCon, rhsCon, whereCon]
      ~(lhsAssignment, rhsCon) = case rhsSyn of
        Success (t, c) -> (Constraints.assignType lhsTypeName $ foldr abstract t argTypeNames, c)
        Failure err -> (Constraints.assignError lhsTypeName err, mempty)
      abstract :: AST.Name l -> Ty l -> Ty l
      abstract patVar rhsType = FunctionType (TypeVariable patVar) (rhsType)
      EquationLHSAttributes{lhsTypeName, argTypeNames, globalBindings, localBindings,
                            constraints = lhsCon} = lhsSyn
      (simplifiedBindings, generalizedVariables) = case Map.foldMapWithKey simplify globalBindings of
        Success (valueTypes, generalized) -> (LocalTypeMap{
          typeBindings = mempty,
          valueBindings = valueTypes,
          errors = mempty},
          generalized)
        Failure errors -> (LocalTypeMap{
          typeBindings = mempty,
          valueBindings = mempty,
          errors = [(pos, err) | err <- errors]},
          mempty)
      simplify name t = case Map.lookup name inheritance.declared.valueBindings of
        Nothing -> simplifyUndeclared name t
        Just declaredType
          | TypeVariable{} <- declaredType -> simplifyUndeclared name t
          -- Outside In §3.5.3, Figure 7, BindA rule: Q ; Q ⊢simp Qwanted ∧ υ ∼ τ ⇝ ε ; θ
          | let (con', _t) = Constraints.splitFromType declaredType
                (con'', _bindings, mismatches) =
                  Constraints.simplify (globalConstraints env <> inheritance.constraints) con' synConstraints
            -> if null mismatches
               then case fst $ Constraints.toContext con'' of
                      [] -> Success (mempty, mempty)
                      context -> Failure [UndeclaredContext name context]
               else Failure mismatches
      -- Outside In §3.5.3, Figure 7, Bind rule; local too, per Haskell 2010 §4.5.2, not Outside In §4.2.4, NoGen
      simplifyUndeclared name t =
        let (residual, bindings, mismatches) =
              Constraints.simplify (globalConstraints env <> inheritance.constraints) mempty synConstraints
            resolved = substituteTypeVariables bindings
            freeResolved = freeVariables . resolved
            t' = resolved t
            -- Outside In §4.2, Figure 10, LetA rule, a#ftv(Q, Γ); Typing Haskell in Haskell §11.6.2, fixed variables
            scopeVariables =
              foldMap freeResolved env.bindings.valueBindings
              <> foldMap freeResolved (inheritance.declared.valueBindings `Map.difference` globalBindings)
            generalized = freeVariables t' `Set.difference` scopeVariables
            -- Typing Haskell in Haskell §11.5, split: the retained predicates
            scheme = [c | c <- fst (Constraints.toContext residual),
                          not $ Set.disjoint generalized $ constraintVariables c]
            -- the variables of the constraints before the solution, of those that the solution maps into the
            -- generalized ones
            generalizedOriginals =
              Set.filter ((`Set.isSubsetOf` generalized) . freeResolved . TypeVariable)
              $ foldMap constraintVariables $ fst $ Constraints.toContext synConstraints
        in if null mismatches
           then Success (Map.singleton name
                         $ ForallType [TyVarBinding False v Nothing | v <- Set.toList generalized]
                         $ ConstrainedType scheme t',
                         generalizedOriginals)
           else Failure mismatches
      constraintVariables (ClassConstraint _ arg) = freeVariables arg
      constraintVariables (TypeEquality left right) = freeVariables left <> freeVariables right
      lhsEnv = extendWith inheritance.declared $ forkFresh 'l' env
      rhsEnv = forkFresh 'r' $ extendWith (whereBindings <> localBindings <> inheritance.declared) env
      ((whereBindings, whereCon), whereEnvs) =
        whereAttribution t wheres (extendWith (localBindings <> inheritance.declared) env) whereSyns
      -- the declared context is a constraint to be given, not a part of the type to unify with
      -- Outside In §3.5.3, Figure 7, BindA rule, the υ ∼ τ
      unifyWithDeclared name inferredType =
        foldMap (Constraints.unify inferredType . unconstrained)
                (Map.lookup name inheritance.declared.valueBindings)
      unconstrained :: Ty l -> Ty l
      unconstrained = snd . (Constraints.splitFromType :: Ty l -> (con, Ty l))
  attribution
    TypeCheck{}
    (_, AST.FixityDeclaration associativity precedence names)
    (_, AST.FixityDeclaration{})
    =
    (AG.Synthesized mempty,
     AST.FixityDeclaration associativity precedence names)
  attribution
    t
    -- Haskell 2010 §4.3.2; Outside In §7.1, Figure 17, the axiom ∀a.Q ⇒ D τ it adds
    ((pos, _, _), AST.InstanceDeclaration vars _ _ methods)
    (AG.Inherited (env, attributes),
     AST.InstanceDeclaration _ (AG.Synthesized contextSyn) (AG.Synthesized lhsSyn) methodSyns)
    =
    (AG.Synthesized declSyn,
     AST.InstanceDeclaration
      (AG.Inherited . (`forkFresh` forkFresh 'v' env') <$> (ZipList ['a' ..] <* vars))
      (AG.Inherited contextEnv)
      (AG.Inherited lhsEnv)
      methodEnvs)
    where
      env' = extendWith attributes.declared env
      contextEnv = forkFresh 'x' env'
      lhsEnv = forkFresh 's' env'
      ((methodBindings, _methodCon), methodEnvs) = whereAttribution t methods env' methodSyns
      declSyn = DeclarationAttributes{
        initial = mempty,
        declared = mempty,
        inferred = LocalTypeMap{
            typeBindings = mempty,
            valueBindings = mempty,
            errors = methodBindings.errors <> case contextSyn *> (() <$ lhsSyn) of
                Failure err -> toList err
                Success{} -> methodErrors},
        constraints = Constraints.fromInstances instances}
      -- Every method is inferred on its own and then held to the type the class declares for it, instantiated at
      -- the head of this declaration, with the declared context to rely on. TODO: the instance's own variables
      -- are not rigid, so a method narrower than the class declares passes for one that fits.
      methodErrors = case (contextSyn, lhsSyn) of
        (Success (context, _con), Success (className, args@(_:_)))
          -> Map.foldMapWithKey (checkMethod className (foldl1 ApplyType args) context) methodBindings.valueBindings
        _ -> []
      -- Outside In §3.5.3, Figure 7, BindA rule, with the instance context as the given Q
      checkMethod className headType context name inferredType =
        case classMethodType className headType name of
          -- TODO: a name the class declares no method of is an error of its own
          Nothing -> []
          Just declaredType
            -- the variables of the method's scheme are fresh to it, so they can be unified as they stand
            | (inferredCon, t) <- Constraints.splitFromType (unquantified inferredType),
              let wanted = inferredCon <> Constraints.unify t declaredType,
              (residual, _bindings, mismatches) <-
                Constraints.simplify (globalConstraints env <> attributes.constraints)
                                     (Constraints.fromContext context)
                                     wanted
            , undischarged <- fst (Constraints.toContext residual)
            -> [(pos, mismatch) | mismatch <- mismatches]
               <> [(pos, UndeclaredContext name undischarged) | not (null undischarged)]
      -- the type the class declares for the method, at the type this declaration instantiates the class at
      unquantified (ForallType _ t) = t
      unquantified t = t
      classMethodType className headType name =
        case Map.lookup (Abstract.unqualifiedName name) env'.bindings.valueBindings of
          Just (ForallType [TyVarBinding _ parameter _] (ConstrainedType classContext t))
            | ClassConstraint className (TypeVariable parameter) `elem` classContext
            -> Just $ substituteTypeVariables (Map.singleton parameter headType) t
          _ -> Nothing
      instances = case (contextSyn, lhsSyn) of
        (Success (context, _con), Success (name, args@(_:_)))
          -> Map.singleton name [Instance context $ foldl1 ApplyType args]
        _ -> mempty
  attribution
    t
    -- Haskell 2010 §4.3.1
    (_, AST.ClassDeclaration _ _ wheres)
    (AG.Inherited (env, attributes),
     AST.ClassDeclaration (AG.Synthesized contextSyn) (AG.Synthesized classSyn) whereSyns)
    =
    (AG.Synthesized declSyn,
     AST.ClassDeclaration (AG.Inherited contextEnv) (AG.Inherited classEnv) whereEnvs)
    where
      env' = extendWith attributes.initial env
      ((whereBindings, whereCon), whereEnvs) = whereAttribution t wheres (extendWith lhsBindings env') whereSyns
      contextEnv = forkFresh 'x' env'
      classEnv = forkFresh 's' env'
      lhsBindings = LocalTypeMap{
        typeBindings = lhsClassBinding <> foldMap (foldMap classArgBinding . snd) classSyn,
        valueBindings = mempty,
        errors = mempty}
      classArgBinding (name, _inferred, kind) = Map.singleton name $ fromMaybe typeKind kind
      lhsClassBinding = case (contextSyn, classSyn) of
        (Success (context, _con), Success (name, args))
          -> Map.singleton name $ ConstrainedType context $ foldr classType constraintKind args
        _ -> mempty
      declSyn =
        DeclarationAttributes{
          initial = initialBindings,
          declared = bindings,
          inferred = bindings,
          constraints = foldMap snd contextSyn <> Constraints.fromSuperclasses superclasses}
        <> quantifyMethods (foldMap AG.syn whereSyns)
      -- Outside the class, a method's type is the one its signature declares, quantified over the class's
      -- parameter and constrained by the class. Inside it, where a default implementation is checked against the
      -- signature, it is the declared type alone.
      quantifyMethods atts = atts{declared = quantified atts.declared, inferred = quantified atts.inferred}
        where quantified m = setLocalValues (quantifyMethod <$> m.valueBindings) m
      -- Haskell 2010 §4.3.1, a class method's type ∀u,w. (C u, cx) ⇒ t
      quantifyMethod t = case classSyn of
        Success (name, (parameter, _inferred, _kind) : _)
          | (methodContext, methodType) <- splitContext t
          -> ForallType [TyVarBinding False parameter Nothing]
             $ ConstrainedType (ClassConstraint (Abstract.unqualifiedName name) (TypeVariable parameter)
                                : methodContext)
                               methodType
        _ -> t
      splitContext (ConstrainedType context t) = first (context <>) (splitContext t)
      splitContext t = ([], t)
      -- TODO: MPTCs
      -- Typing Haskell in Haskell §7.2, Class Environments, addClass
      superclasses = case (contextSyn, classSyn) of
        (Success (context, _con), Success (name, (parameter, _inferred, _kind) : _))
          -> Map.singleton (Abstract.unqualifiedName name) (Class context parameter)
        _ -> mempty
      bindings = LocalTypeMap{
        typeBindings = lhsClassBinding,
        valueBindings = mempty,
        errors = case contextSyn *> classSyn of
            Failure err -> toList err
            Success{} -> []}
      initialBindings = LocalTypeMap{
        typeBindings = foldMap (\(name, _args)-> Map.singleton name $ ConstructorType $ Abstract.unqualifiedName name)
                               classSyn,
        valueBindings = mempty,
        errors = mempty}
      classType (_name, _inferred, Just kind) rhs = FunctionType (kind) (rhs)
      classType (_name, _inferred, Nothing) rhs = FunctionType (typeKind) (rhs)
  attribution
    TypeCheck{}
    -- Haskell 2010 §4.2.1
    (_, AST.DataDeclaration _ _ _ constructors derivings)
    (AG.Inherited (env, _inheritance),
     AST.DataDeclaration (AG.Synthesized contextSyn) (AG.Synthesized lhsSyn) kindSyn constructorSyns _)
    =
    (AG.Synthesized DeclarationAttributes{
       initial= mempty,
       declared= bindings,
       inferred= bindings,
       constraints= mempty},
     AST.DataDeclaration (AG.Inherited contextEnv) (AG.Inherited lhsEnv) (AG.Inherited kindEnv <$ kindSyn)
                         (AG.Inherited . constructorEnv <$> (ZipList ['A' ..] <* constructors))
                         (AG.Inherited env <$ derivings))
    where
      bindings = dataDeclarationBindings contextSyn lhsSyn (AG.syn <$> kindSyn)
                                         (toList <$> traverse AG.syn constructorSyns)
      (resultType, dataVarBindings) = declaredTypeLHS lhsSyn
      constructorEnv prefix = (resultType, dataVarBindings, forkFresh prefix env)
      contextEnv = forkFresh 'x' env
      lhsEnv = forkFresh 't' env
      kindEnv = forkFresh 'k' env
  attribution
    TypeCheck{}
    -- Haskell 2010 §4.2.3
    (_, AST.NewtypeDeclaration _ _ _ _ derivings)
    (AG.Inherited (env, _inheritance),
     AST.NewtypeDeclaration (AG.Synthesized contextSyn) (AG.Synthesized lhsSyn) kindSyn
                            (AG.Synthesized constructorSyn) _)
    =
    (AG.Synthesized DeclarationAttributes{
       initial= mempty,
       declared= bindings,
       inferred= bindings,
       constraints= mempty},
     AST.NewtypeDeclaration (AG.Inherited contextEnv) (AG.Inherited lhsEnv) (AG.Inherited kindEnv <$ kindSyn)
                            (AG.Inherited (resultType, dataVarBindings, forkFresh 'a' env))
                            (AG.Inherited env <$ derivings))
    where
      bindings = dataDeclarationBindings contextSyn lhsSyn (AG.syn <$> kindSyn)
                                         (pure <$> constructorSyn)
      (resultType, dataVarBindings) = declaredTypeLHS lhsSyn
      contextEnv = forkFresh 'x' env
      lhsEnv = forkFresh 't' env
      kindEnv = forkFresh 'k' env
  attribution
    TypeCheck{}
    (_, AST.GADTDeclaration _ _ constructors derivings)
    (AG.Inherited (env, _inheritance),
     AST.GADTDeclaration (AG.Synthesized lhsSyn) kindSyn constructorSyns _)
    =
    (AG.Synthesized DeclarationAttributes{
       initial= mempty,
       declared= bindings,
       inferred= bindings,
       constraints= mempty},
     AST.GADTDeclaration (AG.Inherited lhsEnv) (AG.Inherited kindEnv <$ kindSyn)
                         (AG.Inherited (forkFresh 'a' env) <$ constructors)
                         (AG.Inherited env <$ derivings))
    where
      bindings = gadtDeclarationBindings lhsSyn (AG.syn <$> constructorSyns)
      lhsEnv = forkFresh 't' env
      kindEnv = forkFresh 'k' env
  attribution
    TypeCheck{}
    (_, AST.GADTNewtypeDeclaration _ _ _ derivings)
    (AG.Inherited (env, _inheritance),
     AST.GADTNewtypeDeclaration (AG.Synthesized lhsSyn) kindSyn (AG.Synthesized constructorSyn) _)
    =
    (AG.Synthesized DeclarationAttributes{
       initial= mempty,
       declared= bindings,
       inferred= bindings,
       constraints= mempty},
     AST.GADTNewtypeDeclaration (AG.Inherited lhsEnv) (AG.Inherited kindEnv <$ kindSyn)
                                (AG.Inherited $ forkFresh 'a' env)
                                (AG.Inherited env <$ derivings))
    where
      bindings = gadtDeclarationBindings lhsSyn [constructorSyn]
      lhsEnv = forkFresh 't' env
      kindEnv = forkFresh 'k' env

whereAttribution :: forall sem l pos s con. Monoid con =>
                    TypeCheck l pos s con
                 -> ZipList (sem (AST.Declaration l l sem sem))
                 -> TypeEnv l pos con
                 -> ZipList (AG.Synthesized (TypeCheck l pos s con) (AST.Declaration l l sem sem))
                 -> ((LocalTypeMap l pos con, con),
                     ZipList (AG.Inherited (TypeCheck l pos s con) (AST.Declaration l l sem sem)))
whereAttribution TypeCheck{} wheres env syns =
  ((collected.inferred, collected.constraints), bequeath <$> (ZipList ['a' ..] <* wheres))
  where collected = foldMap AG.syn syns
        bequeath letter = AG.Inherited (forkFresh letter $ forkFresh 'w' env, collected)

-- Haskell 2010 §4.2
-- | The bindings a @data@ or @newtype@ declaration introduces: its type constructor bound to the record its record
-- constructors build, every data constructor bound to its type quantified over the declared type variables and
-- constrained by the declared context, and every record field bound to its selector type.
dataDeclarationBindings
  :: (Abstract.Haskell l,
      Abstract.Name l ~ AST.Name l,
      ConstraintCollection con,
      Constraints.Language con ~ l,
      Constraints.Position con ~ pos)
  => Validation (TypeErrors l pos con) ([TyConstraint l], con)
  -> Validation (TypeErrors l pos con) (AST.Name l, [(AST.Name l, Bool, Maybe (Ty l))])
  -> Maybe (Validation (TypeErrors l pos con) (Ty l))
  -> Validation (TypeErrors l pos con) [(AST.Name l, Ty l, LocalTypeMap l pos con)]
  -> LocalTypeMap l pos con
dataDeclarationBindings contextSyn lhsSyn kindSyn constructorSyns = LocalTypeMap{
  typeBindings= typeBindings,
  valueBindings= constructorBindings <> fieldBindings,
  errors= contextErrors <> lhsErrors <> kindErrors <> constructorErrors}
  where
    datatypeContext = case contextSyn of
      Success (context, _con) -> context
      Failure _ -> mempty
    dataVarBindings = case lhsSyn of
      Success (_name, vars) -> [TyVarBinding False name kind | (name, _inferred, kind) <- vars]
      Failure _ -> []
    resultType = case lhsSyn of
      Success (name, vars) -> List.foldl' ApplyType (ConstructorType (Abstract.unqualifiedName name))
                                              [TypeVariable name | (name, _inferred, _kind) <- vars]
      Failure _ -> WildcardType
    declaredKind = case kindSyn of
      Just (Success kind) -> kind
      _ -> typeKind
    contextErrors = case contextSyn of
      Failure errs -> toList errs
      Success _ -> []
    lhsErrors = case lhsSyn of
      Failure errs -> toList errs
      Success _ -> []
    kindErrors = case kindSyn of
      Just (Failure errs) -> toList errs
      _ -> []
    constructorErrors = case constructorSyns of
      Failure errs -> toList errs
      Success constructors -> foldMap (\(_name, _constructorType, fields) -> fields.errors) constructors
    -- The type constructor bound to the record its fields are selected from (with no fields for a data type whose
    -- constructors are all plain), every data constructor bound to its quantified type whichever kind of node
    -- declares it, and every record field bound to its selector type
    (typeBindings, constructorBindings, fieldBindings) = case (,) <$> lhsSyn <*> constructorSyns of
      Success ((name, _vars), constructors)
        -> ( Map.singleton name
               $ RecordType (Abstract.unqualifiedName name)
                 [ (fieldName, declaredFieldType fieldType)
                 | (_constructorName, _constructorType, fields) <- constructors,
                   (fieldName, fieldType) <- Map.toList fields.valueBindings]
           , Map.fromList
               [ (constructorName, quantifyTypeIn datatypeContext dataVarBindings constructorType)
               | (constructorName, constructorType, _fields) <- constructors]
           , Map.fromList
               [ (fieldName, selectorType fieldType)
               | (_constructorName, _constructorType, fields) <- constructors,
                 (fieldName, fieldType) <- Map.toList fields.valueBindings])
      Failure _ -> (mempty, mempty, mempty)
    -- an existential record field's selector is quantified over the existential variables as well
    selectorType (ForallType existVars (ConstrainedType existContext fieldType)) =
      quantifyTypeIn datatypeContext dataVarBindings
        (ForallType existVars (ConstrainedType existContext (FunctionType resultType fieldType)))
    selectorType fieldType =
      quantifyTypeIn datatypeContext dataVarBindings (FunctionType resultType fieldType)
    declaredFieldType (ForallType _existVars (ConstrainedType _existContext fieldType)) = fieldType
    declaredFieldType fieldType = fieldType

-- | The type the data constructors construct, and the type variables to quantify their types over, as declared by a
-- data declaration's type LHS
declaredTypeLHS :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l)
                => Validation (TypeErrors l pos con) (AST.Name l, [(AST.Name l, Bool, Maybe (Ty l))])
                -> (Ty l, [TyVarBinding l])
declaredTypeLHS = \case
  Success (name, vars) ->
    (List.foldl' ApplyType (ConstructorType (Abstract.unqualifiedName name))
                     [TypeVariable name | (name, _inferred, _kind) <- vars],
     [TyVarBinding False name kind | (name, _inferred, kind) <- vars])
  Failure _ -> (WildcardType, [])

-- | The bindings a GADT declaration introduces: its type constructor, and its constructors bound to the types as
-- written, each quantified over the type variables the declaration declares as well
gadtDeclarationBindings
  :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l, Foldable f)
  => Validation (TypeErrors l pos con) (AST.Name l, [(AST.Name l, Bool, Maybe (Ty l))])
  -> f (LocalTypeMap l pos con)
  -> LocalTypeMap l pos con
gadtDeclarationBindings lhsSyn constructorMaps = case lhsSyn of
  Success (name, vars) -> LocalTypeMap{
    typeBindings= Map.singleton name (RecordType (Abstract.unqualifiedName name) []),
    valueBindings=
      quantifyType [TyVarBinding False varName varKind | (varName, _inferred, varKind) <- vars]
        <$> foldMap (.valueBindings) constructorMaps,
    errors= foldMap (.errors) constructorMaps}
  Failure errs -> LocalTypeMap{
    typeBindings= mempty,
    valueBindings= mempty,
    errors= toList errs <> foldMap (.errors) constructorMaps}

-- | Quantifies the given type over the given variables and constrained by the given context, merging with the
-- quantification the type already carries
quantifyTypeIn :: [TyConstraint l] -> [TyVarBinding l] -> Ty l -> Ty l
quantifyTypeIn context vars (ForallType innerVars (ConstrainedType innerContext body)) =
  ForallType (vars <> innerVars) (ConstrainedType (context <> innerContext) body)
quantifyTypeIn context vars t = ForallType vars (ConstrainedType context t)

quantifyType :: [TyVarBinding l] -> Ty l -> Ty l
quantifyType = quantifyTypeIn []

typeVarBinding :: (Abstract.Name l ~ AST.Name l) => (AST.Name l, Bool, Maybe (Ty l)) -> TyVarBinding l
typeVarBinding (name, inferred, kind) = TyVarBinding inferred name kind

-- | The type a record constructor builds from the types of its fields, and everything its field declarations bind
recordConstructorAttributes
  :: ( Abstract.Name l ~ AST.Name l
     , SynAtts l pos s con (AG.NodeConstructor (AST.FieldDeclaration l l sem sem))
         ~ LocalTypeMap l pos con
     , Foldable f )
  => Ty l
  -> f (AG.Synthesized (TypeCheck l pos s con) (AST.FieldDeclaration l l sem sem))
  -> (Ty l, LocalTypeMap l pos con)
recordConstructorAttributes resultType fieldSyns = (constructorType, fieldBindings)
  where fieldBindings = foldMap AG.syn fieldSyns
        constructorType = foldr FunctionType resultType
                                (foldMap (\syn-> Map.elems (AG.syn syn).valueBindings) fieldSyns)

-- | The type variable bindings declared by an existential constructor's @forall@
existentialVarBindings
  :: ( Abstract.Name l ~ AST.Name l
     , SynAtts l pos s con (AG.NodeConstructor (AST.TypeVarBinding l l sem sem))
         ~ Validation (TypeErrors l pos con) (AST.Name l, Bool, Maybe (Ty l))
     , Foldable f )
  => f (AG.Synthesized (TypeCheck l pos s con) (AST.TypeVarBinding l l sem sem))
  -> [TyVarBinding l]
existentialVarBindings varSyns =
  foldMap (\syn-> case AG.syn syn of
             Success (name, inferred, kind) -> [TyVarBinding inferred name kind]
             Failure _ -> [])
           varSyns

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.TypeLHS l ~ AST.TypeLHS l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Context l ~ AST.Context l) =>
         AG.At (TypeCheck l pos s con) (AST.TypeLHS l l) where
  attribution TypeCheck{} (_, AST.SimpleTypeLHS name vars) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (name, [(var, False, Nothing) | var <- vars]), AST.SimpleTypeLHS name vars)
  attribution TypeCheck{}
    (_, AST.TypeLHSApplication{})
    (AG.Inherited env, AST.TypeLHSApplication (AG.Synthesized lhsSyn) (AG.Synthesized varSyn))
    =
    (AG.Synthesized $ liftA2 combine lhsSyn varSyn,
     AST.TypeLHSApplication (AG.Inherited $ forkFresh 'l' env) (AG.Inherited $ forkFresh 'v' env))
    where combine (tyName, vars) binding = (tyName, vars ++ [binding])

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Kind l ~ AST.Type l,
          Abstract.ClassInstanceLHS l ~ AST.ClassInstanceLHS l) =>
         AG.At (TypeCheck l pos s con) (AST.ClassInstanceLHS l l) where
  attribution TypeCheck{} (_, AST.TypeClassInstanceLHS name _) (AG.Inherited env, AST.TypeClassInstanceLHS _ typeSyn) =
    (AG.Synthesized $ (,) name . pure <$> AG.syn typeSyn, AST.TypeClassInstanceLHS name (AG.Inherited env))
  attribution TypeCheck{} (_, AST.ClassReferenceInstanceLHS name) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (name, []), AST.ClassReferenceInstanceLHS name)
  attribution
    TypeCheck{}
    (_, AST.InfixTypeClassInstanceLHS _ name _)
    (AG.Inherited env, AST.InfixTypeClassInstanceLHS leftSyn _ rightSyn)
    =
    (AG.Synthesized $ (\left right-> (name, [left, right])) <$> AG.syn leftSyn <*> AG.syn rightSyn,
     AST.InfixTypeClassInstanceLHS (AG.Inherited $ forkFresh 'l' env) name (AG.Inherited $ forkFresh 'r' env))
  attribution
    TypeCheck{}
    (_, AST.ClassInstanceLHSApplication{})
    (AG.Inherited env, AST.ClassInstanceLHSApplication lhsSyn argSyn)
    =
    (AG.Synthesized $ apply <$> AG.syn lhsSyn <*> AG.syn argSyn,
     AST.ClassInstanceLHSApplication (AG.Inherited $ forkFresh 'l' env) (AG.Inherited $ forkFresh 'a' env))
    where apply (name, args) arg = (name, args <> [arg])
  attribution
    TypeCheck{}
    (_, AST.ClassInstanceLHSKindApplication{})
    (AG.Inherited env, AST.ClassInstanceLHSKindApplication lhsSyn _kindSyn)
    =
    -- the kind an instance head is applied to says nothing about which types it covers
    (AG.Synthesized $ AG.syn lhsSyn,
     AST.ClassInstanceLHSKindApplication (AG.Inherited $ forkFresh 'l' env) (AG.Inherited $ forkFresh 'k' env))

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Type l ~ AST.Type l) =>
         AG.At (TypeCheck l pos s con) (AST.PatternLHS l l) where
  attribution TypeCheck{} (_, AST.PrefixPatternLHS name args) _ =
    (AG.Synthesized $ Success (), AST.PrefixPatternLHS name args)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Pattern l ~ AST.Pattern l,
          Monoid con) =>
         AG.At (TypeCheck l pos s con) (AST.PatternEquationLHS l l) where
  attribution
    TypeCheck{}
    (_, AST.PrefixPatternEquationLHS name args)
    (AG.Inherited env, AST.PrefixPatternEquationLHS _ argSyns)
    =
    (AG.Synthesized $ foldr combine (mempty, mempty) (AG.syn <$> argSyns),
     AST.PrefixPatternEquationLHS name (AG.Inherited env <$ args))
    where combine (_, bindings1, con1) (bindings, con) = (bindings <> bindings1, con1 <> con)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.PatternEquationLHS l ~ AST.PatternEquationLHS l,
          Abstract.EquationRHS l ~ AST.EquationRHS l,
          Abstract.Declaration l ~ AST.Declaration l,
          Abstract.Type l ~ AST.Type l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.PatternEquationClause l l) where
  attribution
    t@TypeCheck{}
    (_, AST.PatternEquationClause sup lhs rhs wheres)
    (AG.Inherited env,
     AST.PatternEquationClause _ (AG.Synthesized (lhsBindings, lhsCon)) (AG.Synthesized rhsSyn) whereSyns)
    =
    (AG.Synthesized $ combineSyn <$> rhsSyn,
     AST.PatternEquationClause sup (AG.Inherited lhsEnv) (AG.Inherited rhsEnv) whereEnvs)
    where combineSyn (rhsType, rhsCon) =
            ({-Map.insert lhsName rhsType-} lhsBindings,
             lhsCon <> rhsCon <> whereCon)
          lhsEnv = forkFresh 'x' env
          rhsEnv = forkFresh 'y' $ extendWith (lhsBindings <> whereBindings) env
          ((whereBindings, whereCon), whereEnvs) =
            whereAttribution t wheres (extendWith lhsBindings env) whereSyns

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          Abstract.Context l ~ AST.Context l,
          Abstract.EquationLHS l ~ AST.EquationLHS l,
          Abstract.Pattern l ~ AST.Pattern l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.EquationLHS l l) where
  attribution TypeCheck{} (_, AST.VariableLHS name) (AG.Inherited env, _) =
    (AG.Synthesized EquationLHSAttributes{
        lhsTypeName = tv,
        argTypeNames = [],
        globalBindings = Map.singleton name varType,
        localBindings = mempty,
        constraints = mempty},
    AST.VariableLHS name)
    where tv = freshTV env
          varType = TypeVariable tv
  attribution TypeCheck{} (_, AST.PatternLHS{}) (AG.Inherited env, AST.PatternLHS (AG.Synthesized patSyn)) =
    (AG.Synthesized $ exportPattern patSyn, AST.PatternLHS $ AG.Inherited env)
    where
      exportPattern (typeName, bindings, con) = EquationLHSAttributes{
        lhsTypeName = typeName,
        argTypeNames = [],
        globalBindings = bindings.valueBindings,
        localBindings = bindings,
        constraints = con}
  attribution
    TypeCheck{}
    (_, AST.PrefixLHS _ args)
    (AG.Inherited env, AST.PrefixLHS (AG.Synthesized funSyn) argSyns)
    =
    (AG.Synthesized $ collect funSyn (AG.syn <$> argSyns),
     AST.PrefixLHS (AG.Inherited $ forkFresh 'p' env) argEnvs)
    where
      argEnvs = AG.Inherited . flip forkFresh env <$> (ZipNonEmpty ('a' :| ['b'..])) <* args
      collect prefixAtts argSyns'
        | let (argNames, argBindings, argCons) = unzip3 $ toList argSyns'
        = prefixAtts{
            argTypeNames = prefixAtts.argTypeNames <> argNames,
            localBindings = mconcat $ prefixAtts.localBindings : argBindings,
            constraints = mconcat $ prefixAtts.constraints : argCons}
      tv = freshTV env
  attribution
    TypeCheck{}
    (_, AST.InfixLHS{})
    (AG.Inherited env, AST.InfixLHS (AG.Synthesized lSyn) name (AG.Synthesized rSyn))
    =
    (AG.Synthesized $ combine lSyn rSyn,
     AST.InfixLHS (AG.Inherited $ forkFresh 'l' env) name (AG.Inherited $ forkFresh 'r' env))
    where
      combine (lName, lBind, lCon) (rName, rBind, rCon) = EquationLHSAttributes{
        lhsTypeName = tv,
        argTypeNames = [lName, rName],
        globalBindings = Map.singleton name varType,
        localBindings =  LocalTypeMap{
          typeBindings= mempty,
          valueBindings= mempty,
          errors= mempty}
         <> lBind <> rBind,
        constraints = lCon <> rCon}
      tv = freshTV env
      varType = TypeVariable tv

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l) =>
         AG.At (TypeCheck l pos s con) (AST.FunctionalDependency l l) where
  attribution TypeCheck{} (_, AST.FunctionalDependency lhs rhs) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (), AST.FunctionalDependency lhs rhs)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          Abstract.Type l ~ AST.Type l) =>
         AG.At (TypeCheck l pos s con) (AST.FieldDeclaration l l) where
  attribution TypeCheck{} (_, AST.ConstructorFields names ty) (AG.Inherited env, AST.ConstructorFields _ tySyn) =
    (AG.Synthesized $ case AG.syn tySyn of
        Success ty -> LocalTypeMap{
          typeBindings= mempty,
          valueBindings= Map.fromSet (const ty) (Set.fromList $ toList names),
          errors= mempty}
        Failure errors -> LocalTypeMap{
          typeBindings= mempty,
          valueBindings= mempty,
          errors= toList errors},
     AST.ConstructorFields names $ AG.Inherited env)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Type l ~ AST.Type l,
          Abstract.DerivingStrategy l ~ AST.DerivingStrategy l,
          ConstraintCollection con,
          Constraints.Language con ~ l,
          Constraints.Position con ~ pos) =>
         AG.At (TypeCheck l pos s con) (AST.DerivingClause l l) where
  attribution TypeCheck{} (_, AST.SimpleDerive name) _ = (AG.Synthesized $ Success (), AST.SimpleDerive name)
  attribution
    TypeCheck{}
    (_, AST.StrategicDerive sup _ types)
    (AG.Inherited env, AST.StrategicDerive _ _ _)
    =
    (AG.Synthesized $ Success (),
     AST.StrategicDerive sup (AG.Inherited $ forkFresh 'd' env) (AG.Inherited (forkFresh 'v' env) <$ types))
  attribution
    TypeCheck{}
    (_, AST.DeriveVia sup types _)
    (AG.Inherited env, AST.DeriveVia _ _ _)
    =
    (AG.Synthesized $ Success (),
     AST.DeriveVia sup (AG.Inherited (forkFresh 't' env) <$ types) (AG.Inherited $ forkFresh 'v' env))

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Type l ~ AST.Type l,
          ConstraintCollection con,
          Constraints.Language con ~ l,
          Constraints.Position con ~ pos) =>
         AG.At (TypeCheck l pos s con) (AST.DerivingStrategy l l) where
  attribution TypeCheck{} (_, AST.Default) _ = (AG.Synthesized $ Success (), AST.Default)
  attribution TypeCheck{} (_, AST.Stock) _ = (AG.Synthesized $ Success (), AST.Stock)
  attribution TypeCheck{} (_, AST.AnyClass) _ = (AG.Synthesized $ Success (), AST.AnyClass)
  attribution TypeCheck{} (_, AST.Newtype) _ = (AG.Synthesized $ Success (), AST.Newtype)
  attribution TypeCheck{} (_, AST.Via sup _) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (), AST.Via sup $ AG.Inherited $ forkFresh 'v' env)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Context l ~ AST.Context l,
          Abstract.Expression l ~ AST.Expression l,
          Abstract.GuardedExpression l ~ AST.GuardedExpression l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.EquationRHS l l) where
  attribution TypeCheck{} (_, AST.NormalRHS{}) (AG.Inherited env, AST.NormalRHS (AG.Synthesized bodySyn)) =
    (AG.Synthesized bodySyn, AST.NormalRHS $ AG.Inherited env)
  attribution
    TypeCheck{extensions}
    (_, AST.GuardedRHS guardeds)
    (AG.Inherited env, AST.GuardedRHS guardedSyns)
    =
    (AG.Synthesized $ collapse <$> traverse AG.syn guardedSyns,
     AST.GuardedRHS
     $ AG.Inherited . (,) constrainToBool <$> liftA2 forkFresh (ZipNonEmpty $ 'a' :| ['b'..]) (env <$ guardeds))
     where
       collapse (ZipNonEmpty ((t1, con1) :| tyCons)) =
         (t1, foldr (\(ty, con) cons-> Constraints.unify t1 ty <> con <> cons) con1 tyCons)
       constrainToBool _env mlt rt = Constraints.unify (fromMaybe (preludeType extensions "Bool") mlt) rt

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Statement l ~ AST.Statement l,
          Abstract.Expression l ~ AST.Expression l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.GuardedExpression l l) where
  attribution
    TypeCheck{}
    (_, AST.GuardedExpression guards _)
    (AG.Inherited (statConBuilder, env), AST.GuardedExpression (ZipList guardSyns) (AG.Synthesized bodySyn))
    =
    (AG.Synthesized $ combine <$> bodySyn <*> guardsCon,
     AST.GuardedExpression
       (AG.Inherited . (,) statConBuilder <$> liftA2 forkFresh (ZipList ['a' ..]) (ZipList guardEnvs))
       (AG.Inherited $ forkFresh 'x' bodyEnv))
    where combine (bodyType, bodyCon) (Endo appGuardsCon) = (bodyType, appGuardsCon bodyCon)
          Ap guardsCon = foldMap (Ap . fmap (Endo . (<>) . snd) . AG.syn) guardSyns
          guardScopes = statementAttribution env (getZipList guards) guardSyns
          -- every guard is in the scope of the ones before it, and the body is in the scope of them all
          guardEnvs = NonEmpty.init guardScopes
          bodyEnv = NonEmpty.last guardScopes

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Declaration l ~ AST.Declaration l,
          Abstract.Pattern l ~ AST.Pattern l,
          Abstract.Expression l ~ AST.Expression l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.Statement l l) where
  attribution TypeCheck{extensions} (_, AST.ExpressionStatement _)
    (AG.Inherited (buildCon, env), AST.ExpressionStatement (AG.Synthesized bodySyn))
    =
    (AG.Synthesized $ addConstraints <$> bodySyn, AST.ExpressionStatement (AG.Inherited env))
    where addConstraints (t, con) = (mempty, con <> buildCon env Nothing t)
  attribution TypeCheck{} (_, AST.BindStatement{})
    (AG.Inherited (buildCon, env), AST.BindStatement patSyn (AG.Synthesized bodySyn))
    =
    (AG.Synthesized $ addConstraints <$> bodySyn,
     AST.BindStatement (AG.Inherited $ forkFresh 'p' env) (AG.Inherited $ forkFresh 'e' env))
    where addConstraints (t, con) =
            (patternBindings' $ AG.syn patSyn,
             con <> patternConstraints (AG.syn patSyn)
             <> buildCon env (Just $ TypeVariable $ patternTypeName $ AG.syn patSyn) t)
  attribution t@TypeCheck{} (_, AST.LetStatement declarations)
    (AG.Inherited (_buildCon, env), AST.LetStatement declSyns)
    =
    (AG.Synthesized $ Success (bindings, con), AST.LetStatement declEnvs)
    where ((bindings, con), declEnvs) = whereAttribution t declarations env declSyns

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Declaration l ~ AST.Declaration l,
          Abstract.CaseAlternative l ~ AST.CaseAlternative l,
          Abstract.Constructor l ~ AST.Constructor l,
          Abstract.Context l ~ AST.Context l,
          Abstract.GuardedExpression l ~ AST.GuardedExpression l,
          Abstract.Statement l ~ AST.Statement l,
          Abstract.FieldBinding l ~ AST.FieldBinding l,
          Abstract.Expression l ~ AST.Expression l,
          Abstract.Value l ~ AST.Value l,
          Abstract.Pattern l ~ AST.Pattern l,
          Abstract.Type l ~ AST.Type l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.Expression l l) where
  attribution
    TypeCheck{}
    -- Outside In §3.5.1, Figure 6, App rule
    (_, AST.ApplyExpression{})
    (AG.Inherited env, AST.ApplyExpression (AG.Synthesized tc1) (AG.Synthesized tc2))
    =
    (AG.Synthesized $ liftA2 apply tc1 tc2,
     AST.ApplyExpression (AG.Inherited $ forkFresh 'f' env) (AG.Inherited $ forkFresh 'a' env))
    where apply :: (Ty l, con)
                -> (Ty l, con)
                -> (Ty l, con)
          apply (t1, c1) (t2, c2) =
            (var, c1 <> c2 <> Constraints.unify t1 (FunctionType (t2) (var)))
          var = TypeVariable (freshTV env)
  attribution
    TypeCheck{}
    -- Outside In §3.5.1, Figure 6, Case rule; Haskell 2010 §3.13
    (i, AST.CaseExpression _ cases)
    (AG.Inherited env,
     AST.CaseExpression (AG.Synthesized scrutineeSyn) caseSyns) =
    (AG.Synthesized $ (,) caseType <$> con,
     AST.CaseExpression
      (AG.Inherited $ forkFresh 's' env)
      (AG.Inherited . flip forkFresh env <$> (ZipList ['a' ..] <* cases)))
    where caseType = TypeVariable $ freshTV env
          con = liftA2 (<>) (snd <$> scrutineeSyn) $
            fold <$> traverse caseConstraints caseSyns
          caseConstraints (AG.Synthesized caseSyn) =
            forA2 scrutineeSyn caseSyn $ \(scrutineeType, _) (lhsTy, rhsTy, caseCon)->
              Constraints.unify scrutineeType lhsTy <> Constraints.unify caseType rhsTy <> caseCon
  attribution
    TypeCheck{extensions}
    -- Haskell 2010 §3.6
    (i, AST.ConditionalExpression{})
    (AG.Inherited env,
     AST.ConditionalExpression (AG.Synthesized condSyn) (AG.Synthesized trueSyn) (AG.Synthesized falseSyn)) =
    (AG.Synthesized $ (,) . fst <$> trueSyn <*> con,
     AST.ConditionalExpression
      (AG.Inherited $ forkFresh 'c' env)
      (AG.Inherited $ forkFresh 't' env)
      (AG.Inherited $ forkFresh 'f' env))
    where con = mconcat <$> sequenceA [
            Constraints.unify (preludeType extensions "Bool") . fst <$> condSyn,
            liftA2 Constraints.unify (fst <$> trueSyn) (fst <$> falseSyn),
            snd <$> condSyn,
            snd <$> trueSyn,
            snd <$> falseSyn]
  attribution TypeCheck{} (i, AST.ConstructorExpression{}) (AG.Inherited env, AST.ConstructorExpression consSyn) =
    (AG.Synthesized $ AG.syn consSyn, AST.ConstructorExpression $ AG.Inherited env)
  attribution
    TypeCheck{extensions}
    (_, AST.DoExpression{})
    (AG.Inherited env, AST.DoExpression (AG.Synthesized bodySyn))
    = (AG.Synthesized syn, AST.DoExpression $ AG.Inherited inh)
    where (syn, inh) = doAttribution extensions env bodySyn
  attribution
    TypeCheck{extensions}
    (_, AST.MDoExpression{})
    (AG.Inherited env, AST.MDoExpression (AG.Synthesized bodySyn))
    -- the recursive bindings additionally call for a MonadFix instance, which is not in the Prelude to name
    = (AG.Synthesized syn, AST.MDoExpression $ AG.Inherited inh)
    where (syn, inh) = doAttribution extensions env bodySyn
  attribution
    TypeCheck{extensions}
    (_, AST.QualifiedDoExpression sup modName _)
    (AG.Inherited env, AST.QualifiedDoExpression _ _ (AG.Synthesized bodySyn))
    -- the bind operators come from the named module rather than the Prelude, which this ignores
    = (AG.Synthesized syn, AST.QualifiedDoExpression sup modName $ AG.Inherited inh)
    where (syn, inh) = doAttribution extensions env bodySyn
  attribution
    TypeCheck{extensions}
    (_, AST.MDoQualifiedExpression sup sup' modName _)
    (AG.Inherited env, AST.MDoQualifiedExpression _ _ _ (AG.Synthesized bodySyn))
    = (AG.Synthesized syn, AST.MDoQualifiedExpression sup sup' modName $ AG.Inherited inh)
    where (syn, inh) = doAttribution extensions env bodySyn
  attribution
    TypeCheck{}
    -- Outside In §3.5.1, Figure 6, App rule, twice; Haskell 2010 §3.4
    (_, AST.InfixExpression{})
    (AG.Inherited env, AST.InfixExpression (AG.Synthesized lSyn) (AG.Synthesized opSyn) (AG.Synthesized rSyn))
    =
    (AG.Synthesized $ liftA3 apply lSyn opSyn rSyn,
     AST.InfixExpression
       (AG.Inherited $ forkFresh 'l' env)
       (AG.Inherited $ forkFresh 'o' env)
       (AG.Inherited $ forkFresh 'r' env))
    where
      apply (lT, lCon) (opT, opCon) (rT, rCon) =
        (resultType,
         mconcat [
            Constraints.unify opT (FunctionType lT
                                 $ FunctionType rT resultType),
            lCon, opCon, rCon])
      resultType = TypeVariable $ freshTV env
  attribution
    TypeCheck{}
    (i, AST.LeftSectionExpression{})
    (AG.Inherited env, AST.LeftSectionExpression (AG.Synthesized argSyn) op)
    =
    (AG.Synthesized $ liftA2 apply opLookup argSyn, AST.LeftSectionExpression (AG.Inherited $ forkFresh 'l' env) op)
    where
      apply opT (argT, argCon) =
        (resultType,
         argCon <> Constraints.unify opT (FunctionType (argT) (resultType)))
      opLookup = placeError i $ maybe (Failure $ UnknownValue op) Success (Map.lookup op env.bindings.valueBindings)
      resultType = TypeVariable $ freshTV env
  attribution
    TypeCheck{}
    (i, AST.RightSectionExpression{})
    (AG.Inherited env, AST.RightSectionExpression op (AG.Synthesized argSyn))
    =
    (AG.Synthesized $ liftA2 apply opLookup argSyn, AST.RightSectionExpression op (AG.Inherited $ forkFresh 'r' env))
    where
      apply opT (argT, argCon) =
        (resultType,
         argCon
         <> (Constraints.unify opT
             $ FunctionType leftArgType
             $ FunctionType argT resultType))
      opLookup = placeError i $ maybe (Failure $ UnknownValue op) Success (Map.lookup op env.bindings.valueBindings)
      resultType = TypeVariable $ freshTV $ forkFresh 'x' env
      leftArgType = TypeVariable $ freshTV $ forkFresh 'l' env
  attribution
    TypeCheck{}
    -- Outside In §3.5.1, Figure 6, Abs rule; Haskell 2010 §3.3
    ((start, _, end), AST.LambdaExpression patterns _)
    (AG.Inherited env, AST.LambdaExpression patSyns (AG.Synthesized bodySyn))
    =
    (AG.Synthesized
     $ case nonEmpty patVarDuplicates
       of Just duplicates -> Failure $ pure (start, DuplicatePatternVariables duplicates)
          Nothing -> flip (foldr (abstract . AG.syn)) patSyns <$> bodySyn,
     AST.LambdaExpression (AG.Inherited <$> patEnvs) (AG.Inherited bodyEnv))
    where
      abstract :: (AST.Name l, LocalTypeMap l pos con, con)
               -> (Ty l, con)
               -> (Ty l, con)
      abstract (patVar, _, patCon) (rhsType, rhsCon) =
        (FunctionType (TypeVariable patVar) (rhsType),
         patCon <> rhsCon)
      patEnvs = flip forkFresh env <$> (ZipNonEmpty ('a' :| ['b' ..]) <* patterns)
      bodyEnv = forkFresh 'x' $ extendWith patVarBindings env
      patVarBindings = foldMap (\(AG.Synthesized (_, varBindings, _)) -> varBindings) patSyns
      patVarDuplicates =
        Map.keys $ Map.filter (> Sum 1)
        $ foldMap (\(AG.Synthesized (_, LocalTypeMap{valueBindings}, _)) -> Sum 1 <$ valueBindings) patSyns
  attribution
    t@TypeCheck{}
    -- Outside In §5.4, Figure 13, Let rule, but generalizing per Haskell 2010 §4.5.2; Haskell 2010 §3.12
    ((start, _, end), AST.LetExpression bindings _)
    (AG.Inherited env, AST.LetExpression bindSyns (AG.Synthesized bodySyn))
    =
    (AG.Synthesized $ ((bindCon <>) <$>) <$> bodySyn,
     AST.LetExpression bindEnvs (AG.Inherited bodyEnv))
    where
      ((boundEnv, bindCon), bindEnvs) = whereAttribution t bindings env bindSyns
      env' = extendWith boundEnv env
      bodyEnv = forkFresh 'x' env'
  attribution
    TypeCheck{}
    (_, AST.LambdaCaseExpression sup alternatives)
    (AG.Inherited env, AST.LambdaCaseExpression _ alternativeSyns)
    =
    (AG.Synthesized $ (,) (FunctionType (argType) (resultType)) <$> alternativesCon,
     AST.LambdaCaseExpression sup (AG.Inherited . (`forkFresh` env) <$> (ZipList ['a' ..] <* alternatives)))
    where argType = TypeVariable $ freshTV env
          resultType = TypeVariable $ freshTV (forkFresh internalPrefix env)
          Ap alternativesCon = foldMap (Ap . fmap constrain . AG.syn) alternativeSyns
          constrain (lhsType, rhsType, alternativeCon) =
            alternativeCon <> Constraints.unify argType lhsType <> Constraints.unify resultType rhsType
  attribution
    TypeCheck{extensions}
    -- Haskell 2010 §3.11
    (_, AST.ListComprehension _ qualifiers)
    (AG.Inherited env, AST.ListComprehension (AG.Synthesized bodySyn) qualifierSyns)
    =
    (AG.Synthesized $ comprehend <$> bodySyn <*> qualifiersCon,
     AST.ListComprehension
      (AG.Inherited bodyEnv)
      (AG.Inherited . (,) qualifierCon <$> liftA2 forkFresh (ZipNonEmpty $ 'a' :| ['b' ..]) qualifierEnvs))
    where comprehend (bodyType, bodyCon) qualCon = (ListType bodyType, bodyCon <> qualCon)
          Ap qualifiersCon = foldMap (Ap . (snd <$>) . AG.syn) qualifierSyns
          -- a generator draws its bindings from a list, while a guard has to be a Bool
          qualifierCon _ (Just lhsType) rhsType = Constraints.unify rhsType (ListType lhsType)
          qualifierCon _ Nothing rhsType = Constraints.unify rhsType (preludeType extensions "Bool")
          -- every qualifier is in the scope of the ones before it, and the body is in the scope of them all
          qualifierScopes = statementAttribution env qualifiers qualifierSyns
          qualifierEnvs = ZipNonEmpty $ NonEmpty.fromList $ NonEmpty.init qualifierScopes
          bodyEnv = forkFresh 'x' $ NonEmpty.last qualifierScopes
  -- Haskell 2010 §3.7
  attribution TypeCheck{} (i, AST.ListExpression items) (AG.Inherited env, AST.ListExpression itemSyns) =
    (AG.Synthesized unified, AST.ListExpression $ AG.Inherited <$> itemEnvs)
    where
      itemEnvs = flip forkFresh env <$> (ZipList ['a' ..] <* items)
      itemType = TypeVariable $ freshTV env
      itemTypeCons = traverse AG.syn itemSyns
      constrainItem (t, con) = con <> Constraints.unify t itemType
      unified = (,) (ListType itemType) . fold . (constrainItem <$>) <$> itemTypeCons
  attribution TypeCheck{} (_, AST.LiteralExpression{}) (AG.Inherited env, AST.LiteralExpression valueSyn) =
    (AG.Synthesized $ AG.syn valueSyn, AST.LiteralExpression $ AG.Inherited env)
  attribution
    TypeCheck{extensions}
    (_, AST.MultiWayIfExpression branches)
    (AG.Inherited env, AST.MultiWayIfExpression branchSyns)
    =
    (AG.Synthesized $ (,) resultType <$> branchesCon,
     AST.MultiWayIfExpression
      (AG.Inherited . (,) guardCon . (`forkFresh` env) <$> (ZipList ['a' ..] <* branches)))
    where resultType = TypeVariable $ freshTV env
          Ap branchesCon = foldMap (Ap . (constrain <$>) . AG.syn) branchSyns
          constrain (branchType, branchCon) = branchCon <> Constraints.unify resultType branchType
          -- a pattern guard matches the type of its pattern, a boolean guard is a Bool
          guardCon _ (Just lhsType) rhsType = Constraints.unify rhsType lhsType
          guardCon _ Nothing rhsType = Constraints.unify rhsType (preludeType extensions "Bool")
  -- Haskell 2010 §3.4, negate, hence Num
  attribution TypeCheck{extensions} (_, AST.Negate) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (FunctionType (ty) (ty), con), AST.Negate)
    where ty = TypeVariable $ freshTV env
          con = Constraints.fromContext [ClassConstraint (preludeName extensions "Num") ty]
  attribution
    TypeCheck{}
    -- Haskell 2010 §3.15.2 and §3.15.3
    (i, AST.RecordExpression _ fields)
    (AG.Inherited env, AST.RecordExpression (AG.Synthesized headSyn) fieldSyns)
    =
    (AG.Synthesized checked,
     AST.RecordExpression
      (AG.Inherited $ forkFresh internalPrefix env)
      (AG.Inherited . (`forkFresh` env) <$> (ZipList ['a' ..] <* fields)))
    where -- the type of the whole expression is the type of its head, which may be a known record type
          checked = headSyn `bindValidation` \(headType, con)->
            let recordType = recordResultType headType
            in (,) recordType . (con <>) <$> recordFieldsConstraint env i recordType fieldSyns
  attribution
    TypeCheck{}
    (i, AST.WildcardRecordExpression sup constructor fields)
    (AG.Inherited env, AST.WildcardRecordExpression _ _ fieldSyns)
    =
    -- TODO: check the fields the wildcard stands for
    (AG.Synthesized checked,
     AST.WildcardRecordExpression sup constructor
      (AG.Inherited . (`forkFresh` env) <$> (ZipList ['a' ..] <* fields)))
    where checked = placeError i (valueReferenceAttribution env constructor) `bindValidation` \(headType, con)->
            let recordType = recordResultType headType
            in (,) recordType . (con <>) <$> recordFieldsConstraint env i recordType fieldSyns
  attribution
    TypeCheck{}
    (i, AST.GetField _ fieldName)
    (AG.Inherited env, AST.GetField (AG.Synthesized recordSyn) _)
    =
    (AG.Synthesized $ recordSyn `bindValidation` \(recordType, recordCon)->
        (,) fieldType . (recordCon <>)
        <$> placeError i (recordFieldConstraint env recordType (Abstract.unqualifiedName fieldName) fieldType),
     AST.GetField (AG.Inherited $ forkFresh 'r' env) fieldName)
    where fieldType = TypeVariable $ freshTV env
  attribution TypeCheck{} (i, AST.FieldProjection fieldNames) (AG.Inherited env, _) =
    (AG.Synthesized $ (,) (FunctionType (head steps) (last steps)) <$> projectionCon,
     AST.FieldProjection fieldNames)
    where -- the node has no children, so every letter is free to name the type of one step of the projection
          steps = [TypeVariable $ freshTV (forkFresh c env) | c <- take (length fieldNames + 1) ['a' ..]]
          Ap projectionCon = foldMap Ap (zipWith3 project (toList fieldNames) steps (tail steps))
          project fieldName from to =
            placeError i $ recordFieldConstraint env from (Abstract.unqualifiedName fieldName) to
  -- Outside In §3.5.1, Figure 6, VarCon rule
  attribution TypeCheck{} (i, AST.ReferenceExpression var) (AG.Inherited env, _) =
    (AG.Synthesized $ placeError i $ valueReferenceAttribution env var, AST.ReferenceExpression var)
  attribution
    TypeCheck{extensions}
    -- Haskell 2010 §3.10, enumFrom and friends, hence Enum
    (_, AST.SequenceExpression _ step to)
    (AG.Inherited env, AST.SequenceExpression (AG.Synthesized fromSyn) stepSyn toSyn)
    =
    (AG.Synthesized $ enumerate <$> fromSyn <*> traverse AG.syn stepSyn <*> traverse AG.syn toSyn,
     AST.SequenceExpression
      (AG.Inherited $ forkFresh 'f' env)
      (AG.Inherited (forkFresh 's' env) <$ step)
      (AG.Inherited (forkFresh 't' env) <$ to))
    where enumerate (fromType, fromCon) step to =
            (ListType fromType,
             mconcat [fromCon,
                      foldMap (alignWith fromType) step,
                      foldMap (alignWith fromType) to,
                      Constraints.fromContext [ClassConstraint (preludeName extensions "Enum") fromType]])
          alignWith fromType (t, con) = con <> Constraints.unify fromType t
  attribution
    TypeCheck{}
    -- Haskell 2010 §3.8
    (_, AST.TupleExpression items)
    (AG.Inherited env, AST.TupleExpression itemSyns)
    =
    (AG.Synthesized
     $ (,) . TupleType . nonEmptyItems . (fst <$>)
       <$> itemTypeCons
       <*> (foldr ((<>) . snd) mempty <$> itemTypeCons),
     AST.TupleExpression (AG.Inherited . flip forkFresh env <$> (ZipNonEmpty ('a' :| ['b' ..]) <* items)))
    where
      itemTypeCons = traverse AG.syn itemSyns
  attribution
    TypeCheck{}
    -- Haskell 2010 §3.16; Outside In §5.4, Figure 13, LetA rule, the monomorphic annotation
    (_, AST.TypedExpression{})
    (AG.Inherited env, AST.TypedExpression (AG.Synthesized eSyn) (AG.Synthesized tSyn))
    =
    (AG.Synthesized $ (,) <$> tSyn <*> ((<>) . snd <$> eSyn <*> (Constraints.unify . fst <$> eSyn <*> tSyn)),
     AST.TypedExpression (AG.Inherited $ forkFresh 'e' env) (AG.Inherited $ forkFresh 't' env))

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Expression l ~ AST.Expression l,
          Abstract.Context l ~ AST.Context l,
          Abstract.Type l ~ AST.Type l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.FieldBinding l l) where
  attribution TypeCheck{} (_, AST.FieldBinding name _) (AG.Inherited env, AST.FieldBinding _ (AG.Synthesized valSyn)) =
    (AG.Synthesized $ valSyn <&> \(t, con)-> (name, t, con),
     AST.FieldBinding name $ AG.Inherited env)
  attribution TypeCheck{} (i, AST.PunnedFieldBinding sup name) (AG.Inherited env, _) =
    (AG.Synthesized $ placeError i $ valueReferenceAttribution env name <&> \(t, con)-> (name, t, con),
     AST.PunnedFieldBinding sup name)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.ModuleName l ~ AST.ModuleName l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Constructor l ~ AST.Constructor l,
          Abstract.Type l ~ AST.Type l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.Value l l) where
  -- Haskell 2010 §3.2, fromInteger, hence Num
  attribution TypeCheck{extensions} (_, AST.IntegerLiteral n) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (ty, con), AST.IntegerLiteral n)
    where ty = TypeVariable $ freshTV env
          con = Constraints.fromContext [ClassConstraint (preludeName extensions "Num") ty]
  -- Haskell 2010 §3.2, fromRational, hence Fractional
  attribution TypeCheck{extensions} (_, AST.FloatingLiteral r) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (ty, con), AST.FloatingLiteral r)
    where ty = TypeVariable $ freshTV env
          con = Constraints.fromContext [ClassConstraint (preludeName extensions "Fractional") ty]
  attribution TypeCheck{extensions} (_, AST.CharLiteral c) _ =
    (AG.Synthesized $ Success (preludeType extensions "Char", mempty), AST.CharLiteral c)
  attribution TypeCheck{extensions} (_, AST.StringLiteral s) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (ty, con), AST.StringLiteral s)
    where (ty, con)
            | Map.findWithDefault False Extensions.OverloadedStrings extensions
            = (TypeVariable $ freshTV env,
               Constraints.fromContext [ClassConstraint (preludeName extensions "IsString") ty])
            | otherwise = (preludeType extensions "String", mempty)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Context l ~ AST.Context l,
          Abstract.Expression l ~ AST.Expression l,
          Abstract.Pattern l ~ AST.Pattern l,
          Abstract.Constructor l ~ AST.Constructor l,
          Abstract.Value l ~ AST.Value l,
          ConstraintCollection con,
          Constraints.Language con ~ l,
          Constraints.Position con ~ pos) =>
         AG.At (TypeCheck l pos s con) (AST.Pattern l l) where
  attribution TypeCheck{} (_, AST.VariablePattern name) (AG.Inherited env, _) =
    (AG.Synthesized (tv,
                     LocalTypeMap{
                        typeBindings= Map.singleton tv GroundKind,
                        valueBindings= Map.singleton name varType,
                        errors= mempty},
                     mempty),
     AST.VariablePattern name)
    where tv = freshTV env
          varType = TypeVariable tv
  attribution TypeCheck{} (_, AST.WildcardPattern) (AG.Inherited env, _) =
    (AG.Synthesized (tv, setLocalTypes (Map.singleton tv GroundKind) mempty, mempty),
     AST.WildcardPattern)
    where tv = freshTV env
  attribution TypeCheck{} (_, AST.LiteralPattern{}) (AG.Inherited env, AST.LiteralPattern (AG.Synthesized valSyn)) =
    (AG.Synthesized (tv, setLocalTypes (Map.singleton tv GroundKind) mempty,
                     case valSyn of
                        Failure err -> Constraints.assignError tv err
                        -- the literal's own constraints, a Num or an IsString, apply to the matched type as well
                        Success (t, valCon) -> valCon <> Constraints.assignType tv t),
     AST.LiteralPattern $ AG.Inherited env)
    where tv = freshTV env
  attribution TypeCheck{} (_, AST.TuplePattern items) (AG.Inherited env, AST.TuplePattern itemSyns) =
    (AG.Synthesized (tv, patternBindings tv itemSyns,
                     Constraints.assignType tv tupleType <> foldMap (patternConstraints . AG.syn) itemSyns),
     AST.TuplePattern (AG.Inherited . (`forkFresh` env) <$> (ZipNonEmpty ('a' :| ['b' ..]) <* items)))
    where tv = freshTV env
          tupleType = TupleType (nonEmptyItems $ TypeVariable . patternTypeName . AG.syn <$> itemSyns)
  attribution TypeCheck{} (_, AST.ListPattern items) (AG.Inherited env, AST.ListPattern itemSyns) =
    (AG.Synthesized (tv, patternBindings tv itemSyns,
                     Constraints.assignType tv (ListType itemType)
                     <> foldMap (Constraints.unify itemType . TypeVariable . patternTypeName . AG.syn) itemSyns
                     <> foldMap (patternConstraints . AG.syn) itemSyns),
     AST.ListPattern (AG.Inherited . (`forkFresh` env) <$> (ZipList ['a' ..] <* items)))
    where tv = freshTV env
          itemType = TypeVariable $ freshTV (forkFresh internalPrefix env)
  attribution TypeCheck{} (_, AST.AsPattern name _) (AG.Inherited env, AST.AsPattern _ patSyn) =
    (AG.Synthesized (patternTypeName $ AG.syn patSyn,
                     setLocalValues (Map.singleton name $ TypeVariable $ patternTypeName $ AG.syn patSyn) mempty
                     <> patternBindings' (AG.syn patSyn),
                     patternConstraints $ AG.syn patSyn),
     AST.AsPattern name $ AG.Inherited $ forkFresh 'a' env)
  attribution TypeCheck{} (_, AST.IrrefutablePattern{}) (AG.Inherited env, AST.IrrefutablePattern patSyn) =
    (AG.Synthesized $ AG.syn patSyn, AST.IrrefutablePattern $ AG.Inherited $ forkFresh 'a' env)
  attribution TypeCheck{} (_, AST.BangPattern sup _) (AG.Inherited env, AST.BangPattern _ patSyn) =
    (AG.Synthesized $ AG.syn patSyn, AST.BangPattern sup $ AG.Inherited $ forkFresh 'a' env)
  attribution TypeCheck{} (_, AST.LazyPattern sup _) (AG.Inherited env, AST.LazyPattern _ patSyn) =
    (AG.Synthesized $ AG.syn patSyn, AST.LazyPattern sup $ AG.Inherited $ forkFresh 'a' env)
  attribution TypeCheck{}
    (_, AST.TypedPattern{})
    (AG.Inherited env, AST.TypedPattern patSyn (AG.Synthesized typeSyn))
    =
    (AG.Synthesized (patternTypeName $ AG.syn patSyn, patternBindings' (AG.syn patSyn),
                     patternConstraints (AG.syn patSyn)
                     <> case typeSyn of
                          Failure err -> Constraints.assignError (patternTypeName $ AG.syn patSyn) err
                          Success t -> Constraints.assignType (patternTypeName $ AG.syn patSyn) t),
     AST.TypedPattern (AG.Inherited $ forkFresh 'p' env) (AG.Inherited $ forkFresh 't' env))
  attribution TypeCheck{}
    -- Outside In §3.5.1, Figure 6, Case rule, Ki : ∀a.υi → T a; Haskell 2010 §3.17
    (_, AST.ConstructorPattern _ typeApps args)
    (AG.Inherited env, AST.ConstructorPattern (AG.Synthesized consSyn) _ argSyns)
    =
    (AG.Synthesized (tv, patternBindings tv argSyns,
                     foldMap (patternConstraints . AG.syn) argSyns <> constructed tv consSyn argSyns),
     AST.ConstructorPattern
      (AG.Inherited $ forkFresh internalPrefix env)
      (AG.Inherited . (`forkFresh` env) <$> (ZipList ['A' ..] <* typeApps))
      (AG.Inherited . (`forkFresh` env) <$> (ZipList ['a' ..] <* args)))
    where tv = freshTV env
  attribution TypeCheck{}
    (i, AST.InfixPattern{})
    (AG.Inherited env, AST.InfixPattern leftSyn op rightSyn)
    =
    (AG.Synthesized (tv, patternBindings tv [leftSyn, rightSyn],
                     patternConstraints (AG.syn leftSyn) <> patternConstraints (AG.syn rightSyn)
                     <> constructed tv (placeError i $ valueReferenceAttribution env op) [leftSyn, rightSyn]),
     AST.InfixPattern (AG.Inherited $ forkFresh 'l' env) op (AG.Inherited $ forkFresh 'r' env))
    where tv = freshTV env

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Pattern l ~ AST.Pattern l) =>
         AG.At (TypeCheck l pos s con) (AST.FieldPattern l l) where
  attribution TypeCheck{} (_, AST.FieldPattern name _) (AG.Inherited env, AST.FieldPattern _ patSyn) =
    (AG.Synthesized $ replaceName $ AG.syn patSyn, AST.FieldPattern name $ AG.Inherited env)
    where replaceName (_, bindings, con) = (name, bindings, con)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Context l ~ AST.Context l,
          Abstract.Expression l ~ AST.Expression l,
          Abstract.Constructor l ~ AST.Constructor l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.Constructor l l) where
  -- TODO: Distinguish between a constructor in an expression and in a type
  -- Outside In §3.5.1, Figure 6, VarCon rule, for a constructor K
  attribution TypeCheck{} (i, AST.ConstructorReference name) (AG.Inherited env, _) =
    (AG.Synthesized $ case valueReferenceAttribution env name of
        Success typeCon -> Success typeCon
        Failure _ -> Success (ConstructorType name, mempty),
     AST.ConstructorReference name)
  attribution TypeCheck{} (i, AST.EmptyListConstructor) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (ListType $ TypeVariable $ freshTV env, mempty),
     AST.EmptyListConstructor)
  attribution TypeCheck{} (i, AST.UnitConstructor) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (UnitType, mempty), AST.UnitConstructor)
  attribution TypeCheck{} (i, AST.TupleConstructor n) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (foldr abstract (TupleType components) components, mempty),
     AST.TupleConstructor n)
    where -- the constructor node has no children, so every letter is free to name a component type variable
          components = NonEmpty.fromList
                       [TypeVariable $ freshTV (forkFresh c env) | c <- take (max 1 n) ['a' ..]]
          abstract component result = FunctionType (component) (result)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Context l ~ AST.Context l,
          Abstract.FieldDeclaration l ~ AST.FieldDeclaration l,
          ConstraintCollection con,
          Constraints.Language con ~ l,
          Constraints.Position con ~ pos,
          InhAtts pos s con (Abstract.DataConstructor l l) ~ (Ty l, [TyVarBinding l], TypeEnv l pos con),
          SynAtts l pos s con (Abstract.DataConstructor l l)
            ~ Validation (TypeErrors l pos con) (AST.Name l, Ty l, LocalTypeMap l pos con),
          SynAtts l pos s con (Abstract.FieldDeclaration l l) ~ LocalTypeMap l pos con,
          SynAtts l pos s con (AST.FieldDeclaration l l) ~ LocalTypeMap l pos con) =>
         AG.At (TypeCheck l pos s con) (AST.DataConstructor l l) where
  attribution
    TypeCheck{}
    (_, AST.Constructor name types)
    (AG.Inherited (resultType, _vars, env), AST.Constructor _ typeSyns)
    =
    (AG.Synthesized $ (,,) name <$> constructorType <*> pure mempty,
     AST.Constructor name $ AG.Inherited env <$ types)
    where constructorType =
            foldr FunctionType resultType
            <$> traverse AG.syn typeSyns
  attribution
    TypeCheck{}
    (_, AST.RecordConstructor name fields)
    (AG.Inherited (resultType, _vars, env), AST.RecordConstructor _ fieldSyns)
    =
    (AG.Synthesized $ Success (name, constructorType, fieldBindings),
     AST.RecordConstructor name $ AG.Inherited env <$ fields)
    where (constructorType, fieldBindings) = recordConstructorAttributes resultType fieldSyns
  attribution
    TypeCheck{}
    (_, AST.ExistentialConstructor vars _ _)
    (AG.Inherited (resultType, _vars, env),
     AST.ExistentialConstructor varSyns (AG.Synthesized contextSyn) (AG.Synthesized innerSyn))
    =
    (AG.Synthesized $ combine <$> contextSyn <*> innerSyn,
     AST.ExistentialConstructor (AG.Inherited . (`forkFresh` env) <$> (ZipList ['a' ..] <* vars))
                                (AG.Inherited contextEnv)
                                (AG.Inherited (resultType, [], forkFresh 'e' env)))
    where contextEnv = forkFresh 'x' env
          existVarBindings = existentialVarBindings varSyns
          combine (context, _con) (name, constructorType, fields) =
            (name, quantifyTypeIn context existVarBindings constructorType,
             setLocalValues (Map.map (quantifyField context) fields.valueBindings) fields)
          quantifyField context fieldType =
            quantifyTypeIn context existVarBindings
                           (ForallType existVarBindings (ConstrainedType context fieldType))

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Kind l ~ AST.Type l,
          Abstract.Context l ~ AST.Context l,
          Abstract.Expression l ~ AST.Expression l) =>
         AG.At (TypeCheck l pos s con) (AST.GADTConstructor l l) where
  attribution TypeCheck{}
    ((pos, _, _), AST.GADTConstructors names vars context t)
    (AG.Inherited env, AST.GADTConstructors _ varSyns contextSyn typeSyn)
    =
    (AG.Synthesized $ case constructorType of
        Success ty -> LocalTypeMap{
          typeBindings= mempty,
          valueBindings= Map.fromSet (const ty) (Set.fromList $ toList names),
          errors= mempty}
        Failure errors -> LocalTypeMap{
          typeBindings= mempty,
          valueBindings= mempty,
          errors= toList errors},
     AST.GADTConstructors names (AG.Inherited env <$ vars) (AG.Inherited env) (AG.Inherited env))
    where
      constructorType = ForallType
                        <$> traverse (fmap toBinding . AG.syn) (toList varSyns)
                        <*> (ConstrainedType <$> (fst <$> AG.syn contextSyn) <*> AG.syn typeSyn)
      toBinding (name, inferred, kind) = TyVarBinding inferred name kind

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Kind l ~ AST.Type l,
          Abstract.Context l ~ AST.Context l,
          Abstract.Expression l ~ AST.Expression l,
          Abstract.Constructor l ~ AST.Constructor l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.Type l l) where
  -- this is where the type syntax is interpreted into the type the checker works with
  attribution TypeCheck{} (_, AST.ConstructorType{}) (AG.Inherited env, AST.ConstructorType conSyn) =
    (AG.Synthesized $ fst <$> AG.syn conSyn, AST.ConstructorType $ AG.Inherited env)
  attribution TypeCheck{} (_, AST.FunctionConstructorType) _ =
    (AG.Synthesized $ Success FunctionConstructor, AST.FunctionConstructorType)
  attribution TypeCheck{} (_, AST.FunctionType{}) (AG.Inherited env, AST.FunctionType lSyn rSyn) =
    (AG.Synthesized $ FunctionType <$> AG.syn lSyn <*> AG.syn rSyn,
     AST.FunctionType (AG.Inherited $ forkFresh 'l' env) (AG.Inherited $ forkFresh 'r' env))
  attribution TypeCheck{} (_, AST.ConstrainedType{}) (AG.Inherited env, AST.ConstrainedType lSyn rSyn) =
    (AG.Synthesized $ ConstrainedType . fst <$> AG.syn lSyn <*> AG.syn rSyn,
     AST.ConstrainedType (AG.Inherited $ forkFresh 'l' env) (AG.Inherited $ forkFresh 'r' env))
  attribution TypeCheck{} (_, AST.TypeApplication{}) (AG.Inherited env, AST.TypeApplication lSyn rSyn) =
    (AG.Synthesized $ ApplyType <$> AG.syn lSyn <*> AG.syn rSyn,
     AST.TypeApplication (AG.Inherited $ forkFresh 'l' env) (AG.Inherited $ forkFresh 'r' env))
  attribution TypeCheck{} (_, AST.ListType{}) (AG.Inherited env, AST.ListType itemSyn) =
    (AG.Synthesized $ ListType <$> AG.syn itemSyn, AST.ListType (AG.Inherited $ forkFresh 'i' env))
  attribution TypeCheck{} (_, AST.TupleType items) (AG.Inherited env, AST.TupleType itemSyns) =
    (AG.Synthesized $ TupleType . nonEmptyItems <$> traverse AG.syn itemSyns,
     AST.TupleType (AG.Inherited . (`forkFresh` env) <$> (ZipNonEmpty ('a' :| ['b' ..]) <* items)))
  attribution TypeCheck{} (_, AST.TypeVariable name) (AG.Inherited env, _) =
    (AG.Synthesized $ Success $ TypeVariable name, AST.TypeVariable name)
  attribution TypeCheck{} (_, AST.StrictType{}) (AG.Inherited env, AST.StrictType (AG.Synthesized tySyn)) =
    (AG.Synthesized $ StrictType <$> tySyn, AST.StrictType $ AG.Inherited $ forkFresh 's' env)
  attribution TypeCheck{} (_, AST.LazyType sup _) (AG.Inherited env, AST.LazyType _ (AG.Synthesized tySyn)) =
    (AG.Synthesized $ tySyn, AST.LazyType sup $ AG.Inherited $ forkFresh 'l' env)
  attribution
    TypeCheck{}
    (_, AST.LinearFunctionType{})
    (AG.Inherited env, AST.LinearFunctionType (AG.Synthesized lSyn) (AG.Synthesized rSyn))
    =
    (AG.Synthesized $ FunctionType <$> lSyn <*> rSyn,
     AST.LinearFunctionType (AG.Inherited $ forkFresh 'l' env) (AG.Inherited $ forkFresh 'r' env))
  attribution
    TypeCheck{}
    (_, AST.InfixTypeApplication _ op _)
    (AG.Inherited env, AST.InfixTypeApplication lSyn _ rSyn)
    =
    (AG.Synthesized $ (\l r-> ConstructorType op `ApplyType` l `ApplyType` r) <$> AG.syn lSyn <*> AG.syn rSyn,
     AST.InfixTypeApplication (AG.Inherited $ forkFresh 'l' env) op (AG.Inherited $ forkFresh 'r' env))
  attribution
    TypeCheck{}
    (_, AST.ForallType bindingChildren _)
    (AG.Inherited env, AST.ForallType bindingSyns (AG.Synthesized bodySyn))
    =
    (AG.Synthesized $ (\bindings body-> ForallType (toList (typeVarBinding <$> bindings)) body)
                      <$> traverse AG.syn bindingSyns
                      <*> bodySyn,
     AST.ForallType ((AG.Inherited $ forkFresh 'b' env) <$ bindingChildren) (AG.Inherited $ forkFresh 'b' env))
  attribution TypeCheck{} (_, AST.TypeWildcard) _ =
    (AG.Synthesized $ Success WildcardType, AST.TypeWildcard)
  attribution TypeCheck{} (_, AST.GroundTypeKind) _ =
    (AG.Synthesized $ Success GroundKind, AST.GroundTypeKind)
  attribution TypeCheck{} (_, AST.TypeKind{}) (AG.Inherited env, AST.TypeKind (AG.Synthesized tySyn)) =
    (AG.Synthesized $ tySyn, AST.TypeKind $ AG.Inherited $ forkFresh 'k' env)
  attribution
    TypeCheck{}
    (_, AST.KindedType{})
    (AG.Inherited env, AST.KindedType (AG.Synthesized tySyn) _)
    =
    (AG.Synthesized $ tySyn,
     AST.KindedType (AG.Inherited $ forkFresh 'k' env) (AG.Inherited $ forkFresh 'k' env))

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Kind l ~ AST.Type l,
          Abstract.Context l ~ AST.Context l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.TypeVarBinding l l) where
  attribution TypeCheck{}
    (_, AST.ExplicitlyKindedTypeVariable inf name _kind)
    (AG.Inherited env, AST.ExplicitlyKindedTypeVariable _ _ (AG.Synthesized kindSyn))
    =
    (AG.Synthesized $ (,,) name inf . Just <$> kindSyn,
     AST.ExplicitlyKindedTypeVariable inf name (AG.Inherited env))
  attribution TypeCheck{} (_, AST.ImplicitlyKindedTypeVariable inf name) _ =
    (AG.Synthesized $ Success (name, inf, Nothing), AST.ImplicitlyKindedTypeVariable inf name)
  attribution TypeCheck{} (_, AST.WildcardTypeBinding) (AG.Inherited env, _) =
    (AG.Synthesized $ Success (freshTV env, False, Nothing), AST.WildcardTypeBinding)
  attribution TypeCheck{}
    (_, AST.ExplicitlyKindedWildcardTypeBinding _kind)
    (AG.Inherited env, AST.ExplicitlyKindedWildcardTypeBinding (AG.Synthesized kindSyn))
    =
    (AG.Synthesized $ (,,) (freshTV env) False . Just <$> kindSyn,
     AST.ExplicitlyKindedWildcardTypeBinding (AG.Inherited env))

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Context l ~ AST.Context l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.Context l l) where
  attribution
    TypeCheck{}
    (_, AST.ClassConstraint name _)
    (AG.Inherited env, AST.ClassConstraint _ (AG.Synthesized tySyn))
    =
    (AG.Synthesized $ tySyn <&> \ty->
        let constraint = [ClassConstraint name ty]
        in (constraint, Constraints.fromContext constraint),
     AST.ClassConstraint name (AG.Inherited env))
  -- Haskell 2010 §4.1.3
  attribution TypeCheck{} (i, AST.TypeConstraint{}) (AG.Inherited env, AST.TypeConstraint (AG.Synthesized tySyn)) =
    (AG.Synthesized $ bindValidation tySyn classConstraint,
     AST.TypeConstraint $ AG.Inherited env)
    where classConstraint t = case applicationSpine t of
            (ConstructorType name, [arg]) -> Success ([constraint], Constraints.fromContext [constraint])
              where constraint = ClassConstraint name arg
            (ConstructorType name, _:_) -> placeError i $ Failure $ MultiParamClass name
            _ -> placeError i (Failure UnsupportedType)
          applicationSpine = spineOf []
            where spineOf args (ApplyType f arg) = spineOf (arg : args) f
                  spineOf args t = (t, args)
  attribution
    TypeCheck{}
    (_, AST.TypeEquality{})
    (AG.Inherited env, AST.TypeEquality (AG.Synthesized lSyn) (AG.Synthesized rSyn))
    =
    (AG.Synthesized $ liftA2 combine lSyn rSyn,
     AST.TypeEquality (AG.Inherited $ forkFresh 'l' env) (AG.Inherited $ forkFresh 'r' env))
    where combine l r = ([TypeEquality l r], Constraints.unify l r)
  -- an implicit parameter, which the checker has no constraint for
  attribution
    TypeCheck{}
    (i, AST.ImplicitParameterConstraint sup name _)
    (AG.Inherited env, AST.ImplicitParameterConstraint _ _ _)
    =
    (AG.Synthesized $ placeError i $ Failure UnsupportedType,
     AST.ImplicitParameterConstraint sup name $ AG.Inherited env)
  attribution TypeCheck{} (_, AST.Constraints cons) (AG.Inherited env, AST.Constraints conSyns) =
    (AG.Synthesized
     $ traverse AG.syn conSyns <&> \consSyn-> (foldMap fst consSyn, foldMap snd consSyn),
     AST.Constraints $ (AG.Inherited . (`forkFresh` env)) <$> (ZipList ['a' ..] <* cons))
  attribution TypeCheck{} (_, AST.NoContext) _ =
    (AG.Synthesized $ Success ([], mempty), AST.NoContext)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.EquationRHS l ~ AST.EquationRHS l,
          Abstract.Pattern l ~ AST.Pattern l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.LambdaCasesAlternative l l) where
  attribution TypeCheck{}
    (input, AST.LambdaCasesAlternative sup args body)
    (AG.Inherited env, AST.LambdaCasesAlternative _ argSyns (AG.Synthesized bodySyn))
    =
    (AG.Synthesized $ combine <$> bodySyn <*> Success argsSyn <* argBindingsGuard,
     AST.LambdaCasesAlternative sup argEnvs (AG.Inherited bodyEnv))
    where
      argsSyn = AG.syn <$> argSyns
      combine (bodyType, bodyCon) = foldr collect ([], mempty, bodyType, bodyCon)
      collect (patName, bindings, patCon) (patNames, bindingses, bodyType, con) =
        (patName : patNames, bindings <> bindingses, bodyType, patCon <> con)
      argEnvs = AG.Inherited . (`forkFresh` env) <$> (ZipList ['a' ..] <* args)
      bodyEnv = forkFresh 'x'  $ extendWith argBindings env
      (conflicts, argBindings) = foldr addBindings mempty argsSyn
      addBindings (_, bindings, _) (conflicts, allBindings) =
        (Map.intersection bindings.valueBindings allBindings.valueBindings `Map.union` conflicts,
         bindings <> allBindings)
      argBindingsGuard =
        maybe (Success ()) (placeError input . Failure . DuplicatePatternVariables) $ nonEmpty (Map.keys conflicts)

instance (Abstract.Haskell l,
          Abstract.Name l ~ AST.Name l,
          Abstract.QualifiedName l ~ AST.QualifiedName l,
          Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
          Abstract.Type l ~ AST.Type l,
          Abstract.Context l ~ AST.Context l,
          Abstract.Expression l ~ AST.Expression l,
          Abstract.Pattern l ~ AST.Pattern l,
          Abstract.EquationRHS l ~ AST.EquationRHS l,
          Abstract.Declaration l ~ AST.Declaration l,
          ConstraintCollection con,
          Constraints.Language con ~ l) =>
         AG.At (TypeCheck l pos s con) (AST.CaseAlternative l l) where
  attribution t@TypeCheck{}
    (_, AST.CaseAlternative _ _ wheres)
    (AG.Inherited env, AST.CaseAlternative (AG.Synthesized lhsSyn) (AG.Synthesized rhsSyn) whereSyns)
    =
    (AG.Synthesized $ combineSyn lhsSyn <$> rhsSyn,
     AST.CaseAlternative (AG.Inherited lhsEnv) (AG.Inherited rhsEnv) whereEnvs)
    where combineSyn (lhsName, _lhsBindings, lhsCon) (rhsType, rhsCon) =
            (TypeVariable lhsName, rhsType, whereCon <> lhsCon <> rhsCon)
          lhsEnv = forkFresh 'x' env
          lhsBindings = (\(_, env, _)-> env) lhsSyn
          rhsEnv = forkFresh 'y' $ extendWith (lhsBindings <> whereBindings) env
          ((whereBindings, whereCon), whereEnvs) =
            whereAttribution t wheres (extendWith lhsBindings env) whereSyns

typeReferenceAttribution, valueReferenceAttribution
  :: (Abstract.Name l ~ AST.Name l,
      Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
      Abstract.Type l ~ AST.Type l,
      Abstract.Context l ~ AST.Context l,
      ConstraintCollection con,
      Constraints.Language con ~ l)
  => TypeEnv l pos con
  -> AST.QualifiedName l
  -> Validation (TypeError l con) (Ty l, con)
referenceAttribution :: (Abstract.Name l ~ AST.Name l,
                         Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
                         Abstract.Type l ~ AST.Type l,
                         Abstract.Context l ~ AST.Context l,
                         ConstraintCollection con,
                         Constraints.Language con ~ l)
                     => Bool
                     -> TypeEnv l pos con
                     -> AST.QualifiedName l
                     -> Validation (TypeError l con) (Ty l, con)
typeReferenceAttribution = referenceAttribution False
valueReferenceAttribution = referenceAttribution True
referenceAttribution isValue env name
  | isValue =
    case Map.lookup name env.bindings.valueBindings of
      Just t -> Success $ concrete t
      Nothing -> Failure $ UnknownValue name
  | otherwise =
    case Map.lookup name env.bindings.typeBindings of
      Just t -> Success $ concrete t
      Nothing -> Failure $ UnknownTypeVariable name
    -- Outside In §3.5.1, Figure 6, VarCon rule, [a ↦ α]τ1 and [a ↦ α]Q1
    where concrete (ForallType vars (ConstrainedType context body)) =
            foldr replace (body, Constraints.fromContext context) vars
          concrete t@(ConstrainedType context body) =
            foldr replaceVariable (body, Constraints.fromContext context) (List.nub $ freeVariableList t)
          concrete t = (t, mempty)
          replace (TyVarBinding _ name _) = replaceVariable name
          replaceVariable name typeCon = replaceFresh Constraints.replaceVar env name typeCon

placeError :: (pos, s, pos) -> Validation (TypeError l con) a -> Validation (TypeErrors l pos con) a
placeError (pos, _, _) (Failure err) = Failure $ (pos, err) :| []
placeError _ (Success a) = Success a

-- | Feeds the result of a successful validation on, leaving a failure as it is. Unlike '<*>' this cannot
-- accumulate the errors of both sides, but it lets the latter depend on the result of the former.
bindValidation :: Validation e a -> (a -> Validation e b) -> Validation e b
bindValidation (Failure err) _ = Failure err
bindValidation (Success a) f = f a

firstError :: Validation (TypeErrors l pos con) a -> Validation (TypeError l con) a
firstError (Failure ((_, err) :| _)) = Failure err
firstError (Success a) = Success a

extendWith :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l, Abstract.QualifiedName l ~ AST.QualifiedName l)
           => LocalTypeMap l pos con -> TypeEnv l pos con -> TypeEnv l pos con
extendWith LocalTypeMap{typeBindings= types, valueBindings= values} env@TypeEnv{bindings = TypeMap{typeBindings, valueBindings, errors}} =
  env{bindings = TypeMap{typeBindings = Map.mapKeysMonotonic Abstract.unqualifiedName types <> typeBindings,
                         valueBindings = Map.mapKeysMonotonic Abstract.unqualifiedName values <> valueBindings,
                         errors}}

-- Outside In §3.1, Figure 1, top-level axiom schemes Q
-- | The constraints that hold everywhere rather than being wanted or given by a particular expression: the
-- instances in scope and the superclasses
globalConstraints :: (ConstraintCollection con, Constraints.Language con ~ l) => TypeEnv l pos con -> con
globalConstraints env = Constraints.fromInstances env.instances <> Constraints.fromSuperclasses env.superclasses

-- | The items of a tuple type, which the syntax keeps in a zipping wrapper
nonEmptyItems :: ZipNonEmpty a -> NonEmpty a
nonEmptyItems (ZipNonEmpty items) = items

-- | The character that prefixes the name of a type variable belonging to no child node, so that the name cannot
-- clash with the name of a variable generated for a child
internalPrefix :: Char
internalPrefix = '#'

sameNonEmptyShape :: NonEmpty a -> NonEmpty b -> NonEmpty b
sameNonEmptyShape (_ :| xs) (y :| ys) = y :| Binder.sameShape xs ys

-- | Extracts the type of the result of a record expression from the type of its head. The head of a record update is
-- the record itself, the head of a record construction is the constructor. The latter's arrows must be stripped down
-- to the type it constructs.
recordResultType :: (Abstract.Type l ~ AST.Type l)
                 => Ty l -> Ty l
recordResultType (FunctionType _ (result)) = recordResultType result
recordResultType t = t

-- | The name and the fields of the given record type, if it is a record type the environment knows.
recordTypeFields :: (Abstract.Name l ~ AST.Name l, Abstract.QualifiedName l ~ AST.QualifiedName l)
                 => TypeEnv l pos con
                 -> Ty l
                 -> Maybe (AST.QualifiedName l, [(AST.Name l, Ty l)])
recordTypeFields env = resolve
  where resolve (RecordType name fields) = Just (name, fields)
        -- a record type may be parameterized, but its arguments say nothing about which fields it has
        resolve (ApplyType t _) = resolve t
        resolve (ConstructorType name) = case Map.lookup name env.bindings.typeBindings of
          Just (RecordType recordName fields) -> Just (recordName, fields)
          _ -> Nothing
        resolve _ = Nothing

-- | Constrains the type bound to one of a record's fields. If the record type is known, the field must be one of
-- its own and the value must have the type the field is declared to hold. If it's not, the field is treated as
-- any other function in scope: a field of a record of type @r@ holding a value of type @v@ is selected by a
-- function of type @r -> v@. Such a function need not be a field of the record at all, which is the one case this
-- fallback gets wrong.
recordFieldConstraint :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l,
                          Abstract.QualifiedName l ~ AST.QualifiedName l, Abstract.Type l ~ AST.Type l,
                          Abstract.Context l ~ AST.Context l, Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
                          ConstraintCollection con, Constraints.Language con ~ l)
                      => TypeEnv l pos con
                      -> Ty l
                      -> AST.QualifiedName l
                      -> Ty l
                      -> Validation (TypeError l con) con
-- Haskell 2010 §3.15.1
recordFieldConstraint env recordType fieldName valueType = case recordTypeFields env recordType of
  Just (recordName, fields)
    | Just fieldType <- List.lookup (Binder.baseName fieldName) fields
    -> Success (Constraints.unify fieldType valueType)
    | otherwise -> Failure (NotARecordField recordName fieldName)
  Nothing ->
    valueReferenceAttribution env fieldName <&> \(selectorType, selectorCon)->
      selectorCon <> Constraints.unify selectorType (FunctionType (recordType) (valueType))

-- | Constrains the record type against every field bound in a record expression, and collects what the bound
-- values themselves constrain.
recordFieldsConstraint :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l,
                           Abstract.QualifiedName l ~ AST.QualifiedName l, Abstract.Type l ~ AST.Type l,
                           Abstract.Context l ~ AST.Context l, Abstract.TypeVarBinding l ~ AST.TypeVarBinding l,
                           Foldable f, ConstraintCollection con, Constraints.Language con ~ l,
                           SynAtts l pos s con (AST.FieldBinding l l)
                           ~ Validation (TypeErrors l pos con)
                                        (AST.QualifiedName l, Ty l, con))
                       => TypeEnv l pos con
                       -> (pos, lexemes, pos)
                       -> Ty l
                       -> f (AG.Synthesized (TypeCheck l pos s con) (AST.FieldBinding l l sem sem))
                       -> Validation (TypeErrors l pos con) con
recordFieldsConstraint env input recordType fieldSyns = fieldsCon
  where Ap fieldsCon = foldMap (Ap . constrainField . AG.syn) fieldSyns
        constrainField (Failure err) = Failure err
        constrainField (Success (fieldName, valueType, valueCon)) =
          (valueCon <>) <$> placeError input (recordFieldConstraint env recordType fieldName valueType)

-- | The environments for checking the given statements: the first is the original environment, the last is the full
-- environment, the second one includes only the first statement's bindings, etc.
statementAttribution :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l,
                          Abstract.QualifiedName l ~ AST.QualifiedName l, Foldable f)
                      => TypeEnv l pos con
                      -> f a
                      -> f (AG.Synthesized (TypeCheck l pos s con) (AST.Statement l l sem sem))
                      -> NonEmpty (TypeEnv l pos con)
statementAttribution env statements statementSyns =
  sameNonEmptyShape (undefined :| toList statements) scopes
  where scopes = NonEmpty.scanl bindStatement env statementSyns
        bindStatement scope (AG.Synthesized (Success (bindings, _))) = extendWith bindings scope
        bindStatement scope _ = scope

-- | The type synthesized by a @do@ expression of any flavour, and the attributes its body inherits: every statement
-- is in the same monad, and so is the expression as a whole.
doAttribution :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l,
                  Abstract.QualifiedName l ~ AST.QualifiedName l, Abstract.Type l ~ AST.Type l,
                  Abstract.Context l ~ AST.Context l,
                  ConstraintCollection con, Constraints.Language con ~ l)
              => Map Extension Bool
              -> TypeEnv l pos con
              -> Validation (TypeErrors l pos con) (Ty l, con)
              -> (Validation (TypeErrors l pos con) (Ty l, con),
                  (StatementConstraintBuilder l pos con, TypeEnv l pos con))
-- Haskell 2010 §3.14, hence Monad
doAttribution extensions env bodySyn = (constrainBodyType <$> bodySyn, (statementCon, env))
  where constrainBodyType (ty, con) =
          (ty,
           con <> Constraints.unify ty (ApplyType mt resultType)
           <> Constraints.fromContext [ClassConstraint (preludeName extensions "Monad") mt])
        -- A statement's type is the monad applied to what its pattern binds, or to a type of no further interest.
        -- The latter still has to be a type variable rather than a wildcard, because a wildcard unified with the
        -- type of the statement would swallow it.
        statementCon statementEnv mlt rt =
          Constraints.unify rt $ ApplyType mt
          $ fromMaybe (TypeVariable $ freshTV $ forkFresh internalPrefix statementEnv) mlt
        resultType = TypeVariable $ freshTV (forkFresh internalPrefix env)
        mt = TypeVariable $ freshTV (forkFresh 'm' env)

-- | The name of the type variable standing for the type a pattern matches
patternTypeName :: (AST.Name l, LocalTypeMap l pos con, con) -> AST.Name l
patternTypeName (tv, _, _) = tv

-- | The names a pattern binds, with their types
patternBindings' :: (AST.Name l, LocalTypeMap l pos con, con) -> LocalTypeMap l pos con
patternBindings' (_, bindings, _) = bindings

-- | The constraints a pattern collects
patternConstraints :: (AST.Name l, LocalTypeMap l pos con, con) -> con
patternConstraints (_, _, con) = con

-- | Everything the given sub-patterns bind, together with the kind of the type variable of the pattern itself
patternBindings :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l, Abstract.Type l ~ AST.Type l,
                    Foldable f, Monoid con)
                => AST.Name l
                -> f (AG.Synthesized (TypeCheck l pos s con) (AST.Pattern l l sem sem))
                -> LocalTypeMap l pos con
patternBindings tv subPatterns =
  setLocalTypes (Map.singleton tv GroundKind) mempty <> foldMap (patternBindings' . AG.syn) subPatterns

-- | Constrains the type variable of a constructor pattern: the constructor applied to the types of the argument
-- patterns has to be the type the whole pattern matches.
constructed :: (Abstract.Haskell l, Abstract.Name l ~ AST.Name l, Abstract.Type l ~ AST.Type l,
                Foldable f, ConstraintCollection con, Constraints.Language con ~ l,
                Constraints.Position con ~ pos)
            => AST.Name l
            -> Validation (TypeErrors l pos con) (Ty l, con)
            -> f (AG.Synthesized (TypeCheck l pos s con) (AST.Pattern l l sem sem))
            -> con
constructed tv constructorSyn argSyns = case constructorSyn of
  Failure err -> Constraints.assignError tv err
  Success (constructorType, constructorCon) -> constructorCon <> Constraints.unify constructorType applied
  where applied = foldr abstract (TypeVariable tv) argSyns
        abstract arg result =
          FunctionType (TypeVariable $ patternTypeName $ AG.syn arg) (result)

-- | Renames every free occurrence of the given type variable.
replaceTypeVar :: (Abstract.Name l ~ AST.Name l, Abstract.Type l ~ AST.Type l,
                   Abstract.TypeVarBinding l ~ AST.TypeVarBinding l)
               => AST.Name l -> AST.Name l -> Ty l -> Ty l
replaceTypeVar old new = substituteTypeVariables (Map.singleton old $ TypeVariable new)

-- | Workaround for GHC-99339
setLocalValues, setLocalTypes
  :: Map (AST.Name l) (Ty l) -> LocalTypeMap l pos con -> LocalTypeMap l pos con
setLocalValues values bindings = bindings{valueBindings = values}
setLocalTypes types bindings = bindings{typeBindings = types}

preludeType :: Abstract.Haskell l => Map Extension Bool -> Text -> Ty l
preludeType extensions = ConstructorType . preludeName extensions

preludeName :: Abstract.Haskell l => Map Extension Bool -> Text -> Abstract.QualifiedName l
preludeName extensions =
  (if Map.findWithDefault False Extensions.RebindableSyntax extensions then Abstract.unqualifiedName
   else Abstract.qualifiedName (Just Abstract.preludeName))
  . Abstract.name

constraintKind, typeKind :: Abstract.Haskell l => Ty l
constraintKind = kind "Constraint"
typeKind = kind "Type"

kind :: Abstract.Haskell l => Text -> Ty l
kind = ConstructorType . kindName

kindName :: Abstract.Haskell l => Text -> Abstract.QualifiedName l
kindName =
  Abstract.qualifiedName (Just $ Abstract.moduleName $ Abstract.name "Data" :| [Abstract.name "Kind"]) . Abstract.name

replaceFresh :: (Abstract.Name l ~ AST.Name l, Abstract.Type l ~ AST.Type l,
                 Abstract.TypeVarBinding l ~ AST.TypeVarBinding l)
             => (AST.Name l -> AST.Name l -> con -> con)
             -> TypeEnv l pos con
             -> AST.Name l
             -> (Ty l, con)
             -> (Ty l, con)
replaceFresh replaceConVar TypeEnv{freshVarPrefix} name@(AST.Name n) (t, con) =
  (replaceTypeVar name name' t, replaceConVar name name' con)
  where name' = AST.Name (Text.pack freshVarPrefix <> "_" <> n)

forkFresh :: Char -> TypeEnv l pos con -> TypeEnv l pos con
forkFresh c env@TypeEnv{freshVarPrefix} = env{freshVarPrefix= c:freshVarPrefix}

freshTV :: Abstract.Haskell l => TypeEnv l pos con -> Abstract.Name l
freshTV TypeEnv{freshVarPrefix} = Abstract.name (Text.pack freshVarPrefix)

forA2 :: Applicative f  => f a -> f b -> (a -> b -> c) -> f c
forA2 a b f = liftA2 f a b
