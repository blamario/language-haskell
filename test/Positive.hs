{-# LANGUAGE LambdaCase, NamedFieldPuns, ScopedTypeVariables #-}

-- | Tests of the modules under @test/@, every one of which is valid Haskell, at least to GHC.
--
-- Every module is run up a ladder of checks. It must
--
-- 1. @parse@ unambiguously, and reserialize to source that reserializes the same,
-- 2. pretty-print to source that parses back into the same pretty-printed module,
-- 3. @bind@ every name it uses, and
-- 4. @typecheck@.
--
-- Not every module is meant to climb the whole ladder: many are missing the modules they import, or use
-- features the binder or the type checker don't support yet. A @levels@ file in a directory says how far up the
-- ladder each module in the directory is expected to get:
--
-- > -- a comment
-- > default: bind
-- > typecheck: Foo.hs Bar.hs
-- > parse: Baz.hs
-- > broken typecheck: Quux.hs
-- > lossy pretty-print: Lossy.hs
--
-- * The @default@ applies to the modules the file doesn't name, and is inherited by the subdirectories that have no
--   @levels@ file with a @default@ of their own. At the root the default is @parse@.
-- * A module or a subdirectory named under a level is expected to reach that level. A subdirectory takes it as its
--   default.
-- * Under @broken@ /level/, a module is expected to reach the level below and to fail at /level/. The failure is
--   checked: the test fails once the module starts reaching /level/, as a signal to promote it.
-- * Under @lossy pretty-print@, a module is expected to fail the check 2, and that failure is likewise checked. The
--   mark is orthogonal to the levels: the module still goes on to @bind@ and @typecheck@ if they're expected.

module Main where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (unless)
import Data.Bifunctor (first)
import Data.Char (isSpace)
import Data.Foldable (for_, toList)
import Data.Functor.Compose (getCompose)
import Data.List (isPrefixOf, sort)
import qualified Data.List as List
import Data.Map (Map)
import qualified Data.Map as Map
import Data.Maybe (fromMaybe)
import Data.Monoid.Instances.PrefixMemory (content)
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text, pack, unpack)
import Data.Text.IO (readFile)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath.Posix (combine)
import Test.Tasty (TestTree, defaultMain, testGroup)
import Test.Tasty.HUnit (Assertion, assertFailure, testCase)
import Text.Grampa (failureDescription)

import qualified Transformation.Full as Full
import qualified Transformation.Rank2 as Rank2

import qualified Language.Haskell as Haskell
import Language.Haskell (Bound, Placed)
import qualified Language.Haskell.Binder as Binder
import qualified Language.Haskell.Extensions as Extensions
import qualified Language.Haskell.Extensions.AST as AST
import Language.Haskell.Extensions.AST (Language)
import qualified Language.Haskell.Reserializer as Reserializer
import qualified Language.Haskell.Template as Template
import qualified Language.Haskell.TypeSystem as TypeSystem

import Prelude hiding (readFile)

main :: IO ()
main = do
   predefinedModuleBindings <- Haskell.predefinedModuleBindings
   preludeBindings <- Haskell.preludeBindings
   exampleTree predefinedModuleBindings predefinedModuleBindings preludeBindings (Expected (Good False) Parse) False
               "" "test/"
     >>= defaultMain . testGroup "positive"

-- * Expectations

-- | The rungs of the ladder every module is run up, in order. The pretty-print check comes between 'Parse' and
-- 'Bind', but it is governed by the separate @lossy pretty-print@ mark instead.
data Level = Parse | Bind | TypeCheck
   deriving (Eq, Ord, Enum, Bounded, Show)

data Outcome
   = Good{stuck :: Bool}  -- ^ should succeed, may get stuck at higher levels
   | Bad                  -- ^ should fail
   | Ugly                 -- ^ should succeed but fails temporarily
   deriving (Eq, Show)

-- | How far up the ladder a module is expected to get: up to and including the 'level', unless the module is
-- 'broken' there, in which case it is expected to fail at the 'level'.
data Expected = Expected{
   outcome :: Outcome,
   level :: Level}
   deriving (Eq, Show)

-- | The contents of a @levels@ file
data Manifest = Manifest{
   defaultExpected :: Maybe Expected,
   named :: Map FilePath Expected,
   lossyPrettyPrint :: Set FilePath}

manifestName :: FilePath
manifestName = "levels"

levelName :: Level -> String
levelName Parse = "parse"
levelName Bind = "bind"
levelName TypeCheck = "typecheck"

readManifest :: FilePath -> IO Manifest
readManifest dir = do
   let path = combine dir manifestName
   exists <- doesFileExist path
   if exists
      then either (error . ((path <> ", ") <>)) id . parseManifest . unpack <$> readFile path
      else pure emptyManifest

emptyManifest :: Manifest
emptyManifest = Manifest Nothing mempty mempty

parseManifest :: String -> Either String Manifest
parseManifest = foldl addLine (Right emptyManifest) . zip [1 :: Int ..] . lines
   where addLine previous (n, line) = previous >>= \m-> first (("line " <> show n <> ": ") <>) $
            case break (== ':') (stripComment line) of
               (key, ':' : value) -> addEntry (words key) (words value) m
               (key, _) | all isSpace key -> Right m
                        | otherwise -> Left "missing colon"
         addEntry ["default"] value m = case (expectation value, defaultExpected m) of
            (Just e, Nothing) -> Right m{defaultExpected = Just e}
            (Just _, Just _) -> Left "duplicate default"
            (Nothing, _) -> Left ("unknown level " <> unwords value)
         addEntry ["lossy", "pretty-print"] files m = case filter (`Set.member` lossyPrettyPrint m) files of
            [] -> Right m{lossyPrettyPrint = Set.fromList files <> lossyPrettyPrint m}
            duplicates -> Left ("already marked lossy: " <> unwords duplicates)
         addEntry key files m = case (expectation key, filter (`Map.member` named m) files) of
            (Just e, []) -> Right m{named = Map.fromList ((\f-> (f, e)) <$> files) <> named m}
            (Just _, duplicates) -> Left ("already named: " <> unwords duplicates)
            (Nothing, _) -> Left ("unknown level " <> unwords key)
         expectation ["broken", l] = Expected Ugly <$> lookupLevel l
         expectation ["fails", l] = Expected Bad <$> lookupLevel l
         expectation ["stuck", "after", l] = Expected (Good True) <$> lookupLevel l
         expectation [l] = Expected (Good False) <$> lookupLevel l
         expectation _ = Nothing
         lookupLevel l = List.find ((l ==) . levelName) [minBound .. maxBound]
         stripComment line = maybe line (`take` line) (List.findIndex ("--" `isPrefixOf`) $ List.tails line)

-- * The test tree

exampleTree :: Binder.ModuleEnvironment Language
            -> Binder.ModuleEnvironment Language
            -> Binder.Environment Language
            -> Expected -> Bool
            -> FilePath -> FilePath -> IO [TestTree]
exampleTree globalModuleBindings moduleBindings preludeBindings expected lossy ancestry path =
   do let fullPath = combine ancestry path
      isDir <- doesDirectoryExist fullPath
      if isDir
         then do modules <- (<> globalModuleBindings)
                              <$> Haskell.directoryModuleBindings preludeBindings globalModuleBindings fullPath
                 manifest <- readManifest fullPath
                 contents <- sort . filter (/= manifestName) <$> listDirectory fullPath
                 let unknown = filter (`notElem` contents)
                                      (Map.keys (named manifest) <> Set.toList (lossyPrettyPrint manifest))
                     dirDefault = fromMaybe expected (defaultExpected manifest)
                     subtree f = exampleTree globalModuleBindings modules preludeBindings
                                             (Map.findWithDefault dirDefault f $ named manifest)
                                             (Set.member f $ lossyPrettyPrint manifest)
                                             fullPath f
                 unless (null unknown) $
                    error (combine fullPath manifestName <> " names missing files: " <> unwords unknown)
                 results <- mapM subtree contents
                 pure [testGroup path $ concat results]
         else pure [testCase path $ readFile fullPath >>= climb moduleBindings preludeBindings expected lossy]

-- * The checks

type Module = Bound (AST.Module Language Language Bound Bound)

-- | Runs the given module source up the ladder as far as it's 'Expected' to get
climb :: Binder.ModuleEnvironment Language -> Binder.Environment Language -> Expected -> Bool -> Text -> Assertion
climb moduleBindings preludeBindings Expected{level, outcome} lossy source = do
   parsed <- step Parse (parseCheck source)
   for_ parsed $ \(tree, reparsed)-> do
      prettyPrinted <- attempt (prettyPrintCheck tree reparsed)
      case (lossy, prettyPrinted) of
         (False, Left err) -> assertFailure ("pretty-print: " <> err)
         (True, Right ()) -> assertFailure "pretty-print now round-trips; remove the lossy pretty-print mark"
         _ -> pure ()
      bound <- step Bind (bindCheck tree)
      for_ bound $ \()-> step TypeCheck (typeCheck tree)
   where step :: Level -> Either String a -> IO (Maybe a)
         step l check
            | l > level = pure Nothing
            | l < level = attempt check >>= \case
               Left err -> assertFailure (levelName l <> ": " <> err)
               Right a -> pure (Just a)
            | otherwise = attempt check >>= case outcome of
               Good{} -> \case
                  Left err -> assertFailure (levelName l <> ": " <> err)
                  Right a -> pure (Just a)
               Bad -> \case
                  Left _ -> pure Nothing
                  Right _ -> assertFailure (levelName l <> " succeeds and shouldn't have")
               Ugly -> \case
                  Left _ -> pure Nothing
                  Right _ -> assertFailure (levelName l <> " now succeeds; remove the broken mark")
         parse src = case Haskell.parseModule extensions moduleBindings preludeBindings False src of
            Right [tree] -> Right tree
            Right trees -> Left (show (length trees) <> " ambiguous parses")
            Left err -> Left (unpack $ failureDescription src (content <$> err) contextLines)
         -- The reserialized module parses and reserializes the same. Returns the original parse and the reparse.
         parseCheck :: Text -> Either String (Module, Module)
         parseCheck src = do
            tree <- parse src
            let original = reserialize tree
            reparsed <- first ("the reserialized module fails to parse: " <>) (parse original)
            compareTexts "original=original" original (reserialize reparsed)
            pure (tree, reparsed)
         prettyPrintCheck :: Module -> Module -> Either String ()
         prettyPrintCheck tree reparsed = do
            let pretty = prettyPrint tree
            prettyParsed <- first ("the pretty-printed module fails to parse: " <>) (parse pretty)
            compareTexts "pretty=pretty" pretty (prettyPrint reparsed)
            compareTexts "pretty=pretty'" pretty (prettyPrint prettyParsed)
            compareTexts "original=pretty" (reserialize prettyParsed) (prettyPrint prettyParsed)
         bindCheck :: Module -> Either String ()
         bindCheck tree
            | unbound == mempty = Right ()
            | otherwise = Left (show unbound)
            where unbound = Binder.unboundNames tree
         typeCheck :: Module -> Either String ()
         typeCheck tree =
            case fst (TypeSystem.checkModule extensions moduleBindings preludeBindings mempty mempty mempty mempty
                                             $ unbind tree) of
               Left errors -> Left (unlines $ show <$> take errorLimit (toList errors))
               Right _ -> Right ()
         reserialize = Reserializer.reserializeNested
         prettyPrint = pack . Template.pprint

-- | Evaluates the result of a check, catching any exception it throws
attempt :: Either String a -> IO (Either String a)
attempt check = either (\(e :: SomeException)-> Left (show e)) id <$> try (evaluate check >>= forceMessage)
   where forceMessage (Left err) = Left err <$ evaluate (length err)
         forceMessage right = pure right

compareTexts :: String -> Text -> Text -> Either String ()
compareTexts description expected actual
   | expected == actual = Right ()
   | otherwise = Left (description <> "\nexpected:\n" <> unpack expected <> "\nbut got:\n" <> unpack actual)

unbind :: Module -> Placed (AST.Module Language Language Placed Placed)
unbind = (Full.Outward (Rank2.Map $ snd . getCompose) Full.<$>)

extensions :: Map Extensions.Extension Bool
extensions = Map.fromSet (const True) Extensions.includedByDefault

contextLines, errorLimit :: Int
contextLines = 4
errorLimit = 5
