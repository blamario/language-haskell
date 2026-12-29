{-# LANGUAGE LambdaCase, NamedFieldPuns, OverloadedStrings, ScopedTypeVariables, TupleSections #-}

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
-- * Under @broken@ /level/, a module is expected to reach the level below and to temporarily fail at /level/. The
--   failure is checked: the test fails once the module starts reaching /level/, as a signal to promote it.
-- * Under @fails@ /level/, a module is expected to reach the level below and to fail at /level/ because it's invalid
--   there, as an ill-typed module fails to @typecheck@. The failure is checked, and if the module passes the
--   /level/, the check is at fault.
-- * Under @stuck after@ /level/, a module is expected to reach the level and gets stuck at the next one: the next
--   check loops forever or runs out of memory. Neither the tests nor the survey run the module any further, so
--   unlike under @broken@ the failure is not checked, and the level can be raised only manually.
-- * Under @lossy pretty-print@, a module is expected to fail the check 2, and that failure is likewise checked. The
--   mark is orthogonal to the levels: the module still goes on to @bind@ and @typecheck@ if they're expected.
-- * The same key may appear on several lines.
--
-- Run with the arguments @--survey [/directory/]@, the driver runs no tests. Instead
-- it runs every module under the given directory, by default @test/@, as far up the ladder as it gets, and revises
-- the @levels@ files accordingly:
--
-- * a module that still behaves as its mark says keeps the mark, @broken@, @fails@, @stuck after@ or plain;
-- * a @broken@ module that now gets further is raised, unless it reached the top;
-- * a module that passes the level it @fails@ keeps the mark, the check being at fault;
-- * a module @stuck after@ a level is not run past it, and keeps the mark unless it fails to reach the level;
-- * a module that fails a level it was expected to pass is marked @broken@ at that level;
-- * the @lossy pretty-print@ marks are set to the modules whose pretty-printing is observed to be lossy.
--
-- A @levels@ file whose meaning doesn't change is left alone. A rewritten one keeps its full-line comments at the
-- top, and loses its trailing comments.

module Main where

import Control.Exception (SomeException, evaluate, try)
import Control.Monad (filterM, unless)
import Data.Bifunctor (first)
import Data.Char (isSpace)
import Data.Either (isRight)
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
import Data.Text.IO (readFile, writeFile)
import Data.Traversable (for)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory, removeFile)
import System.Environment (getArgs)
import System.Exit (die)
import System.FilePath.Posix (combine, splitDirectories)
import System.IO (hPutStrLn, stderr)
import System.Timeout (timeout)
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
import qualified Language.Haskell.TypeSystem.Prelude as PreludeTypes

import Prelude hiding (readFile, writeFile)

main :: IO ()
main = do
   args <- getArgs
   predefinedModuleBindings <- Haskell.predefinedModuleBindings
   preludeBindings <- Haskell.preludeBindings
   case args of
      ["--survey"] -> survey predefinedModuleBindings preludeBindings rootDirectory
      ["--survey", dir] -> survey predefinedModuleBindings preludeBindings dir
      "--survey" : _ -> die "Usage: positive --survey [directory]"
      _ -> exampleTree predefinedModuleBindings preludeBindings rootExpected False "" rootDirectory
           >>= defaultMain . testGroup "positive"

rootDirectory :: FilePath
rootDirectory = "test/"

rootExpected :: Expected
rootExpected = Expected (Good False) Parse

-- * Expectations

-- | The rungs of the ladder every module is run up, in order. The pretty-print check comes between 'Parse' and
-- 'Bind', but it is governed by the separate @lossy pretty-print@ mark instead.
data Level = Parse | Bind | TypeCheck
   deriving (Eq, Ord, Enum, Bounded, Show)

data Outcome
   = Good{stuck :: Bool}  -- ^ should succeed, may get stuck at higher levels
   | Bad                  -- ^ should fail
   | Ugly                 -- ^ should succeed but fails temporarily
   deriving (Eq, Ord, Show)

-- | How far up the ladder a module is expected to get: all the levels below the 'level' are expected to succeed,
-- and the 'level' itself to have the 'outcome'.
data Expected = Expected{
   outcome :: Outcome,
   level :: Level}
   deriving (Eq, Ord, Show)

-- | The highest level a module is expected to pass, 'Nothing' if it's expected to fail even to parse
passLevel :: Expected -> Maybe Level
passLevel (Expected Good{} l) = Just l
passLevel (Expected _ Parse) = Nothing
passLevel (Expected _ l) = Just (pred l)

-- | The contents of a @levels@ file
data Manifest = Manifest{
   defaultExpected :: Maybe Expected,
   named :: Map FilePath Expected,
   lossyPrettyPrint :: Set FilePath}
   deriving Eq

manifestName :: FilePath
manifestName = "levels"

levelName :: Level -> String
levelName Parse = "parse"
levelName Bind = "bind"
levelName TypeCheck = "typecheck"

expectedName :: Expected -> String
expectedName (Expected (Good False) l) = levelName l
expectedName (Expected (Good True) l) = "stuck after " <> levelName l
expectedName (Expected Bad l) = "fails " <> levelName l
expectedName (Expected Ugly l) = "broken " <> levelName l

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
            (Just e, []) -> Right m{named = Map.fromList ((, e) <$> files) <> named m}
            (Just _, duplicates) -> Left ("already named: " <> unwords duplicates)
            (Nothing, _) -> Left ("unknown level " <> unwords key)
         expectation ["broken", l] = Expected Ugly <$> lookupLevel l
         expectation ["fails", l] = Expected Bad <$> lookupLevel l
         expectation ["stuck", "after", l] = Expected (Good True) <$> lookupLevel l
         expectation [l] = Expected (Good False) <$> lookupLevel l
         expectation _ = Nothing
         lookupLevel l = List.find ((l ==) . levelName) [minBound .. maxBound]
         stripComment line = maybe line (`take` line) (List.findIndex ("--" `isPrefixOf`) $ List.tails line)

-- | Renders the manifest after the given full-line comments, repeating a key to keep the lines short
renderManifest :: [String] -> Manifest -> String
renderManifest comments m =
   unlines (comments
            <> [ "default: " <> expectedName e | Just e <- [defaultExpected m] ]
            <> concat [ entry (expectedName e) files | ((_, e), files) <- Map.toList grouped ]
            <> entry "lossy pretty-print" (Set.toList $ lossyPrettyPrint m))
   where grouped = Map.fromListWith (flip (<>)) [ ((order e, e), [f]) | (f, e) <- Map.toList (named m) ]
         -- the plain and stuck levels in ladder order, then the broken ones, then the failing ones
         order :: Expected -> (Int, Level, Bool)
         order (Expected Good{stuck} l) = (0, l, stuck)
         order (Expected Ugly l) = (1, l, False)
         order (Expected Bad l) = (2, l, False)
         entry key = map ((key <> ":") <>) . wrap (lineWidth - length key - 1)
         wrap _ [] = []
         wrap width (f : fs) = let (line, rest) = fill (" " <> f) fs in line : wrap width rest
            where fill line (g : gs) | length line + length g + 1 <= width = fill (line <> " " <> g) gs
                  fill line gs = (line, gs)

-- | The comment lines of a @levels@ file, preserved when the survey rewrites it
manifestComments :: String -> [String]
manifestComments = filter (("--" `isPrefixOf`) . dropWhile isSpace) . lines

lineWidth :: Int
lineWidth = 120

-- * The test tree

exampleTree :: Binder.ModuleEnvironment Language
            -> Binder.Environment Language
            -> Expected -> Bool
            -> FilePath -> FilePath -> IO [TestTree]
exampleTree globalModuleBindings preludeBindings expected lossy ancestry path =
   do let fullPath = combine ancestry path
      isDir <- doesDirectoryExist fullPath
      if isDir
         then do moduleChecks <- directoryChecks globalModuleBindings preludeBindings fullPath
                 manifest <- readManifest fullPath
                 contents <- sort . filter (/= manifestName) <$> listDirectory fullPath
                 let unknown = filter (`notElem` contents)
                                      (Map.keys (named manifest) <> Set.toList (lossyPrettyPrint manifest))
                     dirDefault = fromMaybe expected (defaultExpected manifest)
                     expectedOf f = Map.findWithDefault dirDefault f (named manifest)
                     lossyOf f = Set.member f (lossyPrettyPrint manifest)
                     subtree f = do
                        isSubdir <- doesDirectoryExist (combine fullPath f)
                        if isSubdir
                           then exampleTree globalModuleBindings preludeBindings (expectedOf f) False fullPath f
                           else pure [testCase f $
                                      readFile (combine fullPath f) >>= climb moduleChecks (expectedOf f) (lossyOf f)]
                 unless (null unknown) $
                    error (combine fullPath manifestName <> " names missing files: " <> unwords unknown)
                 results <- mapM subtree contents
                 pure [testGroup path $ concat results]
         else pure [testCase path $
                    readFile fullPath >>= climb (checks globalModuleBindings preludeBindings) expected lossy]

-- | Runs the given module source up the ladder as far as it's 'Expected' to get
climb :: Checks -> Expected -> Bool -> Text -> Assertion
climb Checks{parseCheck, prettyPrintCheck, bindCheck, typeCheck} Expected{level, outcome} lossy source = do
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

-- * The survey

-- | How far up the ladder a module got
data Progress = Progress{reached :: Maybe Level,    -- ^ the highest level passed, 'Nothing' if parsing failed
                         prettyPrints :: Bool}      -- ^ whether the pretty-print check passed, if it was run

-- | The tally of a surveyed directory tree
data Tally = Tally{levelCounts :: Map (Maybe Level) Int,
                   lossyCount :: Int,
                   revisedCount :: Int,
                   wronglyPassing :: [FilePath],  -- ^ the modules that pass the level they should fail
                   manifestChanges :: [String]}

instance Semigroup Tally where
   Tally a b c d e <> Tally a' b' c' d' e' =
      Tally (Map.unionWith (+) a a') (b + b') (c + c') (d <> d') (e <> e')

instance Monoid Tally where
   mempty = Tally mempty 0 0 [] []

-- | Surveys the given directory, which must be under the 'rootDirectory', and prints the tally
survey :: Binder.ModuleEnvironment Language -> Binder.Environment Language -> FilePath -> IO ()
survey globalModuleBindings preludeBindings dir = do
   isDir <- doesDirectoryExist dir
   unless isDir (die (dir <> " is not a directory"))
   let rootParts = splitDirectories rootDirectory
       dirParts = splitDirectories dir
   unless (rootParts `isPrefixOf` dirParts) (die (dir <> " is not under " <> rootDirectory))
   inherited <- inheritedExpected rootDirectory rootExpected (drop (length rootParts) dirParts)
   Tally{levelCounts, lossyCount, revisedCount, wronglyPassing, manifestChanges}
      <- surveyDirectory globalModuleBindings preludeBindings inherited inherited dir
   let count l = Map.findWithDefault 0 l levelCounts
   putStr $ unlines $
      manifestChanges
      <> ["",
          "modules that type-check:               " <> show (count $ Just TypeCheck),
          "modules that bind, but no more:        " <> show (count $ Just Bind),
          "modules that parse, but no more:       " <> show (count $ Just Parse),
          "modules that fail to parse:            " <> show (count Nothing),
          "modules that pretty-print lossily:     " <> show lossyCount,
          "modules whose expectation was revised: " <> show revisedCount]
      <> if null wronglyPassing then []
         else "" : "modules that pass the level they should fail:" : map ("  " <>) wronglyPassing

-- | The expectation the directory at the given path inherits, the path being relative to the given ancestor
inheritedExpected :: FilePath -> Expected -> [FilePath] -> IO Expected
inheritedExpected _ expected [] = pure expected
inheritedExpected ancestor expected (child : descendants) = do
   manifest <- readManifest ancestor
   let dirDefault = fromMaybe expected (defaultExpected manifest)
   inheritedExpected (combine ancestor child) (Map.findWithDefault dirDefault child $ named manifest) descendants

-- | Surveys the directory, given the expectation it used to inherit and the one it inherits after the revision of
-- its ancestors' manifests
surveyDirectory :: Binder.ModuleEnvironment Language -> Binder.Environment Language
                -> Expected -> Expected -> FilePath -> IO Tally
surveyDirectory globalModuleBindings preludeBindings oldInherited newInherited dir = do
   hPutStrLn stderr ("surveying " <> dir)
   moduleChecks <- directoryChecks globalModuleBindings preludeBindings dir
   manifest <- readManifest dir
   contents <- sort . filter (/= manifestName) <$> listDirectory dir
   subdirs <- filterM (doesDirectoryExist . combine dir) contents
   let files = filter (`notElem` subdirs) contents
       oldDefault = fromMaybe oldInherited (defaultExpected manifest)
       oldExpected f = Map.findWithDefault oldDefault f (named manifest)
   outcomes <- for files $ \f-> do
      source <- readFile (combine dir f)
      (f,) <$> surveyModule moduleChecks (ceilingOf $ oldExpected f) source
   let revised = [ (f, revise (oldExpected f) (reached o)) | (f, o) <- outcomes ]
       newDefault = chooseDefault newInherited (snd <$> revised)
       newManifest = Manifest{defaultExpected = if newDefault == newInherited then Nothing else Just newDefault,
                              named = Map.fromList [ (f, e) | (f, e) <- revised, e /= newDefault ],
                              lossyPrettyPrint = Set.fromList [ f | (f, o) <- outcomes, not (prettyPrints o) ]}
       tally = Tally{levelCounts = Map.fromListWith (+) [ (reached o, 1) | (_, o) <- outcomes ],
                     lossyCount = Set.size (lossyPrettyPrint newManifest),
                     revisedCount = length [ () | (f, e) <- revised, e /= oldExpected f ],
                     wronglyPassing = [ combine dir f | ((f, o), (_, Expected Bad l)) <- zip outcomes revised,
                                                        reached o >= Just l ],
                     manifestChanges = []}
   change <- reviseManifest dir manifest newManifest
   subtallies <- for subdirs $ \d->
      surveyDirectory globalModuleBindings preludeBindings (oldExpected d) newDefault (combine dir d)
   pure (tally{manifestChanges = toList change} <> mconcat subtallies)

-- | Rewrites or removes the directory's @levels@ file, unless its meaning stays the same. Returns the description of
-- the change, if any.
reviseManifest :: FilePath -> Manifest -> Manifest -> IO (Maybe String)
reviseManifest dir old new
   | old == new = pure Nothing
   | new == emptyManifest = do removeFile path
                               pure (Just $ "removed " <> path)
   | otherwise = do exists <- doesFileExist path
                    comments <- if exists then manifestComments . unpack <$> readFile path else pure []
                    writeFile path (pack $ renderManifest comments new)
                    pure (Just $ (if exists then "rewrote " else "created ") <> path)
   where path = combine dir manifestName

-- | The highest level the survey may run a module with the given expectation at: a stuck module is not run any
-- further, since the next level would loop or run out of memory.
ceilingOf :: Expected -> Level
ceilingOf (Expected (Good True) l) = l
ceilingOf _ = maxBound

-- | The revised expectation of a module, given its old expectation and how far up the ladder it got
revise :: Expected -> Maybe Level -> Expected
revise expected@Expected{outcome} reached
   | Bad <- outcome, reached >= passLevel expected = expected  -- passing the level a module fails is a checker bug
   | Good True <- outcome, reached >= passLevel expected = expected  -- a stuck module is not run further
   | reached == passLevel expected = expected
   | Good False <- outcome, reached > passLevel expected, Just l <- reached = Expected (Good False) l
   | reached == Just maxBound = Expected (Good False) maxBound
   | otherwise = Expected Ugly (maybe minBound succ reached)

-- | The most common of the given expectations, preferring the inherited one in case of a tie
chooseDefault :: Expected -> [Expected] -> Expected
chooseDefault inherited expectations
   | Map.lookup inherited counts == Just highest = inherited
   | otherwise = maybe inherited fst (List.find ((highest ==) . snd) $ Map.toList counts)
   where counts = Map.fromListWith (+) ((, 1 :: Int) <$> expectations)
         highest = maximum (0 : Map.elems counts)

-- | Runs the given module source as far up the ladder as it gets, but no further than the given level
surveyModule :: Checks -> Level -> Text -> IO Progress
surveyModule Checks{parseCheck, prettyPrintCheck, bindCheck, typeCheck} ceiling source =
   attempt (parseCheck source) >>= \case
      Left _ -> pure (Progress Nothing True)
      Right (tree, reparsed) -> do
         prettyPrinted <- attempt (prettyPrintCheck tree reparsed)
         bound <- upTo Bind (bindCheck tree)
         checked <- if isRight bound then upTo TypeCheck (typeCheck tree) else pure (Left "not bound")
         pure Progress{reached = Just $ if isRight checked then TypeCheck else if isRight bound then Bind else Parse,
                      prettyPrints = isRight prettyPrinted}
   where upTo l check
            | l > ceiling = pure (Left "not run")
            | otherwise = attempt check

-- * The checks

type Module = Bound (AST.Module Language Language Bound Bound)

-- | The checks on the rungs of the ladder, run in an environment of the modules available for import and the
-- names available without any import
data Checks = Checks{
   -- | The module parses and its reserialization parses and reserializes the same. Returns the original parse and
   -- the reparse.
   parseCheck :: Text -> Either String (Module, Module),
   -- | The pretty-printed module parses and pretty-prints the same
   prettyPrintCheck :: Module -> Module -> Either String (),
   bindCheck :: Module -> Either String (),
   typeCheck :: Module -> Either String ()}

-- | The checks for the modules in the given directory, which can import the other modules in the same directory
directoryChecks :: Binder.ModuleEnvironment Language -> Binder.Environment Language -> FilePath -> IO Checks
directoryChecks globalModuleBindings preludeBindings dir = do
   -- 'Haskell.directoryModuleBindings' returns only the directory's own modules
   dirModules <- Haskell.directoryModuleBindings preludeBindings globalModuleBindings dir
   pure (checks (dirModules <> globalModuleBindings) preludeBindings)

checks :: Binder.ModuleEnvironment Language -> Binder.Environment Language -> Checks
checks moduleBindings preludeBindings = Checks{parseCheck, prettyPrintCheck, bindCheck, typeCheck}
   where parseCheck :: Text -> Either String (Module, Module)
         prettyPrintCheck :: Module -> Module -> Either String ()
         bindCheck, typeCheck :: Module -> Either String ()
         parse :: Text -> Either String Module
         parseCheck src = do
            tree <- parse src
            let original = reserialize tree
            reparsed <- first ("the reserialized module fails to parse: " <>) (parse original)
            compareTexts "original=original" original (reserialize reparsed)
            pure (tree, reparsed)
         prettyPrintCheck tree reparsed = do
            let pretty = prettyPrint tree
            prettyParsed <- first ("the pretty-printed module fails to parse: " <>) (parse pretty)
            compareTexts "pretty=pretty" pretty (prettyPrint reparsed)
            compareTexts "pretty=pretty'" pretty (prettyPrint prettyParsed)
            compareTexts "original=pretty" (reserialize prettyParsed) (prettyPrint prettyParsed)
         bindCheck tree
            | unbound == mempty = Right ()
            | otherwise = Left (show unbound)
            where unbound = Binder.unboundNames tree
         typeCheck tree =
            case fst (TypeSystem.checkModule extensions moduleBindings preludeBindings mempty
                                             (TypeSystem.TypeMap PreludeTypes.typeBindings
                                                                 PreludeTypes.valueBindings mempty)
                                             PreludeTypes.instances PreludeTypes.classes
                                             $ unbind tree) of
               Left errors -> Left (unlines $ show <$> take errorLimit (toList errors))
               Right _ -> Right ()
         parse src = case Haskell.parseModule extensions moduleBindings preludeBindings False src of
            Right [tree] -> Right tree
            Right trees -> Left (show (length trees) <> " ambiguous parses")
            Left err -> Left (unpack $ failureDescription src (content <$> err) contextLines)
         reserialize = Reserializer.reserializeNested
         prettyPrint = pack . Template.pprint

-- | Evaluates the result of a check, catching any exception it throws and giving up after 'checkTimeout'
attempt :: Either String a -> IO (Either String a)
attempt check =
   fromMaybe (Left "timed out") <$> timeout checkTimeout (handle <$> try (evaluate check >>= forceMessage))
   where forceMessage (Left err) = Left err <$ evaluate (length err)
         forceMessage right = pure right
         handle = either (\(e :: SomeException)-> Left (show e)) id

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

-- | The time limit on a single check of a single module, in microseconds
checkTimeout :: Int
checkTimeout = 60 * 1000 * 1000
