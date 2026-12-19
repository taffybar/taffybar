-----------------------------------------------------------------------------

-----------------------------------------------------------------------------

-- |
-- Module      : System.Environment.XDG.DesktopEntry
-- Copyright   : 2019 Ivan Malison
-- License     : BSD3-style (see LICENSE)
--
-- Maintainer  : Ivan Malison
-- Stability   : unstable
-- Portability : unportable
--
-- Implementation of version 1.2 of the freedesktop "Desktop Entry
-- specification", see
-- https://specifications.freedesktop.org/desktop-entry-spec/desktop-entry-spec-1.2.html.
module System.Environment.XDG.DesktopEntry
  ( DesktopEntry (..),
    deCommand,
    deCommandArgs,
    deComment,
    deHasCategory,
    deIcon,
    deName,
    deNoDisplay,
    deNotShowIn,
    deOnlyShowIn,
    getClassNames,
    getDirectoryEntriesDefault,
    getDirectoryEntry,
    getDirectoryEntryDefault,
    getXDGDataDirs,
    indexDesktopEntriesBy,
    indexDesktopEntriesByClassName,
    listDesktopEntries,
    readDesktopEntry,
  )
where

import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Trans.Except
import qualified Data.ByteString as BS
import Data.Char
import Data.Either
import Data.Either.Combinators
import qualified Data.Foldable as Foldable
import Data.List (isSuffixOf)
import Data.Maybe
import qualified Data.MultiMap as MM
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8With)
import Data.Text.Encoding.Error (lenientDecode)
import Safe
import System.Directory
import System.FilePath.Posix
import Text.Printf
import Text.Read (readMaybe)

data DesktopEntryType = Application | Link | Directory
  deriving (Read, Show, Eq)

-- | Get all of the XDG data directories (both global and user).
getXDGDataDirs :: IO [FilePath]
getXDGDataDirs =
  liftM2 (:) (getXdgDirectory XdgData "") (getXdgDirectoryList XdgDataDirs)

-- | Desktop Entry. All attributes (key-value-pairs) are stored in an
-- association list.
data DesktopEntry = DesktopEntry
  { deType :: DesktopEntryType,
    -- | unqualified filename, e.g. "firefox.desktop"
    deFilename :: FilePath,
    -- | Key-value pairs
    deAttributes :: [(String, String)]
  }
  deriving (Read, Show, Eq)

-- | Determine whether the Category attribute of a desktop entry contains a
-- given value.
deHasCategory ::
  DesktopEntry ->
  String ->
  Bool
deHasCategory de cat =
  maybe False ((cat `elem`) . splitAtSemicolon) $
    lookup "Categories" (deAttributes de)

splitAtSemicolon :: String -> [String]
splitAtSemicolon = lines . map (\c -> if c == ';' then '\n' else c)

-- | Return the proper name of the desktop entry, depending on the list of
-- preferred languages.
deName ::
  -- | Preferred languages
  [String] ->
  DesktopEntry ->
  String
deName langs de = fromMaybe (deFilename de) $ deLocalisedAtt langs de "Name"

-- | Return the categories in which the entry shall be shown
deOnlyShowIn :: DesktopEntry -> [String]
deOnlyShowIn = maybe [] splitAtSemicolon . deAtt "OnlyShowIn"

-- | Return the categories in which the entry shall not be shown
deNotShowIn :: DesktopEntry -> [String]
deNotShowIn = maybe [] splitAtSemicolon . deAtt "NotShowIn"

-- | Return the value of the given attribute key
deAtt :: String -> DesktopEntry -> Maybe String
deAtt att = lookup att . deAttributes

-- | Return the Icon attribute
deIcon :: DesktopEntry -> Maybe String
deIcon = deAtt "Icon"

-- | Return True if the entry must not be displayed
deNoDisplay :: DesktopEntry -> Bool
deNoDisplay de = maybe False (("true" ==) . map toLower) $ deAtt "NoDisplay" de

deLocalisedAtt ::
  -- | Preferred languages
  [String] ->
  DesktopEntry ->
  String ->
  Maybe String
deLocalisedAtt langs de att =
  let localeMatches =
        mapMaybe (\l -> lookup (att ++ "[" ++ l ++ "]") (deAttributes de)) langs
   in case localeMatches of
        [] -> lookup att $ deAttributes de
        (x : _) -> Just x

-- | Return the proper comment of the desktop entry, depending on the list of
-- preferred languages.
deComment ::
  -- | Preferred languages
  [String] ->
  DesktopEntry ->
  Maybe String
deComment langs de = deLocalisedAtt langs de "Comment"

-- | Return a shell-quoted command for launching this entry without files.
deCommand :: DesktopEntry -> Maybe String
deCommand = fmap (unwords . map shellQuote) . deCommandArgs

-- | Parse and expand Exec arguments without invoking a shell. File and URL
-- placeholders are omitted because no files are being opened.
deCommandArgs :: DesktopEntry -> Maybe [String]
deCommandArgs de = do
  command <- lookup "Exec" (deAttributes de)
  args <- splitExecArgs $ unescapeExecValue command
  expanded <- concat <$> traverse expandArg args
  case expanded of
    program : _ | not (null program) && '=' `notElem` program -> Just expanded
    _ -> Nothing
  where
    expandArg "%i" = pure $ maybe [] (\icon -> if null icon then [] else ["--icon", icon]) (deIcon de)
    expandArg "%F" = Just []
    expandArg "%U" = Just []
    expandArg arg = do
      result <- expandCodes arg
      pure [result | not (null result) || null arg]

    expandCodes [] = Just []
    expandCodes ('%' : '%' : rest) = ('%' :) <$> expandCodes rest
    expandCodes ('%' : code : rest)
      | code `elem` "fudDnNvm" = expandCodes rest
      | code == 'c' = (deName [] de ++) <$> expandCodes rest
      | code == 'k' = (deFilename de ++) <$> expandCodes rest
      | otherwise = Nothing
    expandCodes ['%'] = Nothing
    expandCodes (c : rest) = (c :) <$> expandCodes rest

unescapeExecValue :: String -> String
unescapeExecValue ('\\' : c : rest) =
  case lookup c [('s', ' '), ('n', '\n'), ('t', '\t'), ('r', '\r'), ('\\', '\\')] of
    Just decoded -> decoded : unescapeExecValue rest
    Nothing -> '\\' : c : unescapeExecValue rest
unescapeExecValue (c : rest) = c : unescapeExecValue rest
unescapeExecValue [] = []

splitExecArgs :: String -> Maybe [String]
splitExecArgs = go False False [] []
  where
    go quoted started current args []
      | quoted = Nothing
      | otherwise = Just $ reverse $ if started then reverse current : args else args
    go quoted _ current args ('"' : rest) = go (not quoted) True current args rest
    go _ _ _ _ ['\\'] = Nothing
    go quoted _ current args ('\\' : c : rest)
      | quoted && c `notElem` "\"`$\\" = go quoted True (c : '\\' : current) args rest
      | otherwise = go quoted True (c : current) args rest
    go quoted started current args (c : rest)
      | isSpace c && not quoted =
          go False False [] (if started then reverse current : args else args) rest
      | otherwise = go quoted True (c : current) args rest

shellQuote :: String -> String
shellQuote arg
  | not (null arg) && all safeChar arg = arg
  | otherwise = "'" ++ concatMap escape arg ++ "'"
  where
    safeChar c = isAscii c && (isAlphaNum c || c `elem` "_./:@%+=,-")
    escape '\'' = "'\\''"
    escape c = [c]

-- | Return a list of all desktop entries in the given directory.
listDesktopEntries ::
  -- | The extension to use in the search
  String ->
  -- | The filepath at which to search
  FilePath ->
  IO [DesktopEntry]
listDesktopEntries extension dir = do
  let normalizedDir = normalise dir
  ex <- doesDirectoryExist normalizedDir
  if ex
    then do
      files <- map (normalizedDir </>) <$> listDirectory normalizedDir
      entries <-
        rights
          <$> mapM readDesktopEntry (filter (extension `isSuffixOf`) files)
      subDirs <- filterM doesDirectoryExist files
      subEntries <- concat <$> mapM (listDesktopEntries extension) subDirs
      return $ entries ++ subEntries
    else return []

-- XXX: This function doesn't recurse, but `listDesktopEntries` does. Why?
-- Shouldn't they really share logic...

-- | Retrieve a desktop entry with a specific name.
getDirectoryEntry :: [FilePath] -> String -> IO (Maybe DesktopEntry)
getDirectoryEntry dirs name = do
  exFiles <- filterM doesFileExist $ map ((</> name) . normalise) dirs
  (rightToMaybe =<<) <$> traverse readDesktopEntry (headMay exFiles)

-- | Get a desktop entry with a specific name from the default directory entry
-- locations.
getDirectoryEntryDefault :: String -> IO (Maybe DesktopEntry)
getDirectoryEntryDefault entry =
  getXDGDataDirs
    >>= flip getDirectoryEntry (printf "%s.desktop" entry) . fmap (</> "applications")

-- | Get all instances of 'DesktopEntry' for all desktop entry files that can be
-- found by looking in the directories specified by the XDG specification.
getDirectoryEntriesDefault :: IO [DesktopEntry]
getDirectoryEntriesDefault = do
  appDirs <- dedupePreserveOrder . map (normalise . (</> "applications")) <$> getXDGDataDirs
  concat <$> mapM (listDesktopEntries "desktop") appDirs

dedupePreserveOrder :: (Eq a) => [a] -> [a]
dedupePreserveOrder = go []
  where
    go _ [] = []
    go seen (x : xs)
      | x `elem` seen = go seen xs
      | otherwise = x : go (x : seen) xs

-- | Read a desktop entry from a file.
readDesktopEntry :: FilePath -> IO (Either String DesktopEntry)
readDesktopEntry filePath = runExceptT $ do
  contents <- liftIO $ decodeUtf8With lenientDecode <$> BS.readFile filePath
  result <- except $ parseDesktopEntrySection contents
  return
    DesktopEntry
      { deType = fromMaybe Application $ lookup "Type" result >>= readMaybe,
        deFilename = filePath,
        deAttributes = result
      }

-- | Parse only the @[Desktop Entry]@ group while still validating the syntax
-- of the entire file, avoiding unpacking attributes from other groups.
parseDesktopEntrySection :: T.Text -> Either String [(String, String)]
parseDesktopEntrySection = go False False Nothing . zip [1 :: Int ..] . T.lines
  where
    desktopEntryHeader = T.pack "Desktop Entry"
    go _ _ (Just entries) [] = Right (reverse entries)
    go _ _ Nothing [] = Left "Section [Desktop Entry] not found"
    go inAnyGroup inDesktopEntry found ((lineNo, rawLine) : rest) =
      let line = T.strip rawLine
       in if T.null line || T.isPrefixOf (T.pack "#") line
            then go inAnyGroup inDesktopEntry found rest
            else
              if T.isPrefixOf (T.pack "[") line && T.isSuffixOf (T.pack "]") line
                then
                  let groupName = T.takeWhile (/= ']') (T.drop 1 line)
                      isDesktop = groupName == desktopEntryHeader
                      found' =
                        case found of
                          Nothing | isDesktop -> Just []
                          _ -> found
                   in go True (isDesktop && isNothing found) found' rest
                else
                  let (rawKey, restVal) = T.breakOn (T.pack "=") line
                      key = T.strip rawKey
                   in case T.stripPrefix (T.pack "=") restVal of
                        Just rawValue
                          | not (T.null key) ->
                              if not inAnyGroup
                                then Left $ printf "line %d: entry before any group header" lineNo
                                else
                                  let found' =
                                        if inDesktopEntry
                                          then fmap ((T.unpack key, T.unpack (T.strip rawValue)) :) found
                                          else found
                                   in go True inDesktopEntry found' rest
                        _ -> Left $ printf "line %d: expected a group header or key=value" lineNo

-- | Construct a 'MM.Multimap' where each 'DesktopEntry' in the provided
-- foldable is indexed by the keys returned from the provided indexing function.
indexDesktopEntriesBy ::
  (Foldable t) =>
  (DesktopEntry -> [String]) ->
  t DesktopEntry ->
  MM.MultiMap String DesktopEntry
indexDesktopEntriesBy getIndices = Foldable.foldl' insertByIndices MM.empty
  where
    insertByIndices entriesMap entry =
      Foldable.foldl' insertForKey entriesMap $ getIndices entry
      where
        insertForKey innerMap key = MM.insert key entry innerMap

-- | Get all the text elements that could be interpreted as class names from a
-- 'DesktopEntry'.
getClassNames :: DesktopEntry -> [String]
getClassNames DesktopEntry {deAttributes = attributes, deFilename = filepath} =
  snd (splitExtensions $ snd $ splitFileName filepath)
    : catMaybes [lookup "StartupWMClass" attributes, lookup "Name" attributes]

-- | Construct a multimap where desktop entries are indexed by their class
-- names.
indexDesktopEntriesByClassName ::
  (Foldable t) => t DesktopEntry -> MM.MultiMap String DesktopEntry
indexDesktopEntriesByClassName = indexDesktopEntriesBy getClassNames
