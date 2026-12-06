-- | Perl-compatible regular expressions over 'Text': a thin layer over the
-- @pcre2@ package, which binds the PCRE2 library.
--
-- The gate list (@config/gates.yml@) and the tagging list hold patterns the
-- committee writes, with named groups, so the bot needs a regex engine that
-- reads that syntax. This module is the one place that touches it.
module Dfreview.Regex
  ( Regex
  , regexSource
  , regex
  , regexI
  , compileRegex

    -- * Matching
  , matches
  , firstMatch
  , allMatches
  , captures
  , allCaptures
  , namedCaptures
  , replaceAll

    -- * Writing a pattern
  , literal
  ) where

import Control.Exception (try)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Regex.Pcre2 qualified as Pcre

-- | A compiled pattern. Build one at the top level and reuse it: the pattern
-- is compiled once, when the value is first used.
data Regex = Regex
  { regexSource :: Text
  , regexOption :: Pcre.Option
  , regexCaptures :: Text -> [NonEmpty Text]
  -- ^ Every match in a text: the whole match, then each group ("" when unset).
  , regexNames :: [(Text, Int)]
  -- ^ The named groups with their numbers, as PCRE reports them. Known
  -- only for a pattern that 'compileRegex' read.
  }

instance Show Regex where
  show r = "/" <> T.unpack (regexSource r) <> "/"

-- | A case-sensitive pattern. @^@ and @$@ match at line breaks.
regex :: Text -> Regex
regex = build (Pcre.Multiline <> Pcre.Ucp)

-- | A pattern that matches without case.
regexI :: Text -> Regex
regexI = build (Pcre.Multiline <> Pcre.Ucp <> Pcre.Caseless)

build :: Pcre.Option -> Text -> Regex
build option source =
  Regex{regexSource = source, regexOption = option, regexCaptures = Pcre.capturesOpt option source, regexNames = []}

-- | Compile a pattern that came from a file, case-insensitively, and say why
-- when it is not one. PCRE also says which of its groups have names, which
-- 'namedCaptures' needs.
compileRegex :: Text -> IO (Either Text Regex)
compileRegex source = do
  let compiled = regexI source
  outcome <- try (Pcre.predictCapturesInfo (regexOption compiled) source)
  pure $ case outcome of
    Left (err :: Pcre.SomePcre2Exception) -> Left ("bad pattern " <> source <> ": " <> T.pack (show err))
    Right (_, names) -> Right compiled{regexNames = names}

-- | Whether the pattern matches anywhere in the text.
matches :: Regex -> Text -> Bool
matches r = not . null . regexCaptures r

-- | The first match, whole.
firstMatch :: Regex -> Text -> Maybe Text
firstMatch r = fmap NonEmpty.head . listToMaybe . regexCaptures r

-- | Every match, whole, left to right.
allMatches :: Regex -> Text -> [Text]
allMatches r = map NonEmpty.head . regexCaptures r

-- | The groups of the first match, without the whole match.
captures :: Regex -> Text -> Maybe [Text]
captures r = fmap NonEmpty.tail . listToMaybe . regexCaptures r

-- | The groups of every match.
allCaptures :: Regex -> Text -> [[Text]]
allCaptures r = map NonEmpty.tail . regexCaptures r

-- | The named groups of the first match: @(?<pct>\\d+)@ gives @pct@. The
-- pattern must be one that 'compileRegex' read; a pattern written in the
-- code has no names here, and its groups are read by position ('captures').
namedCaptures :: Regex -> Text -> Maybe (Map Text Text)
namedCaptures r text = do
  groups <- captures r text
  pure (Map.fromList [(name, value) | (name, number) <- regexNames r, value <- take 1 (drop (number - 1) groups)])

-- | Replace every match. In the replacement, @$1@ is the first group.
replaceAll :: Regex -> Text -> Text -> Text
replaceAll r = Pcre.subOpt (regexOption r <> Pcre.SubGlobal) (regexSource r)

-- | A pattern that matches exactly the given text: every character that
-- means something in a pattern gets a backslash.
literal :: Text -> Text
literal = T.concatMap (\c -> if c `elem` (".^$*+?()[]{}|\\/-" :: String) then T.pack ['\\', c] else T.singleton c)
