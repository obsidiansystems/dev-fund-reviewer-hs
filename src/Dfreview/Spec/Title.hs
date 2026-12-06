-- | The milestone that an issue's title names.
module Dfreview.Spec.Title
  ( MilestoneRef (..)
  , milestoneOf
  ) where

import Data.List (unsnoc)
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, captures, located, matches, regex, regexI)
import Dfreview.Spec.Reference (Several (..), listAfter, milestoneWord, numberPattern, titleFrom)

-- | The milestone a title names.
data MilestoneRef = MilestoneRef
  { refNumber :: Maybe Text
  -- ^ The one milestone it names.
  , refTitle :: Maybe Text
  -- ^ The milestone's name after its number, when the title gives one.
  , refSeveral :: [Text]
  -- ^ The milestones it names when it names more than one.
  , refUnread :: Bool
  -- ^ Whether it says "milestone" in a way the bot cannot read: with no
  -- number, or with a range or a list it cannot read.
  }
  deriving stock (Eq, Show)

-- | The milestone an issue's title names. A title written by hand starts
-- with the proposal's own title, which can hold a "Phase 2" or a
-- "Milestone" of its own, so the text after @#N@ is read first, and then
-- the whole title, of which the last milestone word counts.
milestoneOf :: Text -> MilestoneRef
milestoneOf title = case afterPr of
  Nothing -> maybe none fromHead (findIn seen True)
  Just after -> case findIn after False of
    Just found -> fromHead found
    Nothing
      | matches hasWord after -> maybe none{refUnread = True} (fromHead . snd) (unsnoc (wordsOf seen))
      | otherwise -> maybe none fromHead (findIn seen True)
  where
    seen = Md.plain title
    afterPr = case captures (regex "#\\d+(.*)\\z") seen of
      Just [after] -> Just after
      _ -> Nothing
    none = MilestoneRef{refNumber = Nothing, refTitle = Nothing, refSeveral = [], refUnread = matches hasWord seen}

    -- a milestone word with its number, what follows it, and whether the word is plural
    wordsOf text = go 0 (located milestoneWithNumber text)
      where
        go _ [] = []
        go reached ((at, whole, groups) : more)
          -- a milestone inside the list of the one before it is that list's
          | at < reached = go reached more
          | otherwise = case groups of
              [word, number] ->
                let rest = T.drop (at + T.length whole) text
                    plural = "s" `T.isSuffixOf` T.toLower word
                    list = listAfter number rest plural
                 in (number, rest, list) : go (at + T.length whole + maybe 0 severalLength list) more
              _ -> go reached more
    findIn text lastOne = case (if lastOne then fmap snd . unsnoc else listToMaybe) (wordsOf text) of
      Just found -> Just found
      Nothing -> case located phaseWithNumber text <> located shortWithNumber text of
        (at, whole, [number]) : _ ->
          let rest = T.drop (at + T.length whole) text
           in Just (number, rest, listAfter number rest False)
        _ -> Nothing

    fromHead (number, rest, list) = case list of
      Just several -> case severalNumbers several of
        Nothing -> none{refUnread = True}
        Just [_] -> none{refNumber = Just number, refUnread = False}
        Just numbers -> none{refSeveral = numbers, refUnread = False}
      Nothing ->
        let name = if matches titleStart rest then titleFrom rest else ""
         in none{refNumber = Just number, refTitle = if T.null name then Nothing else Just name, refUnread = False}

milestoneWithNumber :: Regex
milestoneWithNumber = regexI ("\\b(" <> milestoneWord <> ")\\s*#?\\s*(" <> numberPattern <> ")\\+?(?=\\W|\\z)")

phaseWithNumber :: Regex
phaseWithNumber = regexI ("\\b(?:phase|stage|tranche)\\s*#?\\s*(" <> numberPattern <> ")\\+?(?=\\W|\\z)")

-- | A capital M with its number, and at most a small letter after the
-- digits: @M2M@ is no milestone.
shortWithNumber :: Regex
shortWithNumber = regex "\\bM(\\d+(?:\\.\\d+)?[a-z]?)(?=\\W|\\z)"

hasWord :: Regex
hasWord = regexI ("\\b" <> milestoneWord <> "\\b")

-- | What starts a milestone's name after its number: a separator, after
-- an optional note in brackets.
titleStart :: Regex
titleStart = regex "\\A\\s*(?:\\([^)]*\\)\\s*)?[:.\\-–—]"
