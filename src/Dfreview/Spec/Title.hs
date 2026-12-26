-- | The milestone that an issue's title names.
module Dfreview.Spec.Title
  ( MilestoneRef (..)
  , milestoneOf
  , milestoneNumbers
  ) where

import Control.Applicative ((<|>))
import Data.List (unsnoc)
import Data.Maybe (listToMaybe, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, capture, located, matches, regex, regexI)
import Dfreview.Spec.Reference (Several (..), listAfter, milestoneWord, numKey, numberPattern, titleFrom)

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
  Nothing -> maybe none milestoneFromHead (findMilestone True seen)
  Just after -> case findMilestone False after of
    Just found -> milestoneFromHead found
    Nothing
      | matches hasWord after -> maybe none{refUnread = True} (milestoneFromHead . snd) (unsnoc (milestoneWords seen))
      | otherwise -> maybe none milestoneFromHead (findMilestone True seen)
  where
    seen = Md.plain title
    afterPr = capture afterNumber seen
    hasWordInSeen = matches hasWord seen
    none = emptyRef{refUnread = hasWordInSeen}

-- | The number of each milestone an issue's title names, as 'numKey' writes
-- it: one, several, or none that the bot can read.
milestoneNumbers :: Text -> [Text]
milestoneNumbers title = map numKey (maybeToList (refNumber named) <> refSeveral named)
  where
    named = milestoneOf title

-- | Every milestone word with its number and what follows it, skipping any
-- milestone that falls inside the list of the one before it.
milestoneWords :: Text -> [(Text, Text, Maybe Several)]
milestoneWords text = go 0 (located milestoneWithNumber text)
  where
    go _ [] = []
    go reached ((at, whole, groups) : more)
      | at < reached = go reached more
      | otherwise = case groups of
          [word, number] ->
            let rest = T.drop (at + T.length whole) text
                plural = "s" `T.isSuffixOf` T.toLower word
                list = listAfter number rest plural
             in (number, rest, list) : go (at + T.length whole + maybe 0 severalLength list) more
          _ -> go reached more

-- | The first (or last, when @lastOne@) milestone word in @text@, falling
-- back to a phase\/stage\/tranche number or a short @M\<n\>@ reference.
findMilestone :: Bool -> Text -> Maybe (Text, Text, Maybe Several)
findMilestone lastOne text =
  pick (milestoneWords text) <|> phaseOrShortRef
  where
    pick = if lastOne then fmap snd . unsnoc else listToMaybe
    phaseOrShortRef = case located phaseWithNumber text <> located shortWithNumber text of
      (at, whole, [number]) : _ ->
        let rest = T.drop (at + T.length whole) text
         in Just (number, rest, listAfter number rest False)
      _ -> Nothing

emptyRef :: MilestoneRef
emptyRef = MilestoneRef{refNumber = Nothing, refTitle = Nothing, refSeveral = [], refUnread = False}

-- | Build a 'MilestoneRef' from a parsed milestone word.
milestoneFromHead :: (Text, Text, Maybe Several) -> MilestoneRef
milestoneFromHead (number, rest, list) = case list of
  Just several -> case severalNumbers several of
    Nothing -> emptyRef{refUnread = True}
    Just [_] -> emptyRef{refNumber = Just number}
    Just numbers -> emptyRef{refSeveral = numbers}
  Nothing ->
    let name = if matches titleStart rest then titleFrom rest else ""
     in emptyRef{refNumber = Just number, refTitle = if T.null name then Nothing else Just name}

-- | What follows the number of the proposal's pull request in a title.
afterNumber :: Regex
afterNumber = regex "#\\d+(.*)\\z"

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
