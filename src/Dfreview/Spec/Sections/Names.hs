-- | How headings, bold lines, table cells and labels name milestones: the
-- patterns, and what a name gives.
module Dfreview.Spec.Sections.Names
  ( Named (..)
  , nameOf
  , namedAfter
  , refOf
  , looseMilestone
  , rowLabel
  , milestoneColumn
  , boldLine
  , replacementWord
  ) where

import Data.Maybe (fromMaybe, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, captures, firstGroups, matches, regex, regexI)
import Dfreview.Spec.Reference (Several (..), listAfter, milestoneWord, numberPattern, shortWord)

-- | The range or the list after the number of a heading or a row, only
-- where a title separator or the end follows it. Otherwise what follows
-- the number starts the title.
namedAfter :: Text -> Text -> Bool -> Maybe Several
namedAfter first rest plural = case listAfter first rest plural of
  Just several | matches listEnd (T.drop (severalLength several) rest) -> Just several
  _ -> Nothing

listEnd :: Regex
listEnd = regex "\\A\\s*(?:\\*{1,2}\\s*)?(?:\\z|[:.\\-–—(])"

-- | What a heading or a bold line names when it names milestones: the
-- milestones, the rest of the line, and whether it is a replacement.
data Named = Named
  { namedNumbers :: [Text]
  , namedRest :: Text
  , namedReplacement :: Bool
  }

-- | The milestones a heading's or a bold line's words name:
-- @Milestone 3 (GTM)@ and @M1: Design@ do, and @Phase 2 build state@ and
-- @Phase 1 Funding Requested: ...@ do not.
nameOf :: Text -> Maybe Named
nameOf words0 = case captures looseMilestone name of
  Just [word, number, after] ->
    let list = namedAfter number after ("s" `T.isSuffixOf` T.toLower word)
        rest = maybe after (\several -> T.drop (severalLength several) after) list
     in if matches titleSeparator rest
          then
            Just
              Named
                { namedNumbers = maybe [number] (fromMaybe [] . severalNumbers) list
                , namedRest = rest
                , namedReplacement = isJust replaced || matches replacementNote rest
                }
          else Nothing
  _ -> Nothing
  where
    seen = Md.plain words0
    replaced = fmap fst (firstGroups replacementWord seen)
    name = maybe seen (\word -> T.drop (T.length word) seen) replaced

-- | The one milestone a label starts with (@Milestone 2@,
-- @M1 (keys repository)@); none when it starts with no milestone or with
-- several (@Milestones 1-3@, @M1\/M2@), or with a milestone and the later
-- ones (@Milestone 3+@).
refOf :: Text -> Maybe Text
refOf label = case firstGroups refStart label of
  Just (whole, [word, number])
    | not ("+" `T.isSuffixOf` whole)
    , Nothing <- listAfter number (T.drop (T.length whole) label) ("s" `T.isSuffixOf` T.toLower word) ->
        Just number
  _ -> Nothing

-- | A milestone word and its number at the start, and the rest. The word
-- is "milestone", "phase", "stage", "tranche" or the short "M".
looseMilestone :: Regex
looseMilestone =
  regexI ("\\A(" <> milestoneWord <> "|phase|stage|tranche|" <> shortWord <> ")\\s*#?\\s*(" <> numberPattern <> ")\\+?(?=\\W|\\z)(.*)\\z")

-- | The same in a table cell, where the word may be missing.
rowLabel :: Regex
rowLabel =
  regexI ("\\A(" <> milestoneWord <> "|phase|stage|tranche|" <> shortWord <> ")?\\s*#?\\s*(" <> numberPattern <> ")\\+?(?=\\W|\\z)(.*)\\z")

-- | The header of a table's milestone column.
milestoneColumn :: Regex
milestoneColumn = regexI ("\\A(" <> milestoneWord <> "|m|phase|stage|tranche)\\b")

-- | A line that is bold words and nothing else, with an optional colon.
boldLine :: Regex
boldLine = regex "\\A\\*\\*([^*]+?)\\*\\*:?\\z"

-- | A word before a milestone in a heading, which says that the section
-- replaces the milestone's original one.
replacementWord :: Regex
replacementWord =
  regexI
    ( "\\A(?:replacement|replacing|amended|revised|updated|new)\\s+(?=(?:"
        <> milestoneWord
        <> "|phase|stage|tranche)\\s*#?\\s*[A-LN-Z]?\\d|m\\s*#?\\s*\\d)"
    )

-- | The same, written after the number: @Milestone 2 (Amended)@.
replacementNote :: Regex
replacementNote = regexI "\\A\\s*\\((?:replacement|amended|revised|updated)\\)"

-- | What must follow a milestone's number in a heading: a separator, or nothing.
titleSeparator :: Regex
titleSeparator = regex "\\A\\s*(?:\\z|[:.\\-–—(])"

-- | A label that starts with a milestone: its word, or the short "M", and
-- its number.
refStart :: Regex
refStart = regexI ("\\A(?:(" <> milestoneWord <> ")\\s*#?\\s*|m(?=\\d))(" <> numberPattern <> ")\\+?(?=\\W|\\z)")
