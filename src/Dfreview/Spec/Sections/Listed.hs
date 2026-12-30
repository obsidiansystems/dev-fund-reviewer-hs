-- | The milestones that a proposal gives as a numbered list, under a
-- sentence that says so:
--
-- > The work has the following two milestones:
-- >
-- > 1. **Wallet**
-- >    1. A wallet for every user.
-- > 2. **Guide**
-- >    1. A guide for every user.
module Dfreview.Spec.Sections.Listed (listSections) where

import Data.Maybe (fromMaybe, isJust, mapMaybe)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, capture, matches, regex, regexI)
import Dfreview.Spec.Page (Item (..), Line (..), Page, classify, leadOf, lineAt, lineCount)
import Dfreview.Spec.Section (Section (..), SectionStyle (..))

-- | Each item of these lists that is nested under no other, as the section
-- of the milestone with its number. All that is nested under it is its own.
-- An item with nothing under it is none, since it holds nothing to judge.
listSections :: Page -> [Section]
listSections page = go [1 .. lineCount page]
  where
    go [] = []
    go (line : rest)
      | matches milestonesLead (lineAt page line) =
          let (list, others) = span (inList page) rest
           in sectionsOf page list <> go others
      | otherwise = go rest

-- | The sections of a list, from the numbers of its lines. Each ends before
-- the next one starts.
sectionsOf :: Page -> [Int] -> [Section]
sectionsOf page list =
  [ item{sectionEnd = end}
  | (item, end) <- zip items ends
  , any (not . T.null . T.strip . lineAt page) [sectionStart item + 1 .. end]
  ]
  where
    items = mapMaybe (itemSection page) list
    ends = map (subtract 1 . sectionStart) (drop 1 items) <> drop (length list - 1) list

-- | Whether a line is an item at the margin, is nested under one or is empty.
inList :: Page -> Int -> Bool
inList page n = T.null line || leadOf line > 0 || isJust (itemSection page n)
  where
    line = lineAt page n

-- | The section that starts with an item at the margin, up to the end of its
-- first line.
itemSection :: Page -> Int -> Maybe Section
itemSection page n = case classify page n of
  Bullet Item{itemIndent = 0, itemContent = content} -> numbered content <$> capture itemNumber (lineAt page n)
  _ -> Nothing
  where
    numbered content number =
      Section
        { sectionNumber = number
        , sectionTitle = Md.plain (fromMaybe content (capture boldStart content))
        , sectionStart = n
        , sectionEnd = n
        , sectionStyle = ListItem
        , sectionNames = []
        , sectionReplacement = False
        }

-- | A line that ends with words on milestones and a colon. Without the
-- bound, the time of a long line would grow faster than its length.
milestonesLead :: Regex
milestonesLead = regexI "\\bmilestones\\b[^.:]{0,200}:\\W*\\z"

itemNumber :: Regex
itemNumber = regex "\\A(\\d+)[.)]"

-- | The words in bold that an item starts with.
boldStart :: Regex
boldStart = regex "\\A\\*\\*([^*]+)\\*\\*"
