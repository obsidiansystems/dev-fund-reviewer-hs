-- | The sections of the headings that the Fund's milestone tracker cuts
-- issues from.
module Dfreview.Spec.Sections.Tracker
  ( trackerSections
  , trackerTitle
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, firstGroups, regex, replaceAll)
import Dfreview.Spec.Page (Page (..), lineAt, lineCount)
import Dfreview.Spec.Reference (Several (..), titleFrom)
import Dfreview.Spec.Section (Section (..), SectionStyle (..), copies)
import Dfreview.Spec.Sections.Names (namedAfter)

-- | The sections of the headings that the Fund's tracker cuts issues
-- from. Such a section ends at the next one, at a heading of the first
-- three levels that says neither "acceptance" nor "deliverable", and at a
-- heading above the milestone's own level.
trackerSections :: Page -> [Section]
trackerSections page = concat (reverse (close (lineCount page) (foldl' step (Nothing, []) (Map.elems (pageHeadings page)))))
  where
    -- the sections made so far are kept with the newest first
    close end (open, done) = maybe done (\(names, title, start, _) -> copies names (section title start end) : done) open
    section title start end =
      Section
        { sectionNumber = ""
        , sectionTitle = title
        , sectionStart = start
        , sectionEnd = end
        , sectionStyle = TrackerHeading
        , sectionNames = []
        , sectionReplacement = False
        }
    step state@(open, _) h =
      let line = Md.headingLine h
          raw = lineAt page line
          lower = T.toLower raw
          isAcceptance = "acceptance" `T.isInfixOf` lower
          isDeliverable = "deliverable" `T.isInfixOf` lower
       in case trackerMilestone raw of
            Just (names, title) ->
              -- a range or a list the bot cannot read gives no section, and the heading still ends the one before it
              ( if null names then Nothing else Just (names, Md.plain (T.dropWhileEnd (== '*') title), line, Md.headingLevel h)
              , close (line - 1) state
              )
            Nothing -> case open of
              Just (_, _, _, level)
                | (Md.headingLevel h <= 3 && not (isAcceptance || isDeliverable))
                    || Md.headingLevel h < level ->
                    (Nothing, close (line - 1) state)
              _ -> state

-- | The milestones and the title of a heading that the tracker cuts an
-- issue from. A range or a list after the number names each of its
-- milestones, titled with what follows it (@### Milestone 1-2: Core@); one
-- the bot cannot read names none. A hyphen that starts the title is no
-- range: @### Milestone 2-4 Weeks: Build@ is Milestone 2.
trackerMilestone :: Text -> Maybe ([Text], Text)
trackerMilestone raw = do
  (whole, [lead, number, _]) <- firstGroups trackerHead raw
  let after = T.drop (T.length lead + T.length number) raw
  pure $ case namedAfter number after False of
    Nothing -> ([number], dropStars (T.stripEnd (T.drop (T.length whole) raw)))
    Just several ->
      (fromMaybe [] (severalNumbers several), dropStars (titleFrom (T.drop (severalLength several) after)))
  where
    dropStars = replaceAll (regex "\\*{1,2}\\z") ""

-- | The title that the tracker gives the issue it cuts from a heading:
-- what follows the separator after the number.
trackerTitle :: Text -> Maybe Text
trackerTitle raw = do
  (whole, _) <- firstGroups trackerHead raw
  pure (Md.plain (T.dropWhileEnd (== '*') (T.stripEnd (T.drop (T.length whole) raw))))

-- | The heading pattern of the Fund's milestone tracker: the text up to
-- the number, the number, and what stands between it and the title.
trackerHead :: Regex
trackerHead = regex "\\A(#{2,4}\\s+(?:\\*{1,2}\\s*)?[Mm]ilestone\\s*)(\\d+(?:\\.\\d+)?)(\\s*(?:\\*{1,2}\\s*)?[:.\\-–—])"
