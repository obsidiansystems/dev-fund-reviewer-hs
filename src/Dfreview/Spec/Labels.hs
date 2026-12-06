-- | The labels of a milestone's section: which lines say "deliverables" or
-- "acceptance criteria", and which say something else.
--
-- A section is written as a list of labelled parts:
--
-- > - **Estimated delivery:** Month 2
-- > - **Deliverables:**
-- >   - a client library
-- > - **Verification:** the committee confirms that the tests pass
--
-- A /criteria label/ (\"Deliverables\", \"Acceptance criteria\",
-- \"Verification\") opens a list of criteria of its kind. The labels of this
-- module's 'Other' list say when the work is due, what it costs or what it
-- is about. Such a label yields no criterion, and it closes whichever list
-- of criteria was open. A label is recognised by its form (it is bold, or
-- a colon follows it) and by its first words.
module Dfreview.Spec.Labels
  ( Label (..)
  , itemLabel
  , lineLabel
  , kindOfLabel
  , columnKind
  ) where

import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, captures, matches, regex, regexI)
import Dfreview.Types.Milestone (CriterionKind (..))

-- | What a label opens.
data Label
  = -- | A list of deliverables or of acceptance criteria.
    Criteria CriterionKind
  | -- | Nothing that is judged: a date, an amount, a description.
    Other
  deriving stock (Eq, Show)

-- | The label a list item starts with, and the text after it. The item is
-- given as its first line in the source and as the text a reader sees.
--
-- An item is a label in three cases: it starts with a label in bold
-- (@- **Payment:** 100 CC@); it starts with a criteria label and a colon
-- (@- Deliverables: a client library@); or it consists of an 'Other' label
-- and nothing else (@- Payment:@). An item that merely starts with a word
-- of the 'Other' list, such as @- Release: v1.0 is on crates.io@, is an
-- ordinary item.
itemLabel :: Text -> Text -> Maybe (Label, Text)
itemLabel rawLine seen = case boldLead rawLine seen of
  Just lead -> classified lead
  Nothing -> case colonLead seen of
    Just (name, rest)
      | Just kind <- kindOfLabel name -> Just (Criteria kind, rest)
      | T.null rest && matches otherLabel name -> Just (Other, "")
    _ -> Nothing

-- | The label a line outside a list starts with, and the text after it.
-- The label is either bold or plain text before a colon
-- (@Funding: 300,000 CC@). A line of a nested list is never a label.
lineLabel :: Text -> Maybe (Label, Text)
lineLabel rawLine
  | matches bulletStart rawLine = Nothing
  | otherwise = case boldLead rawLine seen of
      Just lead -> classified lead
      Nothing -> colonLead seen >>= classified
  where
    seen = Md.plain rawLine

classified :: (Text, Text) -> Maybe (Label, Text)
classified (name, rest)
  | Just kind <- kindOfLabel name = Just (Criteria kind, rest)
  | matches otherLabel name = Just (Other, rest)
  | otherwise = Nothing

-- | The bold words a line starts with, after a list marker if it has one,
-- and what a reader sees after them. A colon or a full stop that ends the
-- bold words, or a colon right after them, belongs to neither.
boldLead :: Text -> Text -> Maybe (Text, Text)
boldLead rawLine seen = case captures boldStart rawLine of
  Just [_, bold] ->
    let name = Md.plain bold
        rest = maybe "" (T.strip . T.dropWhile (== ':') . T.stripStart) (T.stripPrefix name (T.stripStart seen))
     in Just (cleanName name, rest)
  _ -> Nothing

-- | The words before a line's first colon, when they can be a label, and
-- the text after the colon.
colonLead :: Text -> Maybe (Text, Text)
colonLead seen = case T.breakOn ":" seen of
  (name, rest)
    | not (T.null rest) && matches labelWords (T.strip name) -> Just (cleanName name, T.strip (T.drop 1 rest))
  _ -> Nothing

-- | Whether a label, or a heading, opens a list of deliverables or of
-- acceptance criteria.
kindOfLabel :: Text -> Maybe CriterionKind
kindOfLabel raw
  | matches acceptanceLabel name = Just Acceptance
  | matches deliverableLabel name = Just Deliverable
  | otherwise = Nothing
  where
    name = cleanName raw

-- | Whether a table column holds criteria, by its header: deliverables,
-- or acceptance criteria. A column of payments, amounts or dates holds
-- none, whatever else its header says.
columnKind :: Text -> Maybe CriterionKind
columnKind header
  | matches notCriteria header = Nothing
  | matches acceptanceColumn header = Just Acceptance
  | matches deliverableColumn header = Just Deliverable
  | otherwise = Nothing

-- | A label without its marks of emphasis and the colon or full stop that
-- ends it.
cleanName :: Text -> Text
cleanName = T.strip . T.dropWhile isMark . T.dropWhileEnd (\c -> isMark c || c == ':' || c == '.') . T.strip
  where
    isMark c = c == '*' || c == '_'

acceptanceLabel :: Regex
acceptanceLabel =
  regexI
    ( "^(?:(?:delivery|technical|functional|final|key|core|milestone|(?:milestone|project)[- ]specific)\\s+)?"
        <> "(?:acceptance(?:\\s+(?:criteria|conditions))?|adoption criteria|verification|success criteria"
        <> "|exit criteria|value metrics|done when|definition of done|kpis?|targets?(?! date))\\b"
    )

deliverableLabel :: Regex
deliverableLabel =
  regexI "^(?:(?:additional|other|core|key|technical|main)\\s+)?(?:deliverables?|outputs?)\\b(?!\\s+(?:type|format|category))"

-- | The labels that are not criteria labels.
otherLabel :: Regex
otherLabel =
  regexI
    ( "^(?:estimated|hard deadline|deadline|target date|due|focus|timeline|duration|payment|funding"
        <> "|amount|budget|effort|description|notes?|status|repo|repository|release|dependencies|risks?)\\b"
    )

notCriteria :: Regex
notCriteria = regexI "\\b(?:payments?|paid|amount|funding|budget|price|cost|payout|deadline|date|timeline|cc)\\b"

acceptanceColumn :: Regex
acceptanceColumn =
  regexI "^(?:acceptance|done when|definition of done|success criteria|exit criteria|verification)\\b|acceptance criteria"

deliverableColumn :: Regex
deliverableColumn = regexI "\\bdeliverables?\\b(?! ?(?:type|format|category))"

-- | The start of a line that begins with bold words: the mark, and the words.
boldStart :: Regex
boldStart = regex "^\\s*(?:(?:[-*+]|\\d+[.)])\\s+)?(\\*\\*|__)(.{1,80}?)\\1"

-- | What the words before a colon must look like to be a label: a few
-- words that start with a letter.
labelWords :: Regex
labelWords = regex "^[A-Za-z][\\w /&()-]{1,40}$"

bulletStart :: Regex
bulletStart = regex "^\\s*(?:[-*+]|\\d+[.)])\\s"
