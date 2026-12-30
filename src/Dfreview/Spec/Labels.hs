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
-- \"Verification\") opens a list of criteria of its kind ('kindOf'). A
-- /closing label/ says when the work is due, what it costs, what it is
-- about, what is out of scope or, with a colon, what was done before the
-- proposal ('closing'): it yields no criterion, and it closes whichever
-- list of criteria was open. In a list that a criteria label or heading
-- opened, two of them close nothing: an item of work done before the
-- proposal stays an item, and an item of what is out of scope, or of what
-- the work depends on, is left out. Any other label with a colon is the
-- title of a part (@**API Endpoints:**@).
module Dfreview.Spec.Labels
  ( Label (..)
  , labelOf
  , isLabel
  , kindOf
  , closes
  , closing
  , isPrior
  , isOutOfScope
  , isField
  , columnKind
  , describesRow
  ) where

import Control.Applicative ((<|>))
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, captures, matches, regex, regexI)
import Dfreview.Types.Milestone (CriterionKind (..))

-- | A label at the start of a line.
data Label = Label
  { labelName :: Text
  -- ^ Its words, without marks of emphasis and without its colon.
  , labelRest :: Text
  -- ^ The text after it on the line, as written.
  , labelColon :: Bool
  -- ^ Whether a colon ends it. @**Scope**@ has none: it is a title inside
  -- a list, not a label that ends the list.
  }
  deriving stock (Eq, Show)

-- | The label a line starts with. The first argument says whether the line
-- is the first of a list item; the second is the line, or the item's text
-- after its marker.
--
-- These are labels: bold words with a colon inside or after them
-- (@**Deliverables:** text@, @**Deliverables**: text@), bold words alone,
-- and a capitalised name with a colon that is the whole line
-- (@Deliverables:@). Outside a list item two more are: words in single
-- asterisks or underscores with their colon (@*Acceptance:* text@), and a
-- criteria label or a closing label before its text
-- (@Acceptance criteria: text@, @Funding: 300,000 CC@). In a list item
-- those two are ordinary text, as @- Repository: ...@ is an item.
--
-- Bold words are a label up to sixty characters, and at any length when
-- they say what was done before the proposal and end in a colon
-- (@**Already shipped as v0.1 (live at submission, replaced by this MVP):**@).
labelOf :: Bool -> Text -> Maybe Label
labelOf bullet line = bold <|> whole <|> (if bullet then Nothing else emphasised <|> inline)
  where
    bold = case captures boldLabel line <|> captures priorLabel line of
      Just [name, inside, after, rest] ->
        Just Label{labelName = T.strip name, labelRest = rest, labelColon = not (T.null inside && T.null after)}
      _ -> Nothing
    seen = Md.plain line
    -- the line as written must end in the colon too: a tag after it, which
    -- a reader does not see, makes the line more than a label
    written = T.dropWhileEnd (`elem` ("*_`" :: String)) (T.stripEnd line)
    whole
      | matches wholeLabel seen && ":" `T.isSuffixOf` written =
          Just Label{labelName = T.strip (T.dropEnd 1 seen), labelRest = "", labelColon = True}
      | otherwise = Nothing
    emphasised = case captures colonInside line <|> captures colonAfter line of
      Just [_, name, rest] -> Just Label{labelName = T.strip name, labelRest = rest, labelColon = True}
      _ -> Nothing
    inline = case captures inlineLabel line of
      Just [name, rest]
        | isJust (kindOf name) || closes name ->
            Just Label{labelName = T.strip name, labelRest = rest, labelColon = True}
      _ -> Nothing

-- | Whether what 'labelOf' found is a label that the reader acts on: it has
-- a colon, or it is a criteria label or a closing label. A bold title with
-- no colon (@**Session layer**@) heads a group inside a list, and is text.
isLabel :: Label -> Bool
isLabel label = labelColon label || isJust (kindOf (labelName label)) || closing label

-- | The kind of criteria that a label or a heading opens a list of.
kindOf :: Text -> Maybe CriterionKind
kindOf name
  | matches deliverableLabel name = Just Deliverable
  | matches acceptanceLabel name = Just Acceptance
  | otherwise = Nothing

-- | Whether a label or a heading closes a list of criteria: it names a
-- date, an amount, a description or the like, what is out of scope, or work
-- done before the proposal.
closes :: Text -> Bool
closes = matches closingLabel

-- | Whether a label closes a list of criteria. Bold words of work done
-- before the proposal close one only with a colon. Without one they are
-- text, before other words (@**Already live** on DevNet@) and also alone on
-- their line: the title of the new work after them would have no colon
-- either, and such a title (@**To be delivered**@) opens no list.
closing :: Label -> Bool
closing label = closes name && (labelColon label || not (isPrior name))
  where
    name = labelName label

-- | Whether a label or a heading is one of work done before the proposal.
isPrior :: Text -> Bool
isPrior = matches priorStart

-- | Whether a label or a heading says what is out of scope, or what the
-- work depends on.
isOutOfScope :: Text -> Bool
isOutOfScope = matches outOfScopeStart

-- | Whether a text is the name of a milestone's field and nothing more,
-- such as @Focus@ or @Estimated Delivery@.
isField :: Text -> Bool
isField = matches fieldAlone

-- | Whether a table column holds criteria, by its header: deliverables,
-- or acceptance criteria. A column of payments, amounts or dates holds
-- none, whatever else its header says.
columnKind :: Text -> Maybe CriterionKind
columnKind header
  | matches notCriteria header = Nothing
  | matches acceptanceColumn header = Just Acceptance
  | matches deliverableColumn header = Just Deliverable
  | otherwise = Nothing

-- | Whether a table column says more of what its row delivers, by its
-- header: a description, the scope or details, and not of a payment, an
-- amount or a date. It has no kind in 'columnKind', so that a table with a
-- description and no deliverable, such as one of payments, holds no
-- criteria.
describesRow :: Text -> Bool
describesRow header = matches descriptionColumn header && not (matches notCriteria header) && isNothing (columnKind header)

-- Patterns ---------------------------------------------------------------

deliverableLabel :: Regex
deliverableLabel = regexI "^(?:(?:additional|other|core|key|technical|main) )?(?:deliverables?|outputs?)\\b"

acceptanceLabel :: Regex
acceptanceLabel =
  regexI
    ( "^(?:(?:(?:delivery(?: (?:and|&))?|technical|functional|final|key|core|milestone|(?:milestone|project)[- ]specific) )?"
        <> "(?:acceptance(?: criteria| conditions)?|adoption criteria)"
        <> "|verification|success criteria|exit criteria|value metrics|done when|definition of done"
        <> "|kpis?|targets?(?! date))\\b"
    )

-- | The pattern of a name that starts with the words of a given pattern.
startingWith :: Text -> Regex
startingWith wanted = regexI ("^(?:" <> wanted <> ")\\b")

closingLabel :: Regex
closingLabel = startingWith (fieldWords <> "|" <> outOfScope <> "|" <> priorWork)

fieldAlone :: Regex
fieldAlone = regexI ("^(?:" <> fieldWords <> ")(?: delivery| date)?\\W*$")

-- | The words that the name of a milestone's field starts with: a date, an
-- amount, a description or the like. As a pattern, to be matched without
-- case.
fieldWords :: Text
fieldWords =
  "estimated|hard deadline|deadline|target date|due|focus|timeline|duration|payment|funding"
    <> "|amount|budget|effort|description|notes?|status|repo|repository|release|dependencies|risks?"

-- | The words that say what the work leaves out (@Out of scope@,
-- @Explicit non-goals@) or waits for (@Depends on@). As a pattern, to be
-- matched without case.
outOfScope :: Text
outOfScope = "out[- ]of[- ]scope|not in scope|(?:explicit )?non[- ]goals?|depends on"

-- | The words that say a list is of work done before the proposal
-- (@Already shipped@, @Prior work@). As a pattern, to be matched without
-- case.
priorWork :: Text
priorWork = "already (?:shipped|built|live|delivered)|prior work|previously delivered"

notCriteria :: Regex
notCriteria = regexI "\\b(?:payments?|paid|amount|funding|budget|price|cost|payout|deadline|date|timeline|cc)\\b"

acceptanceColumn :: Regex
acceptanceColumn =
  regexI "^(?:acceptance|done when|definition of done|success criteria|exit criteria|verification)\\b|acceptance criteria"

deliverableColumn :: Regex
deliverableColumn = regexI "\\bdeliverables?\\b(?! ?(?:type|format|category))"

descriptionColumn :: Regex
descriptionColumn = regexI "^(?:descriptions?|scope|details?)\\b"

-- | Bold words at the start: the words, a colon inside the marks, a colon
-- after them, and the rest of the line.
boldLabel :: Regex
boldLabel = regex "^\\*\\*([^*]{2,60}?)(:?)\\*\\*(:?)\\s*(.*)$"

-- | Whether a name starts with the words of 'priorWork'.
priorStart :: Regex
priorStart = startingWith priorWork

-- | Whether a name starts with the words of 'outOfScope'.
outOfScopeStart :: Regex
outOfScopeStart = startingWith outOfScope

-- | 'boldLabel' for bold words of any length that start with 'priorWork',
-- with a colon inside the marks or after them.
priorLabel :: Regex
priorLabel = regexI ("^\\*\\*((?:" <> priorWork <> ")\\b[^*]*?)(:?)\\*\\*(:?)(?:(?<=:)|(?<=:\\*\\*))\\s*(.*)$")

-- | A capitalised name of a few words with its colon, and nothing else.
wholeLabel :: Regex
wholeLabel = regex "^[A-Z][\\w /&()-]{2,40}:$"

-- | Words in single marks of emphasis with the colon inside the marks.
colonInside :: Regex
colonInside = regex "^([*_])([^*_]{2,60}?):\\1\\s*(.*)$"

-- | The same with the colon after the closing mark.
colonAfter :: Regex
colonAfter = regex "^([*_])([^*_]{2,60}?)\\1:\\s*(.*)$"

-- | A capitalised name of a few words, its colon, and text after it.
inlineLabel :: Regex
inlineLabel = regex "^([A-Z][\\w /&()-]{2,40}):\\s+(.+)$"
