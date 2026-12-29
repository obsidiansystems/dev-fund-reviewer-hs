-- | Sentences about how the Fund decides, which stand among a proposal's
-- acceptance criteria and are no criteria: the committee accepting each
-- milestone, when payment is released, what acceptance depends on. The
-- criterion that only asks for the deliverables is told here too.
module Dfreview.Spec.Process (isProcess, onlyDeliverables, restatesDeliverables) where

import Data.Text (Text)
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, matches, regexI, replaceAll)
import Dfreview.Spec.Reference (milestoneWord, numberPattern)
import Dfreview.Types.Milestone (Criterion (..), CriterionKind (..))

-- | Whether a sentence only says how the Fund decides. The rule is kept
-- narrow: a sentence that also names work to deliver, or someone else who
-- decides, stays a criterion. A label before the sentence
-- (@Acceptance: ...@) is the list's and is left aside.
isProcess :: Text -> Bool
isProcess text = any (matches paysOnAcceptance) forms || onlyDecides
  where
    onlyDecides = any decides forms && not (matches work seen)
    -- the sentence as it stands, and without a label before it
    forms = [seen, replaceAll inlineLabel "" seen]
    seen = replaceAll (regexI "\\A\\W+") "" (Md.plain text)
    decides s = any (`matches` s) [deciderActs, decided, acceptanceIs]

-- | Who decides on a milestone.
decider :: Text
decider =
  "(?:the\\s+)?(?:tech(?:nical)?\\s*(?:&|and)\\s*ops(?:\\s+committee)?|t\\s*&\\s*o(?:\\s+committee)?"
    <> "|(?:grants?\\s+)?committee|(?:canton\\s+)?foundation|reviewers?|voters?|fund)"

-- | @The Tech & Ops Committee accepts each milestone against the criteria above.@
deciderActs :: Regex
deciderActs =
  regexI
    ( "\\A"
        <> decider
        <> "\\s+(?:(?:will|shall|may|must|then)\\s+)?"
        <> "(?:accept|approve|review|evaluate|assess|judge|decide\\s+on|vote\\s+on|sign\\s+off\\s+on)s?\\b"
    )

-- | @Each milestone will be reviewed and accepted by the committee.@,
-- @Payment is released upon acceptance.@ Not so when the sentence goes on
-- to say that someone other than the Fund does it.
decided :: Regex
decided =
  regexI
    ( "\\A(?:(?:each|every|all|the|this|a)\\s+)?(?:(?:milestones?|tranches?|payments?|funds?)\\s+"
        <> "(?:is|are|will\\s+be|shall\\s+be|gets?)\\s+"
        <> "(?:accepted|approved|reviewed|evaluated|assessed|voted\\s+on|paid|released|disbursed)"
        <> "|deliverables?\\s+(?:is|are|will\\s+be|shall\\s+be)\\s+(?:accepted|approved|evaluated|assessed))\\b"
        <> "(?![^.]*\\bby\\s+(?!"
        <> decider
        <> "\\b))"
    )

-- | @Acceptance depends on it and on the reports for other grants.@
acceptanceIs :: Regex
acceptanceIs =
  regexI
    ( "\\Aacceptance\\s+(?:of\\s+[^.]{1,60}?\\s+)?(?:depends|rests|is\\s+(?:decided|determined|granted|given|based)"
        <> "|will\\s+be\\s+(?:decided|determined|granted|given|based))\\b"
    )

-- | @M1, M2 and M4 (1,922,000 CC) pay on delivery acceptance.@: a whole
-- sentence that only says when milestones are paid. One that goes on, or
-- that names another condition, is none.
paysOnAcceptance :: Regex
paysOnAcceptance =
  regexI
    ( "\\A(?:(?:"
        <> milestoneWord
        <> "|m(?=\\d)|"
        <> numberPattern
        <> "\\b|each|every|all|and|to|through|\\([^)]*\\))[\\s,&/–—-]*)+"
        <> "pays?\\s+(?:up)?on\\s+(?:(?:delivery|committee)\\s+)?acceptance\\W*\\z"
    )

-- | A sentence that names work to deliver is a criterion, whatever else it says.
work :: Regex
work =
  regexI
    ( "\\b(?:publish\\w*|deliver\\w*|implement\\w*|merg\\w*|deploy\\w*|document\\w*|tests?|tested"
        <> "|open[- ]source\\w*|provid\\w*|complet\\w*|ship\\w*|build\\w*|built|demo\\w*|integrat\\w*"
        <> "|code|sdk|library|repositor\\w*|api|licen[cs]\\w*|release[sd]?\\s+(?:on|to|as|under|in)\\b)"
    )

-- | Whether a criterion only asks for the milestone's deliverables, in the
-- words of the Fund's template for proposals: that they are completed as
-- specified, or that the milestone aligns with the stated value metrics. The
-- template lists both under one heading, @Deliverables \/ Value Metrics@.
onlyDeliverables :: Text -> Bool
onlyDeliverables text = any (`matches` Md.plain text) [completedAsSpecified, alignedWithMetrics]

-- | @Deliverables completed as specified for each milestone@
completedAsSpecified :: Regex
completedAsSpecified =
  regexI
    ( "\\A\\W*(?:all\\s+)?(?:the\\s+)?deliverables\\s+(?:are\\s+)?completed\\s+as\\s+specified"
        <> "(?:\\s+for\\s+(?:each|the|this)\\s+milestone)?\\W*\\z"
    )

-- | @Alignment with stated value metrics@
alignedWithMetrics :: Regex
alignedWithMetrics = regexI "\\A\\W*alignment\\s+with\\s+(?:the\\s+)?stated\\s+value\\s+metrics\\W*\\z"

-- | Whether one of a milestone's criteria only asks for the deliverables
-- among them. It needs no evidence of its own.
restatesDeliverables :: [Criterion] -> Criterion -> Bool
restatesDeliverables criteria criterion =
  onlyDeliverables (criterionText criterion) && any ((== Deliverable) . criterionKind) criteria

-- | A label before the sentence of a list item, as an issue body has it.
inlineLabel :: Regex
inlineLabel = regexI "\\A[A-Za-z][\\w &/()-]{0,40}:\\s+"
