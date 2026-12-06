-- | Sentences about how the Fund decides, which stand among a proposal's
-- acceptance criteria and are no criteria: the committee accepting each
-- milestone, when payment is released, what acceptance depends on.
module Dfreview.Spec.Process (isProcess) where

import Data.Text (Text)
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (Regex, matches, regexI, replaceAll)

-- | Whether a sentence only says how the Fund decides. The rule is kept
-- narrow: a sentence that also names work to deliver, or someone else who
-- decides, stays a criterion. A label before the sentence
-- (@Acceptance: ...@) is the list's and is left aside.
isProcess :: Text -> Bool
isProcess text = any decides [seen, replaceAll inlineLabel "" seen] && not (matches work seen)
  where
    seen = replaceAll (regexI "\\A\\W+") "" (Md.plain text)
    decides s = matches deciderActs s || matches decided s || matches acceptanceIs s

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

-- | A sentence that names work to deliver is a criterion, whatever else it says.
work :: Regex
work =
  regexI
    ( "\\b(?:publish\\w*|deliver\\w*|implement\\w*|merg\\w*|deploy\\w*|document\\w*|tests?|tested"
        <> "|open[- ]source\\w*|provid\\w*|complet\\w*|ship\\w*|build\\w*|built|demo\\w*|integrat\\w*"
        <> "|code|sdk|library|repositor\\w*|api|licen[cs]\\w*|release[sd]?\\s+(?:on|to|as|under|in)\\b)"
    )

-- | A label before the sentence of a list item, as an issue body has it.
inlineLabel :: Regex
inlineLabel = regexI "\\A[A-Za-z][\\w &/()-]{0,40}:\\s+"
