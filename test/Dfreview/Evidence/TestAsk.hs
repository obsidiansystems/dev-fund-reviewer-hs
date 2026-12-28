-- | An item of the evidence checklist that never stops a review, for the
-- examples of what the evidence pass does with an ask.
module Dfreview.Evidence.TestAsk (docsEntry) where

import Dfreview.Evidence.Checklist (ChecklistItem (..))
import Dfreview.Evidence.Checklist.Words (Condition (..))

docsEntry :: ChecklistItem
docsEntry =
  ChecklistItem
    { itemId = "EC-12"
    , itemTitle = "One docs entry point"
    , itemWhen = "the milestone delivers documentation"
    , itemAppliesTo = []
    , itemTrigger = Nothing
    , itemBlocks = CondNever
    , itemAsk = "Give one docs URL."
    , itemPresentIf = []
    , itemNotMissingIf = ["Markdown in the repository when the criteria only ask for docs there"]
    }
