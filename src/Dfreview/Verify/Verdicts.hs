-- | STUB
module Dfreview.Verify.Verdicts (checkVerdict, checkSentence) where

import Data.Map.Strict (Map)
import Data.Text (Text)
import Dfreview.Types.Claim (VerifiedClaim)
import Dfreview.Types.Milestone (Criterion)
import Dfreview.Types.Verdict (ItemVerdict)

-- | Whether a verdict may stand on the claims it cites, or why not.
checkVerdict :: [Criterion] -> Map Text VerifiedClaim -> ItemVerdict -> Either Text ()
checkVerdict = error "stub"

-- | Whether a sentence of the model may be posted: one plain sentence, no links, no judgement words.
checkSentence :: Text -> Either Text ()
checkSentence = error "stub"
