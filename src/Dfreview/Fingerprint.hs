-- | STUB
module Dfreview.Fingerprint (normalize, reportHash, lineId) where

import Data.Text (Text)
import Dfreview.Types.Milestone (ReportComment)

-- | A text without what does not change its meaning: line endings, invisible characters, trailing spaces, runs of blank lines.
normalize :: Text -> Text
normalize = error "stub"

-- | The hash of what a review reads of an issue: its number, its body and its delivery comments (without the text they quote).
reportHash :: Int -> Text -> [ReportComment] -> Text
reportHash = error "stub"

-- | The six hex characters that name a posted line for a @/wrong@ mark: issue, kind (@verdict@, @gate@, @evidence@, @run@), key.
lineId :: Int -> Text -> Text -> Text
lineId = error "stub"
