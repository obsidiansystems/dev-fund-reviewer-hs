-- | STUB
module Dfreview.Checks.Report (looksLikeReport, pickReport, laterComments) where

import Data.Text (Text)
import Dfreview.GitHub (Comment, Issue)
import Dfreview.Types.Milestone (ReportComment)

-- | Whether a text reads as a delivery report: it says something was delivered and links evidence.
looksLikeReport :: Text -> Bool
looksLikeReport = error "stub"

-- | The delivery report of an issue: the issue body or comments, by someone the predicate takes as the grantee.
pickReport :: (Text -> Bool) -> Issue -> [Comment] -> [ReportComment]
pickReport = error "stub"

-- | The grantee's comments after the report.
laterComments :: (Text -> Bool) -> [ReportComment] -> [Comment] -> [ReportComment]
laterComments = error "stub"
