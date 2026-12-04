-- | STUB
module Dfreview.People
  ( parseReviewers, parseTagging, parseGrants, loadFundLists
  , isReviewer, isTeamStaff, hasRole, sameOrg, capacity, tagsFor
  ) where

import Data.Text (Text)
import Dfreview.GitHub (GitHub)
import Dfreview.Types.People

-- | @reviewers.yml@, with the text of the SIG directory when the file includes it.
parseReviewers :: Text -> Maybe Text -> Either Text People
parseReviewers = error "stub"

parseTagging :: Text -> Either Text Tagging
parseTagging = error "stub"

-- | @grantees.yml@
parseGrants :: Text -> Either Text [Grant]
parseGrants = error "stub"

-- | The three lists from the default branch of the Fund's repository. A list that is not there is empty.
loadFundLists :: GitHub -> IO (Either Text FundLists)
loadFundLists = error "stub"

isReviewer :: People -> Text -> Bool
isReviewer = error "stub"

isTeamStaff :: People -> Text -> Bool
isTeamStaff = error "stub"

hasRole :: People -> Role -> Text -> Bool
hasRole = error "stub"

-- | Whether two organization names are the same: without case, accents or a legal form.
sameOrg :: Text -> Text -> Bool
sameOrg = error "stub"

-- | What a login is on an issue, given the grantee logins and the grant's organizations.
capacity :: People -> [Text] -> [Text] -> Text -> Capacity
capacity = error "stub"

-- | The logins to tag for heads-ups: tagging list, the proposal's areas, the texts of the criteria with a heads-up.
tagsFor :: Tagging -> [Text] -> [Text] -> [Text]
tagsFor = error "stub"
