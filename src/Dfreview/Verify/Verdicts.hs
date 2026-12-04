-- | The rules a verdict must pass before it is posted, and the sentence
-- rules its wording must pass. Code reads the standing of every cited
-- claim and decides whether the verdict may stand on it.
module Dfreview.Verify.Verdicts (checkVerdict, checkSentence) where

import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Types.Claim (ClaimInput (..), Reason (..), Standing (..), VerifiedClaim (..), isRunLimit)
import Dfreview.Types.Milestone (Criterion (..))
import Dfreview.Types.Verdict (ItemVerdict (..), Verdict (..))
import Dfreview.Verify.Wording (checkSentence)

-- | Whether a verdict may stand on the claims it cites, or why not. The
-- first failing rule tells the model what to do instead.
checkVerdict :: [Criterion] -> Map Text VerifiedClaim -> ItemVerdict -> Either Text ()
checkVerdict criteria accepted verdict
  | not (any ((== verdictItem verdict) . criterionId) criteria) = Left ("no criterion " <> verdictItem verdict)
  | null (verdictClaims verdict) = Left "a verdict needs at least one claim: cite the claims that show what you say"
  | not (null missing) = Left ("not claims code accepted: " <> T.intercalate ", " missing)
  | otherwise = case verdictVerdict verdict of
      Met -> checkMet cited >> checkRest verdict cited
      CannotVerify
        | not (any unverifiable cited) -> Left "Can't verify needs a NOT_VERIFIABLE claim saying why"
        | otherwise -> checkRest verdict cited
      _ -> checkRest verdict cited
  where
    cited = [claim | ident <- verdictClaims verdict, Just claim <- [Map.lookup ident accepted]]
    missing = [ident | ident <- verdictClaims verdict, Map.notMember ident accepted]

checkRest :: ItemVerdict -> [VerifiedClaim] -> Either Text ()
checkRest verdict cited =
  checkReasons verdict cited
    >> checkHeadsUp verdict cited
    >> checkSentence (verdictReason verdict)

checkMet :: [VerifiedClaim] -> Either Text ()
checkMet cited
  | any unverifiable cited = Left "Met cannot cite a claim code could not verify: a fact it cannot confirm carries no verdict"
  | any ((== Failed) . claimStanding) cited = Left "Met cannot cite a claim code found failed, or a version published after the report"
  | not (any ((== Observed) . claimStanding) cited) =
      Left "Met needs at least one fact the bot read or ran itself: cite a claim code confirmed as Observed, not only the team's words"
  | otherwise = Right ()

-- | The reasons that carry a claim of their own need a second claim that
-- shows them: usage needs the report line, and a LocalNet failure needs the
-- run that failed. What the review could not run never makes a Partly met
-- or a Not met.
checkReasons :: ItemVerdict -> [VerifiedClaim] -> Either Text ()
checkReasons verdict cited
  | any ((== Just UsageOrAffiliation) . reasonOf) cited && not (any isReportText cited) =
      Left "USAGE_OR_AFFILIATION needs a REPORT_TEXT claim quoting the report line that states the usage or affiliation"
  | any ((== Just LocalnetFailed) . reasonOf) cited && not (any localnetFailed cited) =
      Left "LOCALNET_FAILED needs the RUN_RESULT claim of the run that tried the step on LocalNet and did not pass"
  | verdictVerdict verdict `elem` [Partly, NotMet] && isJust limit =
      Left "what the review could not run is the review's own limit, not a shortfall of the delivery: give the item Can't verify with that reason"
  | otherwise = Right ()
  where
    limit = find (\claim -> maybe False isRunLimit (reasonOf claim)) cited

-- | A heads-up says what the review checked and found, never that it could
-- not check something, and never a restatement of the task's own text.
checkHeadsUp :: ItemVerdict -> [VerifiedClaim] -> Either Text ()
checkHeadsUp verdict cited
  | verdictVerdict verdict /= HeadsUp = Right ()
  | otherwise = case verdictChecked verdict of
      Nothing -> Left "a heads-up says what the review looked at: give verdictChecked"
      Just checked
        | any unverifiable cited ->
            Left "a heads-up cites no claim code could not verify: what it could not check is Can't verify"
        | all isSpecText cited ->
            Left "a heads-up needs a fact about the delivered work, not only the task's own text"
        | otherwise -> checkSentence checked

reasonOf :: VerifiedClaim -> Maybe Reason
reasonOf claim = case claimInput claim of
  NotVerifiable reason _ -> Just reason
  _ -> Nothing

isReportText :: VerifiedClaim -> Bool
isReportText claim = case claimInput claim of
  ReportText {} -> True
  _ -> False

isSpecText :: VerifiedClaim -> Bool
isSpecText claim = case claimInput claim of
  SpecText {} -> True
  _ -> False

unverifiable :: VerifiedClaim -> Bool
unverifiable claim = claimStanding claim == Unverifiable || isJust (reasonOf claim)

localnetFailed :: VerifiedClaim -> Bool
localnetFailed claim = case claimInput claim of
  RunResult {} -> claimStanding claim /= Observed
  _ -> False
