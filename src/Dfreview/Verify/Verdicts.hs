-- | The rules a verdict must pass before it is posted, and the rules for
-- the wording of its sentence. Code looks at the standing of every claim
-- the verdict cites, at the record of a run whose outcome it cites, and at
-- whether the review read a delivery report, and decides whether those
-- claims support it.
module Dfreview.Verify.Verdicts (checkVerdict, checkSentence) where

import Data.List (find)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Claim (ClaimInput (..), Reason (..), Standing (..), VerifiedClaim (..), isReportText, isRunLimit, reasonOf)
import Dfreview.Types.Milestone (Context (contextDelivery), Criterion (..))
import Dfreview.Types.Sandbox (Network (..), RunRecord (..))
import Dfreview.Types.Verdict (ItemVerdict (..), Verdict (..))
import Dfreview.Verify.Sources (Facts (..))
import Dfreview.Verify.Wording (checkSentence)

-- | Whether the claims a verdict cites support it, or why not. The answer
-- names the first rule that fails and tells the model what to do instead.
-- Nothing is Not met without a delivery report, since nobody has then said
-- what was delivered.
checkVerdict :: [Criterion] -> Facts -> Map Text VerifiedClaim -> ItemVerdict -> Either Text ()
checkVerdict criteria Facts{factsContext = context, factsRuns = runs} accepted verdict
  | not (any ((== verdictItem verdict) . criterionId) criteria) = Left ("no criterion " <> verdictItem verdict)
  | null (verdictClaims verdict) = Left "a verdict needs at least one claim: cite the claims that show what you say"
  | not (null missing) = Left ("not claims code accepted: " <> T.intercalate ", " missing)
  | otherwise = ownRule >> checkRest runs verdict cited
  where
    ownRule = case verdictVerdict verdict of
      Met -> checkMet cited
      NotMet
        | null (contextDelivery context) ->
            Left "Not met needs a delivery report, and the review read none: give the item Can't verify, and say in its reason that no report was read"
      CannotVerify | not (any (isJust . reasonOf) cited) -> Left "Can't verify needs a NOT_VERIFIABLE claim saying why"
      _ -> Right ()
    cited = [asCited runs claim | ident <- verdictClaims verdict, Just claim <- [Map.lookup ident accepted]]
    missing = [ident | ident <- verdictClaims verdict, Map.notMember ident accepted]

-- | A claim as the rules take it. The outcome of a run that could show
-- nothing of the delivery is something the review could not verify.
asCited :: [RunRecord] -> VerifiedClaim -> VerifiedClaim
asCited runs claim = case recordStatus <$> citedRun runs claim of
  Just Unverified -> claim{claimStanding = Unverifiable}
  _ -> claim

-- | The record of the run whose outcome a claim cites, if it cites one.
citedRun :: [RunRecord] -> VerifiedClaim -> Maybe RunRecord
citedRun runs claim = find ((== claimInput claim) . RunResult . recordId) runs

-- | The rules every verdict passes, whatever it is: the reasons, the
-- heads-up rules, and the wording.
checkRest :: [RunRecord] -> ItemVerdict -> [VerifiedClaim] -> Either Text ()
checkRest runs verdict cited =
  checkReasons runs verdict cited
    >> checkHeadsUp verdict cited
    >> checkSentence (verdictReason verdict)

-- | Met needs at least one fact the bot observed itself, and no claim that
-- could not be verified or that shows a failure.
checkMet :: [VerifiedClaim] -> Either Text ()
checkMet cited
  | any unverifiable cited = Left "Met cannot cite a claim code could not verify: a fact it cannot confirm carries no verdict"
  | any ((== Failed) . claimStanding) cited = Left "Met cannot cite a claim code found failed, or a version published after the report"
  | not (any ((== Observed) . claimStanding) cited) =
      Left "Met needs at least one fact the bot read or ran itself: cite a claim code confirmed as Observed, not only the team's words"
  | otherwise = Right ()

-- | Two reasons need a second claim that backs them up: a usage claim
-- needs the report line that states it, and a LocalNet failure needs the
-- run on LocalNet that did not pass. A step the review could not run, or
-- a run that could show nothing, is never a reason for Partly met or Not
-- met, since that is the review's limit, not the delivery's. Neither may
-- rest on NOT_VERIFIABLE claims alone, which have no location.
checkReasons :: [RunRecord] -> ItemVerdict -> [VerifiedClaim] -> Either Text ()
checkReasons runs verdict cited
  | any ((== Just UsageOrAffiliation) . reasonOf) cited && not (any isReportText cited) =
      Left "USAGE_OR_AFFILIATION needs a REPORT_TEXT claim quoting the report line that states the usage or affiliation"
  | any ((== Just LocalnetFailed) . reasonOf) cited && not (any (localnetFailed runs) cited) =
      Left "LOCALNET_FAILED needs the RUN_RESULT claim of the run that tried the step on LocalNet and did not pass"
  | verdictVerdict verdict `elem` [Partly, NotMet] && isJust limit =
      Left "what the review could not run is the review's own limit, not a shortfall of the delivery: give the item Can't verify with that reason"
  | verdictVerdict verdict `elem` [Partly, NotMet] && all unverifiable cited =
      Left "Partly met and Not met need a claim with a location, and a NOT_VERIFIABLE claim has none. Cite where the shortfall can be read, or give the item Can't verify"
  | otherwise = Right ()
  where
    limit = find (\claim -> maybe (unverifiable claim) isRunLimit (reasonOf claim)) cited

-- | A heads-up says what the review checked and found. It never says that
-- something could not be checked, and it never just repeats the task.
checkHeadsUp :: ItemVerdict -> [VerifiedClaim] -> Either Text ()
checkHeadsUp verdict cited
  | verdictVerdict verdict /= HeadsUp = Right ()
  | otherwise = case verdictChecked verdict of
      Nothing -> Left "a heads-up says what the review looked at: give checked"
      Just checked
        | any unverifiable cited ->
            Left "a heads-up cites no claim code could not verify: what it could not check is Can't verify"
        | all isSpecText cited ->
            Left "a heads-up needs a fact about the delivered work, not only the task's own text"
        | otherwise -> checkSentence checked

isSpecText :: VerifiedClaim -> Bool
isSpecText claim = case claimInput claim of
  SpecText{} -> True
  _ -> False

unverifiable :: VerifiedClaim -> Bool
unverifiable claim = claimStanding claim == Unverifiable || isJust (reasonOf claim)

-- | Whether a claim cites the outcome of a run that had LocalNet and did
-- not pass.
localnetFailed :: [RunRecord] -> VerifiedClaim -> Bool
localnetFailed runs claim = case citedRun runs claim of
  Just run -> recordNetwork run == Localnet && recordStatus run /= Pass
  Nothing -> False
