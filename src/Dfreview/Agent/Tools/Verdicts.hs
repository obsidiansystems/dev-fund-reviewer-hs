-- | The tools that decide a criterion: the first pass sets a verdict, and
-- the pass that tries to disprove it confirms or revises it. Code refuses
-- a verdict that the rules do not allow, and says why.
module Dfreview.Agent.Tools.Verdicts
  ( runsRefusal
  , setVerdictTool
  , confirmVerdictTool
  , reviseVerdictTool
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Dfreview.Agent.Pass (Tool)
import Dfreview.Agent.State (AgentState (..), confirmVerdict, reviseVerdict, setVerdict)
import Dfreview.Agent.Tools.Common (accepted, jsonField, textField, toolOf)
import Dfreview.Agent.Wire (failure, refusal)
import Dfreview.Types.Check (Check (..), findingId)
import Dfreview.Types.Claim (ClaimInput (..), Reason (RunNotAvailable), VerifiedClaim (claimInput))
import Dfreview.Types.Milestone (Context (contextSpec), Criterion, Spec (specCriteria))
import Dfreview.Types.Verdict (ItemVerdict (..))
import Dfreview.Verify.Sources (Facts (..))
import Dfreview.Verify.Verdicts (checkVerdict)

-- | Why the runs pass does not record this verdict change, or 'Nothing'.
-- That pass may set again only a verdict that rests on a run.
runsRefusal :: [Check] -> Map Text VerifiedClaim -> Map Text ItemVerdict -> ItemVerdict -> Maybe Text
runsRefusal checks claims standing now
  | not (Map.member (verdictItem now) standing) = Nothing
  | any ofRun (mapMaybe (`Map.lookup` claims) (verdictClaims now)) = Nothing
  | otherwise =
      Just
        ( "this pass sets again only a verdict that the runs change, and "
            <> verdictItem now
            <> " stands as the earlier pass left it: cite the RUN_RESULT, RUN_LINES or MS-RUN code check the change rests on, or leave it as it is"
        )
  where
    ofRun claim = case claimInput claim of
      RunResult{} -> True
      RunLines{} -> True
      CodeCheck finding -> any (\check -> findingId check == finding && checkRule check == "MS-RUN") checks
      NotVerifiable reason _ -> reason == RunNotAvailable
      _ -> False

-- | Set the verdict or heads-up for one item.
setVerdictTool :: Tool AgentState
setVerdictTool =
  toolOf
    "set_verdict"
    "Set the verdict or heads-up for one item. Give the ItemVerdict as JSON in the field verdict."
    ["verdict"]
    True
    ( \state input -> pure $ case jsonField input "verdict" of
        Left why -> (state, failure ("not a verdict: " <> why))
        Right verdict ->
          case runsRefusal (factsChecks (agentFacts state)) (agentClaims state) (agentVerdicts state) verdict of
            Just why -> (state, refusal why)
            Nothing -> case checkVerdict (criteriaOf state) (agentClaims state) verdict of
              Left why -> (state, refusal why)
              Right () -> (setVerdict verdict state, accepted)
    )

criteriaOf :: AgentState -> [Criterion]
criteriaOf state = specCriteria (contextSpec (factsContext (agentFacts state)))

-- | Confirm a verdict after trying to break it.
confirmVerdictTool :: Tool AgentState
confirmVerdictTool =
  toolOf
    "confirm_verdict"
    "Keep a verdict or heads-up after trying to break it. Give the item id in the field item."
    ["item"]
    True
    ( \state input ->
        let item = textField input "item"
         in pure $
              if Map.member item (agentVerdicts state)
                then (confirmVerdict item state, accepted)
                else (state, failure ("no verdict for " <> item))
    )

-- | Replace a verdict or heads-up the model broke, with what broke the old one.
reviseVerdictTool :: Tool AgentState
reviseVerdictTool =
  toolOf
    "revise_verdict"
    "Replace a verdict or heads-up you broke. Give the new ItemVerdict as JSON in the field verdict, and one sentence on what broke the old one in the field why."
    ["verdict", "why"]
    True
    ( \state input -> pure $ case jsonField input "verdict" of
        Left why -> (state, failure ("not a verdict: " <> why))
        Right verdict
          | not (Map.member (verdictItem verdict) (agentVerdicts state)) ->
              (state, failure ("no verdict for " <> verdictItem verdict <> " to revise; set_verdict sets a new one"))
          | otherwise -> case checkVerdict (criteriaOf state) (agentClaims state) verdict of
              Left refused -> (state, refusal refused)
              Right () -> (reviseVerdict (verdictItem verdict) (textField input "why") verdict state, accepted)
    )
