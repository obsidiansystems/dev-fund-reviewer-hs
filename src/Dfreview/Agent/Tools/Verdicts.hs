-- | The tools that decide a criterion: the first pass sets a verdict, and
-- the pass that tries to disprove it confirms or revises it. Code refuses
-- a verdict that the rules do not allow, and says why.
module Dfreview.Agent.Tools.Verdicts
  ( criteriaOf
  , runsRefusal
  , setVerdictTool
  , verdictForms
  , confirmVerdictTool
  , reviseVerdictTool
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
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
            <> " has a verdict: cite the RUN_RESULT or RUN_LINES claim the change rests on, or for cannot_verify a NOT_VERIFIABLE claim RUN_NOT_AVAILABLE, or leave it as it is"
        )
  where
    ofRun claim = case claimInput claim of
      RunResult{} -> True
      RunLines{} -> True
      CodeCheck finding -> any (\check -> findingId check == finding && checkRule check == "MS-RUN") checks
      NotVerifiable reason _ -> reason == RunNotAvailable
      _ -> False

-- | The two forms of what the model sets for an item, as it writes them: what
-- each is, and its JSON. The descriptions of @set_verdict@ and
-- @revise_verdict@ show them.
verdictForms :: [(Text, Text)]
verdictForms =
  [ ("A verdict (met, partly, not_met or cannot_verify), its reason in one sentence, and the ids of the claims it rests on", "{\"item\":\"D1\",\"verdict\":\"met\",\"reason\":\"One plain sentence.\",\"claims\":[\"1a2b3c\"]}")
  , ("A heads-up: what you looked at, and as its reason what you found there", "{\"item\":\"D2\",\"verdict\":\"heads_up\",\"checked\":\"What you looked at.\",\"reason\":\"What you found there.\",\"claims\":[\"1a2b3c\"]}")
  ]

-- | The forms as the tool descriptions show them, one to a line.
verdictFormsText :: Text
verdictFormsText = T.unlines [what <> ": " <> form | (what, form) <- verdictForms]

-- | Set the verdict or heads-up for one item, as not yet checked by the
-- refute pass. The flag says whether this is the runs pass, which sets
-- again only a verdict that rests on a run.
setVerdictTool :: Bool -> Tool AgentState
setVerdictTool inRunsPass =
  toolOf
    "set_verdict"
    ("Set the verdict or heads-up for one item. Give it as JSON in the field verdict:\n" <> verdictFormsText)
    ["verdict"]
    True
    ( \state input -> pure $ case jsonField input "verdict" of
        Left why -> (state, failure ("not a verdict: " <> why))
        Right verdict ->
          case runsRefusal (factsChecks (agentFacts state)) (agentClaims state) (agentVerdicts state) verdict of
            Just why | inRunsPass -> (state, refusal why)
            _ -> case checkInPass state verdict of
              Left why -> (state, refusal why)
              Right () -> (setVerdict verdict{verdictRefutation = Nothing} state, accepted)
    )

-- | The verdict rules, on the criteria, the runs and the claims of a pass.
checkInPass :: AgentState -> ItemVerdict -> Either Text ()
checkInPass state = checkVerdict (criteriaOf state) (factsRuns (agentFacts state)) (agentClaims state)

-- | The criteria of the milestone that a pass reviews.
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
    ("Replace a verdict or heads-up you broke. Give one sentence on what broke the old one in the field why, and the new one as JSON in the field verdict:\n" <> verdictFormsText)
    ["verdict", "why"]
    True
    ( \state input -> pure $ case jsonField input "verdict" of
        Left why -> (state, failure ("not a verdict: " <> why))
        Right verdict
          | not (Map.member (verdictItem verdict) (agentVerdicts state)) ->
              (state, failure ("no verdict for " <> verdictItem verdict <> " to revise"))
          | otherwise -> case checkInPass state verdict of
              Left refused -> (state, refusal refused)
              Right () -> (reviseVerdict (verdictItem verdict) (textField input "why") verdict state, accepted)
    )
