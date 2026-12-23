-- | The pure core of the verify job: what the second read of every cited
-- source did to the verdicts. Every claim a verdict cites is checked again
-- in IO; this module decides, without the world, which verdicts stand on
-- what is left.
--
-- A claim that fails the second read, or that reads with another standing
-- than the model pass recorded, is dropped, and so is a Scan fact whose
-- value is not the one the model pass recorded. A verdict that lost a claim, or
-- that no longer passes the verdict rules on the claims that passed,
-- becomes Can't verify with the ids that are gone. A verdict the refute
-- pass never looked at is Can't verify too, whatever its claims say. The
-- verdict of a criterion no pass reached keeps the reason that says so.
module Dfreview.Post.Recheck
  ( Rechecked (..)
  , Dropped (..)
  , notRefuted
  , sourceChanged
  , recheck
  , applyRecheck
  ) where

import Data.Either (lefts)
import Data.List (nub, sort)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Types.Claim (ClaimInput (..), VerifiedClaim (..), claimIdOf)
import Dfreview.Types.Milestone (Criterion)
import Dfreview.Types.Sandbox (RunRecord)
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..), notReached, notRefuted)
import Dfreview.Verify.Claims (verifyClaim)
import Dfreview.Verify.Sources (Facts (..), Sources)
import Dfreview.Verify.Verdicts (checkVerdict)

-- | Why a claim did not survive the second read.
data Dropped = Dropped
  { droppedId :: Text
  , droppedWhy :: Text
  }
  deriving stock (Eq, Show)

-- | The outcome of the second read: the verdicts as the comment posts
-- them, the claims of the verdicts that passed it, and what was dropped.
data Rechecked = Rechecked
  { recheckedVerdicts :: [ItemVerdict]
  , recheckedClaims :: Map Text VerifiedClaim
  -- ^ The confirmed claims, by id.
  , recheckedDropped :: [Dropped]
  }

-- | What the verdict rules say a Can't verify means, with the ids of the
-- claims that are gone. At most five are named; the rest are counted.
sourceChanged :: [Text] -> Text
sourceChanged ids =
  "A source changed or could not be read again at the final check ("
    <> shown
    <> more
    <> ")."
  where
    named = sort (nub ids)
    shown = T.intercalate ", " (take 5 named)
    more
      | length named > 5 = " and " <> T.pack (show (length named - 5)) <> " more"
      | otherwise = ""

-- | The verdict's cited claims that a reason of the model depends on,
-- for a verdict the refute pass never reached: such a reason is kept as
-- the model wrote it only when its claims are there.
keptClaims :: [Text] -> [Dropped] -> [Text]
keptClaims cited dropped = [ident | ident <- cited, ident `notElem` map droppedId dropped]

-- | Check every claim the verdicts cite again. A claim that fails, that is
-- not among the assessment's claims, whose id is not the hash of its
-- location, or that reads with another standing than the one recorded, is
-- dropped with why. A Scan fact names a path and a pointer but not the
-- value there, so it is dropped too when that value is not the one
-- recorded.
recheck :: Sources -> Facts -> [Criterion] -> Assessment -> IO Rechecked
recheck sources facts criteria assessment = do
  let cited = nub (concatMap verdictClaims (assessmentVerdicts assessment))
  checked <- mapM (reread (assessmentClaims assessment)) cited
  let dropped = lefts checked
      confirmed = [(claimId claim, claim) | Right claim <- checked]
  pure (applyRecheck criteria (factsRuns facts) assessment (Map.fromList confirmed) dropped)
  where
    reread stored ident = case findClaim stored ident of
      Nothing -> pure (Left (droppedFor ident "not among the claims of the assessment"))
      Just claim
        | claimIdOf (claimInput claim) /= ident ->
            pure (Left (droppedFor ident "its id is not the hash of its location"))
        | otherwise -> do
            again <- verifyClaim sources facts (claimInput claim)
            pure $ case again of
              Left why -> Left (droppedFor ident ("it did not read the same way again: " <> why))
              Right fresh
                | claimStanding fresh /= claimStanding claim ->
                    Left
                      ( droppedFor
                          ident
                          ( "its standing changed from "
                              <> T.pack (show (claimStanding claim))
                              <> " to "
                              <> T.pack (show (claimStanding fresh))
                          )
                      )
                | ScanFact{} <- claimInput claim
                , claimSummary fresh /= claimSummary claim ->
                    Left (droppedFor ident ("its value changed: " <> claimSummary fresh))
                | otherwise -> Right fresh
    droppedFor ident why = Dropped{droppedId = ident, droppedWhy = why}

-- | The claim of the assessment an id names, if there is one.
findClaim :: [VerifiedClaim] -> Text -> Maybe VerifiedClaim
findClaim stored ident = case [claim | claim <- stored, claimId claim == ident] of
  claim : _ -> Just claim
  [] -> Nothing

-- | Which verdicts stand on the claims that passed the second read. Pure,
-- so a test gives it the outcome of a second read and checks the verdicts.
applyRecheck
  :: [Criterion]
  -> [RunRecord]
  -- ^ The runs of the review, with how each ended.
  -> Assessment
  -> Map Text VerifiedClaim
  -- ^ The claims that passed, by id.
  -> [Dropped]
  -- ^ The claims that did not, with why.
  -> Rechecked
applyRecheck criteria runs assessment passed dropped =
  Rechecked
    { recheckedVerdicts = map verdict (assessmentVerdicts assessment)
    , recheckedClaims = Map.filterWithKey (\ident _ -> ident `elem` cited) passed
    , recheckedDropped = dropped
    }
  where
    cited = nub (concatMap verdictClaims (assessmentVerdicts assessment))
    droppedIds = map droppedId dropped
    verdict v
      | Nothing <- verdictRefutation v = demoted v (if verdictReason v == notReached then notReached else notRefuted)
      | lost <- [ident | ident <- verdictClaims v, ident `elem` droppedIds]
      , not (null lost) =
          demoted v (sourceChanged lost)
      | otherwise = case checkVerdict criteria runs (keptOf v) v of
          Right () ->
            v
              { verdictClaims = [ident | ident <- verdictClaims v, ident `notElem` droppedIds]
              }
          Left why
            | null [ident | ident <- verdictClaims v, ident `elem` droppedIds] ->
                demoted v ("The verdict did not pass the final check by code: " <> why)
            | otherwise -> demoted v (sourceChanged (verdictClaims v))
    keptOf v = Map.filterWithKey (\ident _ -> ident `elem` verdictClaims v) passed
    demoted v why =
      ItemVerdict
        { verdictItem = verdictItem v
        , verdictVerdict = CannotVerify
        , verdictReason = why
        , verdictChecked = Nothing
        , verdictClaims = keptClaims (verdictClaims v) dropped
        , verdictRefutation = verdictRefutation v
        }
