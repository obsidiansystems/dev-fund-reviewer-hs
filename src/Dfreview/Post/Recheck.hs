-- | The pure core of the verify job: what the second read of every cited
-- source did to the verdicts. Every claim that a verdict cites, or that
-- shows why the evidence check dropped an ask, is checked again in IO; this
-- module decides, without the world, which verdicts stand on what is left.
--
-- A claim that fails the second read, or that reads with another standing
-- than the model pass recorded, is dropped, and so is a Scan fact whose
-- value is not the one the model pass recorded. A verdict that lost a claim, or
-- that no longer passes the verdict rules on the claims that passed,
-- becomes Can't verify, and its reason says so. A verdict the refute
-- pass never looked at is Can't verify too, whatever its claims say. The
-- verdict of a criterion no pass reached keeps the reason that says so.
--
-- Delivered code that could not be downloaded again says nothing of the
-- claims on it. Without them every verdict that cites the code would become
-- Can't verify, so the job stops there, and the run ends as one that could
-- not finish.
module Dfreview.Post.Recheck
  ( Rechecked (..)
  , Dropped (..)
  , notRefuted
  , sourceChanged
  , recheck
  , applyRecheck
  ) where

import Control.Monad (mfilter)
import Data.Containers.ListUtils (nubOrd)
import Data.Either (lefts)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.GitHub (GhError (..), failRead)
import Dfreview.Types.Check (Check)
import Dfreview.Types.Claim (ClaimInput (..), VerifiedClaim (..), claimIdOf)
import Dfreview.Types.Milestone (Criterion, Target (..))
import Dfreview.Types.Verdict (Assessment (..), ItemVerdict (..), Verdict (..), notReached, notRefuted)
import Dfreview.Verify.Claims (verifyClaim)
import Dfreview.Verify.Claims.Common (targetOf)
import Dfreview.Verify.Sources (Facts (..), Sources (..))
import Dfreview.Verify.Verdicts (checkVerdict)

-- | Why a claim did not survive the second read.
data Dropped = Dropped
  { droppedId :: Text
  , droppedWhy :: Text
  }
  deriving stock (Eq, Show)

-- | The outcome of the second read: the verdicts as the comment posts
-- them, the claims that passed it, and what was dropped.
data Rechecked = Rechecked
  { recheckedVerdicts :: [ItemVerdict]
  , recheckedClaims :: Map Text VerifiedClaim
  -- ^ The confirmed claims, by id.
  , recheckedDropped :: [Dropped]
  , recheckedChecks :: [Check]
  -- ^ The code checks of the review, since a claim on one holds only its id.
  }

-- | The reason of a verdict that lost a claim, and what the comment says of
-- a dropped ask that did. It names no claim, since the comment shows no
-- claim's id.
sourceChanged :: Text
sourceChanged = "A source changed or could not be read again at the final check."

-- | The verdict's cited claims that a reason of the model depends on,
-- for a verdict the refute pass never reached: such a reason is kept as
-- the model wrote it only when its claims are there.
keptClaims :: [Text] -> [Dropped] -> [Text]
keptClaims cited dropped = [ident | ident <- cited, ident `notElem` map droppedId dropped]

-- | Check again every claim that the verdicts cite or the assessment holds.
-- A claim that fails, that is not among the assessment's claims, whose id
-- is not the hash of its location, or that reads with another standing than
-- the one recorded, is dropped with why. A Scan fact names a path and a
-- pointer but not the value there, so it is dropped too when that value is
-- not the one recorded. A verdict's claim on delivered code that could not
-- be downloaded again ('lostCode') stops the job.
recheck :: Sources -> Facts -> [Criterion] -> Assessment -> IO Rechecked
recheck sources facts criteria assessment = do
  checked <- mapM reread (nubOrd (cited <> map claimId claims))
  let dropped = lefts checked
      confirmed = [(claimId claim, claim) | Right claim <- checked]
  pure (applyRecheck criteria facts assessment (Map.fromList confirmed) dropped)
  where
    cited = concatMap verdictClaims (assessmentVerdicts assessment)
    claims = assessmentClaims assessment
    reread ident = case findClaim claims ident of
      Nothing -> pure (Left (droppedFor ident "not among the claims of the assessment"))
      Just claim@VerifiedClaim{claimInput = input}
        | claimIdOf input /= ident ->
            pure (Left (droppedFor ident "its id is not the hash of its location"))
        | ident `elem` cited
        , Just (repo, err) <- lostCode sources facts input ->
            failRead ("the delivered code of " <> repo <> ", which a verdict cites,") err
        | otherwise -> do
            again <- verifyClaim sources facts input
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
                | ScanFact{} <- input
                , claimSummary fresh /= claimSummary claim ->
                    Left (droppedFor ident ("its value changed: " <> claimSummary fresh))
                | otherwise -> Right fresh
    droppedFor ident why = Dropped{droppedId = ident, droppedWhy = why}

-- | The repository whose delivered code a claim reads, and why that code
-- could not be downloaded this time. 'Nothing' also where GitHub no longer
-- has the repository or no longer shows it to the bot. Its owner can delete
-- it or make it private at any time, so that stops no review, and the claim
-- is dropped.
lostCode :: Sources -> Facts -> ClaimInput -> Maybe (Text, GhError)
lostCode sources facts input = do
  Target{targetRepo = delivered} <- targetOf facts =<< codeRead
  err <- mfilter (/= GhNotFound) (sourceUnread sources delivered)
  pure (delivered, err)
  where
    codeRead = case input of
      TextAtRef repo _ _ _ -> Just repo
      FileAtRef repo _ _ -> Just repo
      NameAtRef repo _ _ -> Just repo
      _ -> Nothing

-- | The claim of the assessment an id names, if there is one.
findClaim :: [VerifiedClaim] -> Text -> Maybe VerifiedClaim
findClaim stored ident = case [claim | claim <- stored, claimId claim == ident] of
  claim : _ -> Just claim
  [] -> Nothing

-- | Which verdicts stand on the claims that passed the second read. Pure,
-- so a test gives it the outcome of a second read and checks the verdicts.
applyRecheck
  :: [Criterion]
  -> Facts
  -- ^ What the review knew: the report it read, its runs, with how each ended, and its code checks.
  -> Assessment
  -> Map Text VerifiedClaim
  -- ^ The claims that passed, by id.
  -> [Dropped]
  -- ^ The claims that did not, with why.
  -> Rechecked
applyRecheck criteria facts assessment passed dropped =
  Rechecked
    { recheckedVerdicts = map verdict (assessmentVerdicts assessment)
    , recheckedClaims = passed
    , recheckedDropped = dropped
    , recheckedChecks = factsChecks facts
    }
  where
    droppedIds = map droppedId dropped
    verdict v
      | Nothing <- verdictRefutation v = demoted v (if verdictReason v == notReached then notReached else notRefuted)
      | any (`elem` droppedIds) (verdictClaims v) = demoted v sourceChanged
      | otherwise = case checkVerdict criteria facts (keptOf v) v of
          Right () -> v
          Left why -> demoted v ("The verdict did not pass the final check by code: " <> why)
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
