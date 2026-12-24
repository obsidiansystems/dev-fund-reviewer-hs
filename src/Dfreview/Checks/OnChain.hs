-- | MS-ONCHAIN: the update IDs the delivery report cites, looked up on the
-- configured Canton Scan. A party ID ends in an update-shaped string but is
-- not an update, so it is not looked up.
module Dfreview.Checks.OnChain (updateIds, onChainChecks, verdict, noScan) where

import Data.Containers.ListUtils (nubOrd)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), reportText)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Http (Response (..), httpGet)
import Dfreview.Regex (Regex, allCaptures, allMatches, regex)
import Dfreview.Text (plural)
import Dfreview.Types.Check (Check (..), Status (..))

-- | The update IDs a text cites: @1220@ and 64 hex characters, unless the
-- same characters are the update part of a party ID (@name::1220...@).
updateIds :: Text -> [Text]
updateIds text = nubOrd [ident | ident <- allMatches updateRe text, Set.notMember ident parties]
  where
    parties = Set.fromList [ident | (ident : _) <- allCaptures partyRe text]

updateRe :: Regex
updateRe = regex "\\b1220[0-9a-f]{64}\\b"

partyRe :: Regex
partyRe = regex "\\b[A-Za-z0-9_.:-]{1,185}::(1220[0-9a-f]{64})\\b"

-- | The check of the cited update IDs on the Scan at the configured
-- address. With no Scan configured, one unverified check says so; with no
-- IDs cited, no check.
onChainChecks :: CheckInput -> Maybe Text -> IO [Check]
onChainChecks input configured
  | null ids = pure []
  | otherwise = case configured of
      Nothing -> pure [noScan (inputRules input) (length ids)]
      Just base -> lookUp input base ids
  where
    ids = updateIds (reportText (inputContext input))

-- | The most update IDs of one report that are looked up.
lookedUpAtMost :: Int
lookedUpAtMost = 20

lookUp :: CheckInput -> Text -> [Text] -> IO [Check]
lookUp input base ids = do
  outcomes <- mapM (lookUpOne input base) (take lookedUpAtMost ids)
  let missing = [ident | (ident, Missing) <- outcomes]
      unreadIds = [ident | (ident, Unread) <- outcomes]
  pure [verdict (inputRules input) (length ids) missing unreadIds]

data Outcome = Present | Missing | Unread
  deriving stock (Eq, Show)

lookUpOne :: CheckInput -> Text -> Text -> IO (Text, Outcome)
lookUpOne input base ident = do
  answer <- httpGet (inputHttp input) (base <> "/v2/updates/" <> ident)
  pure (ident, outcomeOf answer)
  where
    outcomeOf (Left _) = Unread
    outcomeOf (Right response)
      | responseStatus response == 404 = Missing
      | responseStatus response >= 200 && responseStatus response < 300 = Present
      | otherwise = Unread

-- | The check of the update IDs a report cites, from how many it cites and
-- which of those looked up the Scan does not have or could not be read for.
-- It passes only when all were looked up.
verdict :: Rules -> Int -> [Text] -> [Text] -> Check
verdict rules cited missing unreadIds = idsCheck rules status detail
  where
    (status, detail)
      | not (null missing) =
          (Fail, "The configured Scan does not have " <> countOf missing <> ": " <> T.intercalate ", " missing <> ".")
      | not (null unreadIds) =
          (Unverified, "The configured Scan could not be read for " <> countOf unreadIds <> ".")
      | onlySome =
          (Unverified, present <> ", and only these were looked up.")
      | otherwise =
          (Pass, present <> ".")
    present = "The configured Scan has " <> lookedUp
    onlySome = cited > lookedUpAtMost
    lookedUp = (if onlySome then "the first " <> T.pack (show lookedUpAtMost) <> " of the " else "the ") <> citedIds cited
    countOf ids
      | count == min cited lookedUpAtMost = lookedUp
      | otherwise = T.pack (show count) <> " of " <> lookedUp
      where
        count = length ids

-- | The check when no Scan is configured, from how many update IDs the
-- report cites.
noScan :: Rules -> Int -> Check
noScan rules count = idsCheck rules Unverified ("No Scan is configured to check the " <> citedIds count <> ".")

-- | A check of the update IDs a report cites, with this status and sentence.
idsCheck :: Rules -> Status -> Text -> Check
idsCheck rules status = check rules "MS-ONCHAIN" status "Update IDs"

-- | The words for this many update IDs of the report.
citedIds :: Int -> Text
citedIds count = plural count "update ID" <> " that the delivery report cites"
