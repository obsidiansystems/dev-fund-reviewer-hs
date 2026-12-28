-- | MS-ONCHAIN: the update IDs the delivery report cites, looked up on the
-- configured Canton Scan. A party ID ends in an update-shaped string but is
-- not an update, so it is not looked up. An answer counts only in the form
-- that a Scan gives, since a web site may answer any path with a page.
module Dfreview.Checks.OnChain (updateIds, onChainChecks, Outcome (..), verdict, noScan) where

import Data.Aeson (Value (..), decodeStrict')
import Data.Containers.ListUtils (nubOrd)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..), reportText)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Http (Response (..), httpGet)
import Dfreview.Regex (Regex, allCaptures, allMatches, regex)
import Dfreview.Text (plural)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Verify.Claims.Common (jsonPointer)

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
-- address. With no Scan configured, or none at the address, one unverified
-- check says so; with no IDs cited, no check.
onChainChecks :: CheckInput -> Maybe Text -> IO [Check]
onChainChecks input configured
  | null ids = pure []
  | otherwise = pure <$> maybe (pure (noScan rules cited)) lookedUpAt configured
  where
    rules = inputRules input
    ids = updateIds (reportText (inputContext input))
    cited = length ids
    lookedUpAt base = verdict rules cited <$> mapM (lookUpOne input base) (take lookedUpAtMost ids)

-- | The most update IDs of one report that are looked up.
lookedUpAtMost :: Int
lookedUpAtMost = 20

-- | What the configured address says of one update ID.
data Outcome
  = -- | The Scan has it.
    Present
  | -- | The Scan has it, and the network rejected it.
    Rejected
  | -- | The Scan does not have it.
    Missing
  | -- | The address could not be read.
    Unread
  | -- | The answer is none that a Scan gives.
    NotScan
  deriving stock (Eq, Ord, Show)

-- | Ask for the event of one update ID. A Scan answers with the update, when
-- Canton Coin or the network's governance had a part in it, and with the
-- verdict that the network gave on it, also on a private one. Either names the
-- ID. For an ID that it does not have, a Scan answers with a 404 and an error
-- in JSON.
lookUpOne :: CheckInput -> Text -> Text -> IO (Text, Outcome)
lookUpOne input base ident = do
  answer <- httpGet (inputHttp input) (base <> "/v0/events/" <> ident)
  pure (ident, either (const Unread) outcomeOf answer)
  where
    outcomeOf response
      | status == 404 = if isJust (member "/error") then Missing else NotScan
      | status < 200 || status >= 300 = Unread
      | Just (String ident) `notElem` map member ["/update/update_id", "/verdict/update_id"] = NotScan
      | member "/verdict/verdict_result" == Just (String "VERDICT_RESULT_REJECTED") = Rejected
      | otherwise = Present
      where
        status = responseStatus response
        body = decodeStrict' (responseBody response)
        member pointer = jsonPointer pointer =<< body

-- | The check of the update IDs a report cites, from how many it cites and
-- what the configured address says of those looked up. It passes only when
-- all were looked up and the Scan has them. It fails only for one that the
-- network rejected. A Scan does not have an update of another network, nor
-- every old one of its own, so one that it does not have is left to a person.
-- An ID is named by its first 12 characters, so that the comment's fold has
-- room for more of them.
verdict :: Rules -> Int -> [(Text, Outcome)] -> Check
verdict rules cited outcomes = idsCheck rules status detail
  where
    (status, detail)
      | not (null (idsOf NotScan)) =
          (Unverified, "The address configured for the Scan did not answer as a Scan does, so the bot could not check the " <> citedIds cited <> ".")
      | not (null rejected) =
          (Fail, "The configured Scan shows a rejected transaction for " <> countOf rejected <> ": " <> listed rejected)
      | not (null missing) =
          (Unverified, "The configured Scan does not have " <> countOf missing <> ", which may be of another network or older than its records: " <> listed missing)
      | not (null unread) =
          (Unverified, "The configured Scan could not be read for " <> countOf unread <> ".")
      | onlySome =
          (Unverified, present <> ", and only these were looked up.")
      | otherwise =
          (Pass, present <> ".")
    byOutcome = Map.fromListWith (flip (<>)) [(found, [ident]) | (ident, found) <- outcomes]
    idsOf outcome = Map.findWithDefault [] outcome byOutcome
    rejected = idsOf Rejected
    missing = idsOf Missing
    unread = idsOf Unread
    listed ids = T.intercalate ", " (map (T.take 12) ids) <> "."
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
