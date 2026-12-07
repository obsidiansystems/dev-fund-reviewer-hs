-- | MS-ONCHAIN: the update IDs the delivery report cites, looked up on the
-- configured Canton Scan. A party ID ends in an update-shaped string but is
-- not an update, so it is not looked up.
module Dfreview.Checks.OnChain (updateIds, onChainChecks) where

import Data.List (nub)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Input (CheckInput (..))
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Http (Response (..), httpGet)
import Dfreview.Markdown (ownText)
import Dfreview.Regex (Regex, allCaptures, allMatches, regex)
import Dfreview.Types.Check (Check (..), Status (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..))
import System.Environment (lookupEnv)

-- | The update IDs a text cites: @1220@ and 64 hex characters, unless the
-- same characters are the update part of a party ID (@name::1220...@).
updateIds :: Text -> [Text]
updateIds text = nub [ident | ident <- allMatches updateRe text, Set.notMember ident parties]
  where
    parties = Set.fromList [ident | (ident : _) <- allCaptures partyRe text]

updateRe :: Regex
updateRe = regex "\\b1220[0-9a-f]{64}\\b"

partyRe :: Regex
partyRe = regex "\\b[A-Za-z0-9_.:-]{1,185}::(1220[0-9a-f]{64})\\b"

-- | The check of the cited update IDs on the configured Scan. With no Scan
-- configured, one unverified check says so; with no IDs cited, no check.
onChainChecks :: CheckInput -> IO [Check]
onChainChecks input = do
  let ids = updateIds (reportText (inputContext input))
  if null ids
    then pure []
    else do
      configured <- lookupEnv "DFREVIEW_SCAN_URL"
      case configured of
        Nothing -> pure [noScan (inputRules input) (length ids)]
        Just base -> lookUp input (trimSlash (T.pack base)) (take 20 ids)

lookUp :: CheckInput -> Text -> [Text] -> IO [Check]
lookUp input base ids = do
  outcomes <- mapM (lookUpOne input base) ids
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

verdict :: Rules -> Int -> [Text] -> [Text] -> Check
verdict rules total missing unreadIds
  | not (null missing) =
      check
        rules
        "MS-ONCHAIN"
        Fail
        "Update IDs"
        ( "The configured Scan does not have "
            <> showCount (length missing) total
            <> " that the delivery report cites: "
            <> T.intercalate ", " missing
            <> "."
        )
  | not (null unreadIds) =
      check
        rules
        "MS-ONCHAIN"
        Unverified
        "Update IDs"
        (showCount (length unreadIds) total <> " that the delivery report cites could not be read from the configured Scan.")
  | otherwise =
      check
        rules
        "MS-ONCHAIN"
        Pass
        "Update IDs"
        ("The configured Scan has the " <> pluralOf total <> " that the delivery report cites.")

showCount :: Int -> Int -> Text
showCount count total =
  T.pack (show count) <> " of the " <> T.pack (show total) <> " update IDs"

pluralOf :: Int -> Text
pluralOf total = T.pack (show total) <> " update IDs"

noScan :: Rules -> Int -> Check
noScan rules count =
  check
    rules
    "MS-ONCHAIN"
    Unverified
    "Update IDs"
    ( "No Scan is configured, so the "
        <> pluralOf count
        <> " the delivery report cites were not checked."
    )

trimSlash :: Text -> Text
trimSlash = T.dropWhileEnd (== '/')

reportText :: Context -> Text
reportText context = T.intercalate "\n\n" [ownText (reportBody comment) | comment <- contextDelivery context]
