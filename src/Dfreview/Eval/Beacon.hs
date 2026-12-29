-- | The seed of the draw, from the drand beacon (eval/METHOD.md section
-- 4). The round is computed from the time of the freeze pull request's
-- merge; the round is read from two relays that must both serve it and
-- agree; and the randomness must be sha256 of the signature. The
-- signature itself is not verified (docs/design.md section 2): two
-- independent relays agreeing on both fields, and a value no relay can
-- choose without breaking the hash, are what the seed rests on here.
module Dfreview.Eval.Beacon
  ( -- * Chains and rounds
    Chain (..)
  , quicknet
  , roundAt
  , roundOneDayAfter

    -- * The round as a relay serves it
  , Beacon (..)
  , seedFrom

    -- * Reading a round from the relays
  , relayUrls
  , relayAnswer
  , agreedSeed
  , readBeacon
  ) where

import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.:), (.:?))
import Data.ByteArray.Encoding (Base (Base16), convertFromBase)
import Data.ByteString (ByteString)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Dfreview.Http (Http (..), Response (..), httpGet)
import Dfreview.Json (sha256Hex)
import Dfreview.Text (isHex, showText)

-- | A League of Entropy chain: its id, when its rounds are numbered from,
-- and how often one comes out.
data Chain = Chain
  { chainName :: Text
  , chainHash :: Text
  -- ^ The chain's id, as a relay's address holds it.
  , chainGenesis :: Int
  -- ^ Unix seconds of round 1.
  , chainPeriod :: Int
  -- ^ Seconds between rounds.
  }
  deriving stock (Eq, Show)

-- | The chain the method seeds the draw from.
quicknet :: Chain
quicknet =
  Chain
    { chainName = "quicknet"
    , chainHash = "52db9ba70e0cc0f6eaf7803dd07447a1f5477735fd3f661792ba94600c84e971"
    , chainGenesis = 1692803367
    , chainPeriod = 3
    }

-- | The first round at or after a time: 1 before the chain's genesis,
-- else @ceil((t - genesis) / period) + 1@, with @t@ in Unix seconds.
roundAt :: Chain -> UTCTime -> Integer
roundAt chain time
  | elapsed <= 0 = 1
  | otherwise = ceiling (elapsed / fromIntegral (chainPeriod chain)) + 1
  where
    -- exact: 'NominalDiffTime' counts picoseconds, with no rounding
    elapsed = utcTimeToPOSIXSeconds time - fromIntegral (chainGenesis chain)

-- | The round one day after a time: the seed's round for a freeze pull
-- request merged at that time. Nobody can know a round's value before a
-- threshold of the League's nodes signs it, so nobody knows the seed
-- when the freeze is merged.
roundOneDayAfter :: Chain -> UTCTime -> Integer
roundOneDayAfter chain time = roundAt chain (addUTCTime (24 * 3600) time)

-- | A round as a relay serves it.
data Beacon = Beacon
  { beaconRound :: Integer
  , beaconRandomness :: Text
  , beaconSignature :: Text
  , beaconPreviousSignature :: Maybe Text
  -- ^ On a chained chain: the signature of the round before, which this
  -- round's signature covers.
  }
  deriving stock (Eq, Show)

instance FromJSON Beacon where
  parseJSON = withObject "Beacon" $ \o ->
    Beacon <$> o .: "round" <*> o .: "randomness" <*> o .: "signature" <*> o .:? "previous_signature"

-- | The seed a round gives: its randomness, once it is 64 lower-case hex
-- digits and the sha256 of the signature's bytes. Anything else is refused:
-- a value that is not the beacon's must never seed the draw.
seedFrom :: Beacon -> Either Text Text
seedFrom beacon
  | beaconRound beacon < 1 = Left "the beacon names no round"
  | not (isHex 64 (beaconRandomness beacon)) =
      Left "the randomness is not 64 lower-case hex digits, as the beacon writes it"
  | Just sig <- fromHex (beaconSignature beacon)
  , sha256Hex sig == beaconRandomness beacon =
      Right (beaconRandomness beacon)
  | otherwise = Left "the randomness is not sha256 of its signature"

-- | The bytes of a hex text, in either case, or 'Nothing' when it is not one.
fromHex :: Text -> Maybe ByteString
fromHex = either (const Nothing) Just . convertFromBase Base16 . TE.encodeUtf8

-- | The addresses of a round at the two relays it is read from, the League
-- of Entropy's own and Cloudflare's; a number below 1 is no round.
relayUrls :: Chain -> Integer -> Either Text (Text, Text)
relayUrls chain wanted
  | wanted < 1 = Left (showText wanted <> " is not a round of the beacon")
  | otherwise = Right (atRelay "https://api.drand.sh/", atRelay "https://drand.cloudflare.com/")
  where
    atRelay base = base <> chainHash chain <> "/public/" <> showText wanted

-- | What one relay's answer gives for the wanted round, given its address
-- and what reading it gave: the round, or why the relay does not serve it.
relayAnswer :: Integer -> Text -> Either Text Response -> Either Text Beacon
relayAnswer wanted url = \case
  Left err -> Left ("could not read " <> url <> " (" <> firstLine err <> ")")
  Right response
    | responseStatus response /= 200 ->
        Left (url <> " does not serve the round (HTTP " <> showText (responseStatus response) <> ")")
    | otherwise -> case eitherDecodeStrict' (responseBody response) of
        Left _ -> Left (url <> " answered with no JSON")
        Right beacon
          | beaconRound beacon /= wanted ->
              Left (url <> " answered with another round than " <> showText wanted)
          | otherwise -> Right beacon

-- | The seed of a round from the two relays' answers ('relayAnswer'). Both
-- must serve the round and give the same value; a relay that does not, or
-- two that disagree, refuse it, and 'seedFrom' is held to the value they
-- agree on.
agreedSeed :: Chain -> Integer -> (Either Text Beacon, Either Text Beacon) -> Either Text Text
agreedSeed chain wanted = \case
  (Left a, Left b) ->
    Left
      ( "round "
          <> showText wanted
          <> " of "
          <> chainName chain
          <> " is taken only from two relays that both serve it: "
          <> firstLine a
          <> "; "
          <> firstLine b
      )
  (Left a, Right _) -> Left a
  (Right _, Left b) -> Left b
  (Right first', Right second')
    -- both rounds are the wanted one, so the records differ only in the values
    | first' /= second' ->
        Left
          ( "the relays give different values for round "
              <> showText wanted
              <> " of "
              <> chainName chain
              <> ", so at least one of them is not serving the beacon's"
          )
    | otherwise -> seedFrom first'

-- | The first line of a relay's error, at most 200 characters.
firstLine :: Text -> Text
firstLine = T.take 200 . T.takeWhile (/= '\n')

-- | Read a round from both relays and give its seed: the IO around
-- 'relayUrls', 'relayAnswer' and 'agreedSeed'.
readBeacon :: Http -> Chain -> Integer -> IO (Either Text Text)
readBeacon http chain wanted = case relayUrls chain wanted of
  Left why -> pure (Left why)
  Right (primary, mirror) -> do
    answers <- (,) <$> fetch primary <*> fetch mirror
    pure (agreedSeed chain wanted answers)
  where
    fetch url = relayAnswer wanted url <$> httpGet http url
