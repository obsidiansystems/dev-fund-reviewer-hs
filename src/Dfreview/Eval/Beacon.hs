-- | The seed of the draw, from the drand beacon (eval/METHOD.md section
-- 6). The round is computed from the time of the freeze pull request's
-- merge; the round is read from two relays that must both serve it and
-- agree; and the randomness must be sha256 of the signature. The BLS
-- pairing check of the prototype is dropped (docs/design.md section 2): two
-- independent relays agreeing on both fields, and a value no relay can
-- choose without breaking the hash, are what the seed rests on here.
module Dfreview.Eval.Beacon
  ( -- * Chains and rounds
    Chain (..)
  , quicknet
  , defaultChain
  , roundAt
  , roundOneDayAfter

    -- * The round as a relay serves it
  , Beacon (..)
  , seedFrom
  , readBeacon
  ) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.Aeson (FromJSON (..), eitherDecodeStrict', withObject, (.:), (.:?))
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime, addUTCTime)
import Data.Time.Clock.POSIX (utcTimeToPOSIXSeconds)
import Dfreview.Http (Http (..), Response (..), httpGet)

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

-- | The fallback, if neither relay serves the quicknet round seven days
-- after its time.
defaultChain :: Chain
defaultChain =
  Chain
    { chainName = "default"
    , chainHash = "8990e7a9aaed2ffed73dbd7092123d6f289930540d7651336225dc172e51b2ce"
    , chainGenesis = 1595431050
    , chainPeriod = 30
    }

-- | The first round at or after a time: 1 before the chain's genesis,
-- else @ceil((t - genesis) / period) + 1@, with @t@ in Unix seconds.
roundAt :: Chain -> UTCTime -> Integer
roundAt chain time
  | t <= fromIntegral (chainGenesis chain) = 1
  | otherwise = ceiling ((t - fromIntegral (chainGenesis chain)) / fromIntegral (chainPeriod chain)) + 1
  where
    t = realToFrac (utcTimeToPOSIXSeconds time) :: Double

-- | The round one day after a time: the seed's round for a freeze pull
-- request merged at that time. Nobody can know a round's value before a
-- threshold of the League's nodes signs it, so nobody knows the seed
-- before approval.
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
  parseJSON = withObject "Beacon" $ \o -> do
    round' <- o .: "round"
    randomness <- o .: "randomness"
    signature <- o .: "signature"
    previous <- o .:? "previous_signature"
    pure Beacon{beaconRound = round', beaconRandomness = randomness, beaconSignature = signature, beaconPreviousSignature = previous}

-- | The seed a round gives: its randomness, once it is 64 lower-case hex
-- digits and the sha256 of the signature's bytes. Anything else is refused:
-- a value that is not the beacon's must never seed the draw.
seedFrom :: Beacon -> Either Text Text
seedFrom beacon
  | beaconRound beacon < 1 = Left "the beacon names no round"
  | not (isHex64 (beaconRandomness beacon)) =
      Left "the randomness is not 64 lower-case hex digits, as the beacon writes it"
  | Just sig <- fromHex (beaconSignature beacon)
  , sha256Hex sig == T.toLower (beaconRandomness beacon) =
      Right (beaconRandomness beacon)
  | otherwise = Left "the randomness is not sha256 of its signature"

isHex64 :: Text -> Bool
isHex64 text =
  T.length text == 64
    && T.all (\c -> (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')) text

-- | The bytes of a hex text, or 'Nothing' when it is not one.
fromHex :: Text -> Maybe ByteString
fromHex text
  | odd (T.length text) || not (T.all isHexDigitOf text) = Nothing
  | otherwise = Just (BS.pack (go (T.unpack (T.toLower text))))
  where
    isHexDigitOf c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f') || (c >= 'A' && c <= 'F')
    go [] = []
    go (a : b : rest) = fromIntegral (digitOf a * 16 + digitOf b) : go rest
    go [a] = [fromIntegral (digitOf a)] -- an odd length was refused above
    digitOf :: Char -> Int
    digitOf c
      | c >= 'a' = fromEnum c - fromEnum 'a' + 10
      | otherwise = fromEnum c - fromEnum '0'

-- | The bytes' sha256, as lower-case hex.
sha256Hex :: ByteString -> Text
sha256Hex bytes = T.pack (show (hash bytes :: Digest SHA256))

-- | The two relays the round is read from: the League of Entropy's own and
-- Cloudflare's.
relayUrls :: Chain -> Integer -> [Text]
relayUrls chain beaconRound =
  [ "https://api.drand.sh/" <> chainHash chain <> "/public/" <> T.pack (show beaconRound)
  , "https://drand.cloudflare.com/" <> chainHash chain <> "/public/" <> T.pack (show beaconRound)
  ]

-- | Read a round from both relays and give its seed. Both must serve the
-- round and give the same value; a relay that does not, or two that
-- disagree, refuse it, and 'seedFrom' is held to the value they agree on.
-- Thin IO: all the deciding is in 'seedFrom' and the comparison.
readBeacon :: Http -> Chain -> Integer -> IO (Either Text Text)
readBeacon http chain wanted
  | wanted < 1 = pure (Left (T.pack (show wanted) <> " is not a round of the beacon"))
  | otherwise = do
      answers <- mapM readOne (relayUrls chain wanted)
      pure $ case answers of
        [Left a, Left b] -> Left (bothFail a b)
        [Left a, Right _] -> Left a
        [Right _, Left b] -> Left b
        [Right first', Right second']
          | beaconRandomness first' /= beaconRandomness second'
              || beaconSignature first' /= beaconSignature second'
              || beaconPreviousSignature first' /= beaconPreviousSignature second' ->
              Left
                ( "the relays give different values for round "
                    <> T.pack (show wanted)
                    <> " of "
                    <> chainName chain
                    <> ", so at least one of them is not serving the beacon's"
                )
          | otherwise -> seedFrom first'
        _ -> Left "the round is taken only from two relays that both serve it"
  where
    readOne url = do
      outcome <- httpGet http url
      pure $ case outcome of
        Left err -> Left ("could not read " <> url <> " (" <> firstLine err <> ")")
        Right response
          | responseStatus response /= 200 ->
              Left (url <> " does not serve the round (HTTP " <> T.pack (show (responseStatus response)) <> ")")
          | otherwise -> case eitherDecodeStrict' (responseBody response) of
              Left _ -> Left (url <> " answered with no JSON")
              Right beacon
                | beaconRound beacon /= wanted ->
                    Left (url <> " answered with another round than " <> T.pack (show wanted))
                | otherwise -> Right beacon
    bothFail a b =
      "round "
        <> T.pack (show wanted)
        <> " of "
        <> chainName chain
        <> " is taken only from two relays that both serve it: "
        <> firstLine a
        <> "; "
        <> firstLine b
        <> ". If neither serves it seven days after its time, the method's fallback is the default chain"
    firstLine = T.take 200 . T.takeWhile (/= '\n')
