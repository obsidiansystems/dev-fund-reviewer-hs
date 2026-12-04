-- | The systemd slice that every container of the test environment runs
-- in. Its limits cap the CPU, memory and number of tasks that all runs
-- together may use, whatever the limits of a single container are.
--
-- This module is pure: it writes the unit's text, reads what
-- @systemctl show@ prints about a slice, and compares the two.
module Dfreview.Host.Admin.Slice
  ( SliceLimits (..)
  , wantedLimits
  , sliceUnit
  , Limit (..)
  , SliceState (..)
  , parseSliceState
  , timeSpan
  , sliceReport
  ) where

import Data.Char (isDigit)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Text.Read (readMaybe)

-- | The limits of the slice.
data SliceLimits = SliceLimits
  { sliceCpus :: Int
  , sliceMemoryGiB :: Int
  -- ^ The hard limit: the kernel ends a process rather than exceed it.
  , sliceMemoryHighGiB :: Int
  -- ^ Above this, the kernel slows the slice's processes down.
  , sliceTasks :: Int
  }
  deriving stock (Eq, Show)

-- | The limits the setup writes. They leave room for the host's other
-- services on a machine with 16 CPUs and 64 GiB of memory; an operator
-- with a smaller host writes a slice with lower limits.
wantedLimits :: SliceLimits
wantedLimits = SliceLimits {sliceCpus = 12, sliceMemoryGiB = 40, sliceMemoryHighGiB = 36, sliceTasks = 20000}

-- | The text of the unit file @dfreview.slice@.
sliceUnit :: SliceLimits -> Text
sliceUnit limits =
  T.unlines
    [ "[Unit]"
    , "Description=Milestone Review Bot test runs"
    , "[Slice]"
    , "CPUQuota=" <> number (sliceCpus limits * 100) <> "%"
    , "MemoryMax=" <> number (sliceMemoryGiB limits) <> "G"
    , "MemoryHigh=" <> number (sliceMemoryHighGiB limits) <> "G"
    , "TasksMax=" <> number (sliceTasks limits)
    ]
  where
    number = T.pack . show

-- | One limit of a slice, as systemd reports it.
data Limit
  = -- | The slice sets no limit.
    Unlimited
  | Limited Double
  | -- | systemd printed something this module does not understand.
    Unreadable
  deriving stock (Eq, Show)

-- | The limits a slice has now.
data SliceState = SliceState
  { stateCpus :: Limit
  , stateMemoryBytes :: Limit
  , stateTasks :: Limit
  }
  deriving stock (Eq, Show)

-- | Read the output of
-- @systemctl show \<slice\> -p CPUQuotaPerSecUSec -p MemoryMax -p TasksMax@.
-- A property that is missing from the output is 'Unreadable'.
parseSliceState :: Text -> SliceState
parseSliceState text =
  SliceState
    { stateCpus = maybe Unreadable timeSpan (property "CPUQuotaPerSecUSec")
    , stateMemoryBytes = maybe Unreadable count (property "MemoryMax")
    , stateTasks = maybe Unreadable count (property "TasksMax")
    }
  where
    property name = lookup name [(key, T.drop 1 value) | line <- T.lines text, let (key, value) = T.breakOn "=" line]

-- | A whole number, or @infinity@ for no limit.
count :: Text -> Limit
count text
  | text == "infinity" = Unlimited
  | not (T.null text) && T.all isDigit text = maybe Unreadable Limited (readMaybe (T.unpack text))
  | otherwise = Unreadable

-- | A time span as systemd writes one, in seconds: @12s@ is 12, @500ms@
-- is 0.5 and @1min 30s@ is 90. For @CPUQuotaPerSecUSec@ this is CPU time
-- per second, which is the number of CPUs.
timeSpan :: Text -> Limit
timeSpan text
  | text == "infinity" = Unlimited
  | null parts = Unreadable
  | otherwise = maybe Unreadable (Limited . sum) (mapM seconds parts)
  where
    parts = T.words text
    seconds part = do
      let (digits, unit) = T.span (\c -> isDigit c || c == '.') part
      amount <- readMaybe (T.unpack digits) :: Maybe Double
      factor <- lookup unit unitSeconds
      pure (amount * factor)

unitSeconds :: [(Text, Double)]
unitSeconds =
  [ ("us", 0.000001)
  , ("ms", 0.001)
  , ("s", 1)
  , ("min", 60)
  , ("h", 3600)
  , ("d", 86400)
  , ("w", 604800)
  , ("month", 2629800)
  , ("y", 31557600)
  ]

-- | Whether a slice's limits are good enough, and a sentence that says
-- what they are. Every limit must be set, and none may be looser than the
-- wanted one. A slice with lower limits, sized to a smaller host, passes.
sliceReport :: SliceLimits -> SliceState -> (Bool, Text)
sliceReport wanted state = (and oks, T.intercalate ", " descriptions <> " (" <> asked <> ")")
  where
    (oks, descriptions) =
      unzip
        [ judge "CPU" (stateCpus state) (fromIntegral (sliceCpus wanted)) (\n -> shown n <> " CPUs")
        , judge "memory" (stateMemoryBytes state) (fromIntegral (sliceMemoryGiB wanted) * gib) memory
        , judge "task" (stateTasks state) (fromIntegral (sliceTasks wanted)) (\n -> shown n <> " tasks")
        ]
    asked =
      "each must be set, at most "
        <> T.pack (show (sliceCpus wanted))
        <> " CPUs, "
        <> T.pack (show (sliceMemoryGiB wanted))
        <> "G and "
        <> T.pack (show (sliceTasks wanted))
        <> " tasks"
    judge name limit most describe = case limit of
      Unlimited -> (False, "no " <> name <> " limit")
      Unreadable -> (False, "a " <> name <> " limit that could not be read")
      Limited n -> (n <= most, describe n)
    memory bytes = fromMaybe (shown bytes <> " bytes") (wholeGib bytes)
    wholeGib bytes =
      let whole = fromIntegral (round (bytes / gib) :: Integer)
       in if whole * gib == bytes then Just (shown whole <> "G") else Nothing
    gib = 1073741824 :: Double

-- | A number without a trailing @.0@.
shown :: Double -> Text
shown n
  | fromIntegral whole == n = T.pack (show whole)
  | otherwise = T.pack (show n)
  where
    whole = round n :: Integer
