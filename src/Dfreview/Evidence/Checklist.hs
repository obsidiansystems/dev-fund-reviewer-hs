-- | @criteria/evidence-checklist.json@: the questions reviewers ask of a
-- delivery report, by the kind of milestone the criteria say it delivers.
-- The file is the policy; this module reads it and nothing else may write
-- it. The names the items use are in "Dfreview.Evidence.Checklist.Words";
-- a name the file spells wrong stops the load, so the policy cannot go
-- silent by a typo.
module Dfreview.Evidence.Checklist
  ( -- * What the milestone delivers
    Scope (..)
  , scopeHolds

    -- * The file
  , Checklist (..)
  , ChecklistItem (..)
  , loadChecklist
  ) where

import Data.Aeson (FromJSON (..), ToJSON (..), eitherDecodeStrict', genericToJSON, object, withObject, withText, (.!=), (.:), (.:?), (.=))
import Data.Bifunctor (first)
import Data.ByteString qualified as BS
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Evidence.Checklist.Words (Condition, Kind, Signal, kindOfName)
import Dfreview.Json (recordOptions)
import GHC.Generics (Generic)
import System.IO.Error (isDoesNotExistError, tryIOError)

-- | The kinds an item's @applies_to@ names: @all@ names every kind, the
-- other names name one.
data Scope
  = -- | Asked of every delivery.
    All
  | -- | Asked of a milestone that delivers this.
    Of Kind
  deriving stock (Eq, Ord, Show, Generic)

instance ToJSON Scope where
  toJSON = \case
    All -> "all"
    Of kind -> toJSON kind

instance FromJSON Scope where
  parseJSON = withText "Scope" $ \name ->
    if T.toLower name == "all"
      then pure All
      else either (fail . T.unpack) (pure . Of) (kindOfName name)

-- | Whether the item is asked of a milestone that delivers these kinds.
scopeHolds :: Set Kind -> Scope -> Bool
scopeHolds kinds = \case
  All -> True
  Of kind -> Set.member kind kinds

-- | One question of the checklist: what the report must give for it to be
-- answered, what a missing one stops, and which signal says whether the
-- report gives it. The file's other fields (@asked_in@, @examples@,
-- @sources@) are for people, and the code reads none of them.
data ChecklistItem = ChecklistItem
  { itemId :: Text
  -- ^ @EC-G1@, @EC-04@.
  , itemTitle :: Text
  , itemWhen :: Text
  -- ^ In one line, when the item is asked.
  , itemAppliesTo :: [Scope]
  , itemTrigger :: Maybe Condition
  -- ^ Asked only when this condition holds on the milestone. 'Nothing' is
  -- always.
  , itemBlocks :: Condition
  -- ^ Whether a miss of the item stops the review of this milestone.
  , itemAsk :: Text
  -- ^ What the grantee is asked to add, when the item is missing.
  , itemPresentIf :: [Signal]
  , itemNotMissingIf :: [Text]
  -- ^ What is no miss of the item, in the checklist's words.
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON ChecklistItem where
  toJSON item =
    object
      [ "id" .= itemId item
      , "title" .= itemTitle item
      , "when" .= itemWhen item
      , "applies_to" .= itemAppliesTo item
      , "trigger" .= itemTrigger item
      , "blocks" .= itemBlocks item
      , "ask" .= itemAsk item
      , "present_if" .= itemPresentIf item
      , "not_missing_if" .= itemNotMissingIf item
      ]

instance FromJSON ChecklistItem where
  parseJSON = withObject "ChecklistItem" $ \o -> do
    ident <- o .: "id"
    title <- o .: "title"
    when' <- o .: "when"
    appliesTo <- o .: "applies_to"
    trigger <- o .:? "trigger"
    blocks <- o .: "blocks"
    ask <- o .: "ask"
    presentIf <- o .: "present_if"
    -- the checklist in an older run's checks does not hold it
    notMissingIf <- o .:? "not_missing_if" .!= []
    pure
      ChecklistItem
        { itemId = ident
        , itemTitle = title
        , itemWhen = when'
        , itemAppliesTo = appliesTo
        , itemTrigger = trigger
        , itemBlocks = blocks
        , itemAsk = ask
        , itemPresentIf = presentIf
        , itemNotMissingIf = notMissingIf
        }

-- | The whole checklist file.
data Checklist = Checklist
  { checklistVersion :: Text
  , checklistNote :: Text
  , checklistItems :: [ChecklistItem]
  }
  deriving stock (Eq, Show, Generic)

instance ToJSON Checklist where toJSON = genericToJSON (recordOptions "checklist")

instance FromJSON Checklist where
  parseJSON = withObject "Checklist" $ \o -> do
    version <- o .: "version"
    note <- o .: "note"
    items <- o .: "items"
    pure Checklist{checklistVersion = version, checklistNote = note, checklistItems = items}

-- | Read @criteria/evidence-checklist.json@. Every name in an
-- @applies_to@, a @present_if@, a @trigger@ and a @blocks@ is read by
-- name, so a name the code does not know is the parse's failure; the ids
-- are checked to be distinct, so an item can never be read for another.
loadChecklist :: FilePath -> IO (Either Text Checklist)
loadChecklist path = do
  outcome <- tryIOError (BS.readFile path)
  pure $ case outcome of
    Left why
      | isDoesNotExistError why -> Left ("no checklist file at " <> T.pack path)
      | otherwise -> Left ("the checklist file could not be read: " <> T.pack (show why))
    Right bytes -> case eitherDecodeStrict' bytes of
      Left err -> Left ("criteria/evidence-checklist.json: " <> T.pack err)
      Right list -> first ("criteria/evidence-checklist.json: " <>) (checkNames list)

-- | The ids must be distinct, so an item can never be read for another.
checkNames :: Checklist -> Either Text Checklist
checkNames list = case firstDuplicate (map itemId (checklistItems list)) of
  Just dup -> Left ("two items named " <> dup)
  Nothing -> Right list

firstDuplicate :: Ord a => [a] -> Maybe a
firstDuplicate = go Set.empty
  where
    go _ [] = Nothing
    go seen (x : xs)
      | Set.member x seen = Just x
      | otherwise = go (Set.insert x seen) xs
