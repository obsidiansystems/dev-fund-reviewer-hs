-- | Finding dependency references in text: prior milestones and PR links.
--
-- The gate reads the proposal's section, the issue body and the delivery
-- report as plain text; these pure functions pick the references out of
-- it. They take the gate's compiled settings and decide nothing, so the
-- gate can find references the same way in a test and in a run.
module Dfreview.Gates.Deps.Find
  ( findPriorRefs
  , findLinkedPrs
  , sectionRead
  ) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Maybe (isJust, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Links (closedWords)
import Dfreview.Gates.Deps.Types (DepsSettings (..), LinkedPr (..), PriorRef (..))
import Dfreview.Regex (allNamedCaptures, matches, namedCaptures)
import Dfreview.Types.Milestone (Proposal (..), ReportComment (..))

-- | Every prior milestone the given texts name, deduplicated in order of
-- appearance, skipping lines about payment. Each text comes with its
-- source, @proposal@ or @issue@.
findPriorRefs :: DepsSettings -> [(Text, Text)] -> [PriorRef]
findPriorRefs settings texts = go [] (concatMap fromText texts)
  where
    fromText (source, text) =
      [ ref
      | (_, line) <- zip [1 :: Int ..] (T.lines text)
      , not (matches (depsIgnoreLine settings) line)
      , pattern <- depsPriorPatterns settings
      , caps <- maybeToList (namedCaptures pattern line)
      , Just ref <- [refOf source line caps]
      ]
    refOf source line caps
      | Just issueNumber <- readNumber =<< Map.lookup "issue" caps =
          Just (refOfKey source line ("#" <> T.pack (show issueNumber)) (Just issueNumber) Nothing)
      | Just milestone <- Map.lookup "num" caps =
          Just (refOfKey source line ("Milestone " <> milestone) Nothing (Just milestone))
      | otherwise = Nothing
    refOfKey source line key issueNumber milestone =
      PriorRef
        { priorKey = key
        , priorQuote = T.strip line
        , priorSource = source
        , priorIssueNumber = issueNumber
        , priorMilestone = milestone
        }
    readNumber text = case reads (T.unpack (T.filter isDigit' text)) of
      (n, "") : _ -> Just n
      _ -> Nothing
    isDigit' c = c >= '0' && c <= '9'
    go _ [] = []
    go seen (x : xs)
      | any (\y -> priorKey y == priorKey x) seen = go seen xs
      | otherwise = x : go (x : seen) xs

-- | The PRs that the milestone may depend on, not read yet: each PR address
-- in a criterion or a line of the delivery report about merging, or in any of
-- them when the milestone's section was not read. An address is given once,
-- read without case. A line of the report calls a PR closed in the words that
-- MS-EVIDENCE goes by, and a criterion never does, as it was written before the
-- delivery.
findLinkedPrs :: DepsSettings -> Maybe Proposal -> [Text] -> [ReportComment] -> [LinkedPr]
findLinkedPrs settings proposal criteria reports =
  -- False goes first, so one line that does not call the PR closed decides
  nubOrdOn (T.toLower . linkedPrUrl) (sortOn linkedPrCalledClosed found)
  where
    found =
      concatMap (fromLine False) criteria
        <> concatMap (concatMap (fromLine True) . T.lines . reportBody) reports
    fromLine inReport line =
      [ LinkedPr
          { linkedPrRepo = fullName
          , linkedPrNumber = number
          , linkedPrUrl = "https://github.com/" <> fullName <> "/pull/" <> T.pack (show number)
          , linkedPrState = Nothing
          , linkedPrCalledClosed = inReport && matches closedWords line
          }
      | not (sectionRead proposal) || matches (depsCriterionLine settings) line
      , caps <- allNamedCaptures (depsPrLink settings) line
      , Just owner <- [Map.lookup "owner" caps]
      , Just repo <- [Map.lookup "repo" caps]
      , let fullName = owner <> "/" <> repo
      , Just numberText <- [Map.lookup "n" caps]
      , (number, _) : _ <- [reads (T.unpack numberText) :: [(Int, String)]]
      ]

-- | Whether the milestone's section of the proposal was read. Without it the
-- bot cannot tell which linked PRs the milestone needs, so each one counts.
sectionRead :: Maybe Proposal -> Bool
sectionRead = isJust . (proposalSection =<<)
