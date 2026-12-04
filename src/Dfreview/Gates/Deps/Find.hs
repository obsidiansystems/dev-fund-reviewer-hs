-- | Finding dependency references in text: prior milestones and PR links.
--
-- The gate reads the proposal's section, the issue body and the delivery
-- report as plain text; these pure functions pick the references out of
-- it. They take the gate's compiled settings and decide nothing, so the
-- gate can find references the same way in a test and in a run.
module Dfreview.Gates.Deps.Find
  ( findPriorRefs
  , findLinkedPrs
  ) where

import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Gates.Deps.Types (DepsSettings (..), PriorRef (..))
import Dfreview.Regex (matches, namedCaptures)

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

-- | Every PR address in the given texts, each with whether its own line is
-- a line about merging or upstream work. A text is one line per element.
findLinkedPrs :: DepsSettings -> [Text] -> [(Text, Text, Int, Bool)]
findLinkedPrs settings lines' = concatMap fromLine (zip lines' [1 :: Int ..])
  where
    fromLine (line, _) =
      [ (owner, repo, number, onCriterionLine)
      | caps <- maybeToList (namedCaptures (depsPrLink settings) line)
      , Just owner <- [Map.lookup "owner" caps]
      , Just repo <- [Map.lookup "repo" caps]
      , Just numberText <- [Map.lookup "n" caps]
      , (number, _) : _ <- [reads (T.unpack numberText) :: [(Int, String)]]
      , let onCriterionLine = matches (depsCriterionLine settings) line
      ]
