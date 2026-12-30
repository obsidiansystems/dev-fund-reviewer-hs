-- | The criteria of a table: the cells of its deliverables and acceptance
-- columns, and with a deliverable what its row says of it.
module Dfreview.Spec.Tables (tableDrafts) where

import Data.Char (isAlphaNum, isSpace)
import Data.List (unsnoc)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Spec.Draft (Draft, stated)
import Dfreview.Spec.Labels (columnKind, describesRow)
import Dfreview.Spec.Sentences (sentences)
import Dfreview.Types.Milestone (CriterionKind (..))

-- | The criteria of a table's rows, or of the one row on the given line.
--
-- A cell is read in the parts that its @\<br>@ tags divide it into. A part
-- that starts with a list marker is one criterion. Any other part gives a
-- criterion for each of its sentences, so @1. X. 2. Y.@ in one cell is two
-- criteria, and the bare @1.@ is not kept, since it names nothing.
tableDrafts :: Md.Table -> Maybe Int -> [Draft]
tableDrafts table onlyRow =
  [ stated kind text (Md.rowLine row)
  | row <- Md.tableRows table
  , maybe True (== Md.rowLine row) onlyRow
  , (index, kind) <- columns
  , text <- textsOf row index kind
  ]
  where
    headers = zip [0 :: Int ..] (Md.tableHeader table)
    columns = [(index, kind) | (index, header) <- headers, Just kind <- [columnKind header]]
    descriptions = [index | (index, header) <- headers, describesRow header]
    partsAt row index = fromMaybe [] (listToMaybe (drop index (Md.rowParts row)))
    textsOf row index kind
      | kind == Deliverable = describedBy (concatMap (partsAt row) descriptions) texts
      | otherwise = texts
      where
        texts = concatMap criteriaOf (partsAt row index)
    criteriaOf part = maybe (sentences part) pure (marked (Md.seenText part))

-- | The deliverables of a cell, with the parts of the row's description
-- joined to the last one by semicolons in place of their full stops. A part
-- with no letter or digit, such as a dash, is left out.
describedBy :: [Md.Seen] -> [Text] -> [Text]
describedBy description deliverables = case (unsnoc deliverables, filter (T.any isAlphaNum) said) of
  (Just (before, final), parts@(_ : _)) -> before <> [T.intercalate "; " (map (T.dropWhileEnd (== '.')) (final : parts))]
  _ -> deliverables
  where
    said = [fromMaybe text (marked text) | text <- map Md.seenText description]

-- | The text after a list marker that a part of a cell starts with.
marked :: Text -> Maybe Text
marked part = case T.uncons (T.stripStart part) of
  Just (marker, rest)
    | marker `elem` ("-*•" :: String)
    , Just (blank, _) <- T.uncons rest
    , isSpace blank ->
        Just (T.strip rest)
  _ -> Nothing
