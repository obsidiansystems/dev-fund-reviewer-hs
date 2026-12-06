-- | The criteria of a table: the cells of its deliverables and acceptance
-- columns.
module Dfreview.Spec.Tables (tableDrafts) where

import Data.Char (isSpace)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Spec.Draft (Draft, stated)
import Dfreview.Spec.Labels (columnKind)
import Dfreview.Spec.Sentences (sentences)

-- | The criteria of a table's rows, or of the one row on the given line.
--
-- A cell is read in the parts that its @\<br>@ tags divide it into. A part
-- that starts with a list marker is one criterion. Any other part gives a
-- criterion for each of its sentences, so @1. X. 2. Y.@ in one cell is two
-- criteria, and the bare @1.@ is too short to be kept.
tableDrafts :: Md.Table -> Maybe Int -> [Draft]
tableDrafts table onlyRow =
  [ made
  | row <- Md.tableRows table
  , maybe True (== Md.rowLine row) onlyRow
  , (index, kind) <- columns
  , part <- fromMaybe [] (listToMaybe (drop index (Md.rowParts row)))
  , made <- case marked (Md.seenText part) of
      Just text -> [stated kind text (Md.rowLine row)]
      Nothing -> [stated kind sentence (Md.rowLine row) | sentence <- sentences part]
  ]
  where
    columns = [(index, kind) | (index, header) <- zip [0 :: Int ..] (Md.tableHeader table), Just kind <- [columnKind header]]

-- | The text after a list marker that a part of a cell starts with.
marked :: Text -> Maybe Text
marked part = case T.uncons (T.stripStart part) of
  Just (marker, rest)
    | marker `elem` ("-*•" :: String)
    , Just (blank, _) <- T.uncons rest
    , isSpace blank ->
        Just (T.strip rest)
  _ -> Nothing
