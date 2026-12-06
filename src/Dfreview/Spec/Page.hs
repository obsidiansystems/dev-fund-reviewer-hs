-- | A proposal file or an issue body as the reader of criteria looks things
-- up in it: by line, and by the blocks that Markdown makes of it.
--
-- The text is parsed once, when the page is made. Every question the
-- modules of @Dfreview.Spec@ ask of a text is then answered from the page,
-- so reading a milestone's criteria costs one parse however many of those
-- modules take part.
module Dfreview.Spec.Page
  ( Page (..)
  , pageOf
  , lineAt
  , lastContentLine
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Vector (Vector)
import Data.Vector qualified as V
import Dfreview.Markdown qualified as Md
import Dfreview.Text (linesOf)

-- | A text and the blocks of it.
data Page = Page
  { pageLines :: Vector Text
  -- ^ The lines in order. Line 1 is at index 0.
  , pageHeadings :: Map Int Md.Heading
  -- ^ Each heading, under the line it is on.
  , pageItems :: [Md.Item]
  -- ^ The top-level items of every list, in order.
  , pageTables :: [Md.Table]
  -- ^ Every table, in order.
  , pageParagraphs :: [(Int, Int)]
  -- ^ The first and last line of each paragraph that is in no list, quote
  -- or table.
  }

-- | Parse a text.
pageOf :: Text -> Page
pageOf text =
  Page
    { pageLines = V.fromList (linesOf text)
    , pageHeadings = Map.fromList [(Md.headingLine h, h) | h <- Md.outlineHeadings blocks]
    , pageItems = Md.outlineItems blocks
    , pageTables = Md.outlineTables blocks
    , pageParagraphs = Md.outlineParagraphs blocks
    }
  where
    blocks = Md.outline text

-- | A line by its number, counted from 1. It is empty when the page has
-- no such line.
lineAt :: Page -> Int -> Text
lineAt page n = fromMaybe "" (pageLines page V.!? (n - 1))

-- | The number of the last line that holds more than blanks, or 0 when
-- every line is blank.
lastContentLine :: Page -> Int
lastContentLine page = maybe 0 (+ 1) (V.findIndexR (not . T.null . T.strip) (pageLines page))
