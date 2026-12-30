-- | The tags of HTML: which of them the rules read alike, and how a browser
-- pairs them.
module Dfreview.Markdown.Tags
  ( paired
  , attributeOf
  , headingLevels
  , codeTags
  , struckTags
  , tableParts
  , cellTags
  , recordingTags
  , blockTags
  , markWords
  , openingMark
  ) where

import Data.List (find)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, regex)
import Text.HTML.TagSoup (Attribute, Tag (..))

-- | The tags as a browser pairs them. A closing one that closes none, or one
-- outside its table, is left out, since it would take the elements around it
-- apart, but that of a break is a break, and that of a paragraph an empty
-- one. An item, a cell or a row may go without its own, which is put in, and
-- so is the row of a cell that stands in none.
paired :: [Tag Text] -> [Tag Text]
paired = go []
  where
    -- the names of the open tags are given with the innermost first
    go open = \case
      [] -> closing open
      TagOpen "br" attributes : TagClose "br" : rest -> TagOpen "br" attributes : go open rest
      TagClose "br" : rest -> TagOpen "br" [] : go open rest
      tag@(TagOpen name _) : rest ->
        let (ended, outer) = endedBy name open
            row = ["tr" | name `elem` cellTags, lacksRow outer]
         in closing ended <> map (`TagOpen` []) row <> (tag : go (name : row <> outer) rest)
      tag@(TagClose name) : rest
        | (inner, _ : outer) <- break (== name) open
        , "table" `notElem` inner ->
            closing inner <> (tag : go outer rest)
        | name == "p" -> TagOpen "p" [] : tag : go open rest
        | otherwise -> go open rest
      tag : rest -> tag : go open rest
    closing names = [TagClose name | name <- names, isJust (lookup name endings)]

-- | The open tags that one of this name ends where it opens, the innermost
-- first, and those that stay open. It ends none outside its own list or
-- table.
endedBy :: Text -> [Text] -> ([Text], [Text])
endedBy name open
  | Just ended <- lookup name endings
  , (inner, tag : outer) <- break (`elem` ("ul" : "ol" : "table" : ended)) open
  , tag `elem` ended =
      (inner <> [tag], outer)
  | otherwise = ([], open)

-- | Whether a cell that opens inside these tags, the innermost first, stands
-- right in a table or in a part of one, and not in a row.
lacksRow :: [Text] -> Bool
lacksRow = maybe False (/= "tr") . find (`elem` ("tr" : "table" : tableParts))

-- | The value of an attribute, without the blanks around it.
attributeOf :: Text -> [Attribute Text] -> Maybe Text
attributeOf name = fmap T.strip . lookup name

-- | Each tag of a heading, with its level.
headingLevels :: [(Text, Int)]
headingLevels = zip ["h1", "h2", "h3", "h4", "h5", "h6"] [1 ..]

-- | The tags of code inside a line.
codeTags :: [Text]
codeTags = ["code", "kbd", "samp", "tt"]

-- | The tags of text that is struck out.
struckTags :: [Text]
struckTags = ["del", "s", "strike"]

-- | The parts of a table that hold its rows.
tableParts :: [Text]
tableParts = ["thead", "tbody", "tfoot"]

-- | The tags of a cell of a table.
cellTags :: [Text]
cellTags = ["td", "th"]

-- | The tags that go without a closing one, each with those that it ends
-- where it opens: an item ends the item before it, a cell the cell, and a row
-- or a part of a table the row. A block of code ends none, but it stays open
-- where a blank line ends the HTML around it.
endings :: [(Text, [Text])]
endings = ("li", ["li"]) : ("pre", []) : [(name, cellTags) | name <- cellTags] <> [(name, ["tr"]) | name <- "tr" : tableParts]

-- | The tags that play a recording, which Markdown shows by its address
-- alone on a line.
recordingTags :: [Text]
recordingTags = ["video", "source", "iframe"]

-- | The tags that start or end a line of what a reader sees.
blockTags :: [Text]
blockTags =
  T.words
    "address article aside blockquote body br caption center dd details div dl dt fieldset figcaption figure footer form \
    \h1 h2 h3 h4 h5 h6 header hr html li main nav ol p pre section summary table tbody td tfoot th thead title tr ul"

-- | The words that stand after the "<" in a mark of a template.
markWords :: Text
markWords = "(?:FILL|TODO|TBD|TBA)\\b"

-- | The "<" of a mark that can open an HTML tag: the one before one of these
-- words, with a backslash or without, and the third of "<<<".
openingMark :: Regex
openingMark = regex ("\\\\?<(?=" <> markWords <> ")|(?<=<<)<")
