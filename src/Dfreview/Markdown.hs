-- | STUB: signatures are the contract; the owner replaces the bodies.
module Dfreview.Markdown
  ( Link (..), links
  , Heading (..), headings
  , Row (..), Table (..), tables
  , Item (..), listItems
  , codeSpans, codeBlocks
  , plain, ownText
  , Hidden (..), hidden, visible
  , fields, mentions
  ) where

import Data.Text (Text)

-- | A link a reader can follow: a Markdown link, an autolink or a bare
-- address. Images and addresses inside code are left out.
data Link = Link {linkUrl :: Text, linkLabel :: Text, linkLine :: Int}
  deriving stock (Eq, Show)

links :: Text -> [Link]
links = error "stub"

data Heading = Heading {headingLevel :: Int, headingText :: Text, headingLine :: Int}
  deriving stock (Eq, Show)

headings :: Text -> [Heading]
headings = error "stub"

data Row = Row {rowCells :: [Text], rowLine :: Int}
  deriving stock (Eq, Show)

-- | A table: the plain text of its header cells and of each row's cells.
data Table = Table {tableHeader :: [Text], tableRows :: [Row]}
  deriving stock (Eq, Show)

tables :: Text -> [Table]
tables = error "stub"

-- | A list item: the plain text of its own paragraphs, and the items nested under it.
data Item = Item {itemText :: Text, itemLine :: Int, itemChildren :: [Item]}
  deriving stock (Eq, Show)

-- | The top-level items of every list, in document order.
listItems :: Text -> [Item]
listItems = error "stub"

-- | Each inline code span, with its line.
codeSpans :: Text -> [(Int, Text)]
codeSpans = error "stub"

-- | Each fenced or indented code block, with its first line.
codeBlocks :: Text -> [(Int, Text)]
codeBlocks = error "stub"

-- | What a reader sees of a piece of Markdown: no emphasis marks, a link's label for the link.
plain :: Text -> Text
plain = error "stub"

-- | A comment without the blocks it quotes from others ("> ..."), keeping line numbers.
ownText :: Text -> Text
ownText = error "stub"

-- | Text a reader does not see.
data Hidden = Hidden {hiddenLine :: Int, hiddenWhat :: Text}
  deriving stock (Eq, Show)

-- | HTML comments, and zero-width, bidirectional-control and Unicode tag characters.
hidden :: Text -> [Hidden]
hidden = error "stub"

-- | The text with what 'hidden' finds blanked out, keeping line numbers. Models are shown only this.
visible :: Text -> Text
visible = error "stub"

-- | Labelled values: @**Champion:** x@ lines and two-cell table rows @| **Champion** | x |@.
fields :: Text -> [(Text, Text)]
fields = error "stub"

-- | The logins mentioned as @\@login@ outside code.
mentions :: Text -> [Text]
mentions = error "stub"
