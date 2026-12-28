-- | A fold of the comment, whose lines GitHub shows only when a reader
-- opens it, and the count that a title gives of the lines under it.
module Dfreview.Post.Render.Fold (folded, counted) where

import Data.Text (Text)
import Data.Text qualified as T

-- | The lines in a fold under this title, or nothing when there are none.
-- The blank lines beside the tags let GitHub read what stands between them
-- as Markdown.
folded :: Text -> [Text] -> [Text]
folded _ [] = []
folded title inside = ["<details><summary>" <> title <> "</summary>", ""] <> inside <> ["", "</details>", ""]

-- | A title with the count of what stands under it: @Passed checks (3)@.
counted :: Text -> [a] -> Text
counted title items = title <> " (" <> T.pack (show (length items)) <> ")"
