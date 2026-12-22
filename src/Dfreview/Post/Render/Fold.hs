-- | A fold: lines of the comment that GitHub shows only when a reader
-- opens them.
module Dfreview.Post.Render.Fold (folded) where

import Data.Text (Text)

-- | The lines in a fold under this title. The blank lines beside the tags
-- let GitHub read what stands between them as Markdown.
folded :: Text -> [Text] -> [Text]
folded title inside = ["<details><summary>" <> title <> "</summary>", ""] <> inside <> ["", "</details>", ""]
