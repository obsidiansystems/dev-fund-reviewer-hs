-- | The ending of one sentence: a full stop, when the words do not end
-- with one. A sentence of the model or of a check is posted with its stop.
module Dfreview.Post.Render.Sentence (sentence) where

import Data.Text (Text)
import Data.Text qualified as T

-- | The text with a full stop added, unless it ends with one or with
-- another mark of a sentence's end.
sentence :: Text -> Text
sentence text
  | T.null trimmed = trimmed
  | T.last trimmed `elem` (".!?" :: String) = trimmed
  | otherwise = trimmed <> "."
  where
    trimmed = T.strip text
