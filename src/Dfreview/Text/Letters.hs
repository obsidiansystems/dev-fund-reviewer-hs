-- | A text in the letters a reader sees, for comparing words that may be
-- spelled with look-alike characters. This is its own module so that only
-- the modules that compare such words depend on the Unicode tables; the
-- writer does not.
module Dfreview.Text.Letters (readAs) where

import Data.Char (GeneralCategory (..), generalCategory)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Normalize (NormalizationMode (NFKD), normalize)

-- | A text as a reader sees it. Unicode's compatibility decomposition
-- turns a full-width, mathematical or ligature letter into the plain
-- letter it shows, and splits an accented letter into the letter and its
-- accent. Accents and other combining marks are then dropped, and so are
-- the format characters that show nothing, such as a zero-width space or
-- a soft hyphen.
readAs :: Text -> Text
readAs = T.filter shown . normalize NFKD
  where
    shown c = generalCategory c `notElem` [NonSpacingMark, SpacingCombiningMark, EnclosingMark, Format]
