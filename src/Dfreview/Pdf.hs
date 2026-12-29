-- | The words of a PDF, such as the report of an audit: the text of its
-- pages in their order, read with the @pdf-toolbox-document@ package. What
-- stands in a picture is not read.
--
-- The file is the team's or comes from the web, and the job that reads it
-- holds the model's key, so nothing about it is trusted:
--
-- * The reading ends after a time, also when an object leads to itself.
-- * Each part of the page tree is read once, so pages that refer to each
--   other in a circle come to an end.
-- * The memory that the reading asks for is counted, first for the list of
--   the pages and then for each page anew, and of a page only its text is
--   kept. A stream that unpacks to gigabytes ends the reading, not the job.
-- * A file with more text than the limit, or with a page that cannot be
--   read, is refused whole, so that no reader takes a part of it for all.
-- * What the package throws becomes a sentence of this module, since its own
--   words can hold bytes of the file.
module Dfreview.Pdf
  ( PdfLimits (..)
  , pdfLimits
  , isPdf
  , isPdfPath
  , pdfText
  ) where

import Control.Exception (AllocationLimitExceeded (..), SomeException, evaluate, finally, fromException, try)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.Int (Int64)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Text (plural, squashedLines)
import Pdf.Document.Catalog (catalogPageNode)
import Pdf.Document.Document (documentCatalog)
import Pdf.Document.Page (Page, pageExtractText)
import Pdf.Document.PageNode (PageTree (..), loadPageNode, pageNodeKids)
import Pdf.Document.Pdf (Pdf, defaultUserPassword, disableCache, document, fromBytes, isEncrypted, setUserPassword)
import System.Mem (disableAllocationLimit, enableAllocationLimit, setAllocationCounter)
import System.Timeout (timeout)

-- | How much the reading of one PDF may take.
data PdfLimits = PdfLimits
  { pdfSeconds :: Int
  -- ^ The time for the whole file.
  , pdfMemory :: Int64
  -- ^ The bytes of memory that finding the pages may ask for in all, and
  -- then each page.
  , pdfCharacters :: Int
  -- ^ The characters of all pages together.
  }

-- | The limits of a review. A report of 39 pages takes a tenth of a second and
-- has 71 thousand characters.
pdfLimits :: PdfLimits
pdfLimits = PdfLimits{pdfSeconds = 30, pdfMemory = 1024 * 1024 * 1024, pdfCharacters = 2_000_000}

-- | Whether a file is a PDF, by its first bytes.
isPdf :: ByteString -> Bool
isPdf = BS.isPrefixOf "%PDF-"

-- | Whether GitHub shows the file at this path as a PDF, which it tells by
-- the ending.
isPdfPath :: Text -> Bool
isPdfPath = T.isSuffixOf ".pdf" . T.toLower

-- | The text of a PDF's pages, without blank lines, or why there is none to
-- read.
pdfText :: PdfLimits -> ByteString -> IO (Either Text Text)
pdfText limits bytes = do
  outcome <- try (timeout (seconds * 1_000_000) (counted (readPdf limits bytes)))
  pure $ case outcome of
    Right (Just answer) -> answer
    Right Nothing -> Left ("the PDF could not be read within " <> plural seconds "second")
    Left (problem :: SomeException)
      | Just AllocationLimitExceeded <- fromException problem -> Left "reading the PDF takes more memory than the review gives it"
      | otherwise -> Left "the PDF is damaged, or written in a way that the review cannot read"
  where
    seconds = pdfSeconds limits
    -- a counter below zero has reached the limit, so it is set first
    counted reading =
      (setAllocationCounter (pdfMemory limits) >> enableAllocationLimit >> reading) `finally` disableAllocationLimit

-- | Open a PDF, with the empty password when it has one, and read its pages.
-- Nothing that the package read for one page is kept for the next.
readPdf :: PdfLimits -> ByteString -> IO (Either Text Text)
readPdf limits bytes = do
  pdf <- fromBytes bytes
  disableCache pdf
  locked <- isEncrypted pdf
  opened <- if locked then setUserPassword pdf defaultUserPassword else pure True
  if opened
    then pagesOf pdf >>= textOf limits
    else pure (Left "the PDF asks for a password")

-- | The pages of a PDF in their order, each part of the page tree once.
pagesOf :: Pdf -> IO [Page]
pagesOf pdf = document pdf >>= documentCatalog >>= catalogPageNode >>= pageNodeKids >>= go Set.empty
  where
    go _ [] = pure []
    go seen (part : rest)
      | Set.member part seen = go seen rest
      | otherwise =
          loadPageNode pdf part >>= \case
            PageTreeLeaf page -> (page :) <$> onward rest
            PageTreeNode node -> pageNodeKids node >>= onward . (<> rest)
      where
        onward = go (Set.insert part seen)

-- | The text of the pages, up to the limit of characters.
textOf :: PdfLimits -> [Page] -> IO (Either Text Text)
textOf limits = go (pdfCharacters limits) []
  where
    go _ texts [] = pure $ case reverse (filter (not . T.null) texts) of
      [] -> Left "the PDF holds no text that the review can read, as when its pages are pictures"
      found -> Right (T.intercalate "\n" found)
    go room texts (page : rest) = do
      setAllocationCounter (pdfMemory limits)
      -- a page of one word gives a slice, which would keep the whole page
      text <- evaluate . T.copy . squashedLines =<< pageExtractText page
      let left = room - T.length text
      if left < 0
        then pure (Left "the PDF holds more text than the review reads")
        else go left (text : texts) rest
