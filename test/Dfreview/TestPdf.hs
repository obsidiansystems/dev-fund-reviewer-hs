-- | Small PDF files for the tests, written as the PDF standard lays them out:
-- a header, the objects, a table with the place of each, and a trailer.
module Dfreview.TestPdf (pdfOf, packedPdf, circularPdf, emptyPasswordPdf, lockedPdf) where

import Codec.Compression.Zlib qualified as Zlib
import Data.ByteString (ByteString)
import Data.ByteString.Char8 qualified as BC
import Data.ByteString.Lazy qualified as BL
import Text.Printf (printf)

-- | A PDF whose pages hold these lines of text.
pdfOf :: [[ByteString]] -> ByteString
pdfOf pages = pdfFile "" (pageObjects (zipWith const [4, 6 ..] pages) (map textContent pages))

-- | A PDF whose one page holds these lines, with its content packed, as that of
-- most PDFs is.
packedPdf :: [ByteString] -> ByteString
packedPdf rows = pdfFile "" (take 4 (pageObjects [4] [""]) <> [stream " /Filter /FlateDecode" packed])
  where
    packed = BL.toStrict (Zlib.compress (BL.fromStrict (textContent rows)))

-- | A PDF of two pages, one with the word "First" and one with "Second". The
-- part of its page tree that holds the first leads back to the root.
circularPdf :: ByteString
circularPdf = pdfFile "" (pageObjects [8, 6] (map textContent [["First"], ["Second"]]) <> [pageNode [4, 2]])

-- | A PDF with the word "Approved", enciphered for an empty password.
emptyPasswordPdf :: ByteString
emptyPasswordPdf = encipheredPdf "41a3f73e8793b9a0e2e0fe947dd338bfbb146e5bab003a4dd1aaf59ffd77c4cd"

-- | The same PDF, which the empty password does not open.
lockedPdf :: ByteString
lockedPdf = encipheredPdf (BC.replicate 64 '0')

-- | A PDF whose one page is enciphered with RC4 and the key of 40 bits that the
-- standard makes of an empty password and the entries below, with this check
-- of the password.
encipheredPdf :: ByteString -> ByteString
encipheredPdf check =
  pdfFile
    " /Encrypt 6 0 R /ID [(0123456789abcdef) (0123456789abcdef)]"
    ( pageObjects [4] ["8&\x1c%J\x9a\x16\x83\xfb\x9a\x90\xb2\x80\xf8k\xe7\x9\xd\xf2\xb4\x8a\xcs\xa4\xbb[k\xad\x90X\x8e\xdb\x3,\xb5\xafn_0"]
        <> ["<< /Filter /Standard /V 1 /R 2 /O (an owner key of thirty-two bytes) /U <" <> check <> "> /P -4 >>"]
    )

-- | A PDF of these objects, numbered from 1, with further entries for its
-- trailer.
pdfFile :: ByteString -> [ByteString] -> ByteString
pdfFile entries objects =
  BC.concat
    [ body
    , "xref\n0 " <> size <> "\n0000000000 65535 f \n"
    , foldMap place (zipWith const starts objects)
    , "trailer\n<< /Size " <> size <> " /Root 1 0 R" <> entries <> " >>\n"
    , "startxref\n" <> number (BC.length body) <> "\n%%EOF\n"
    ]
  where
    header = "%PDF-1.7\n"
    numbered = zipWith (\n object -> number n <> " 0 obj\n" <> object <> "\nendobj\n") [1 ..] objects
    body = BC.concat (header : numbered)
    starts = scanl (+) (BC.length header) (map BC.length numbered)
    place start = BC.pack (printf "%010d 00000 n \n" start)
    size = number (length objects + 1)

-- | The objects of a PDF whose pages show these contents: 1 is the catalog, 2
-- the root of the page tree with these parts, 3 the font, 4 the first page, 5
-- its content, 6 the second page and so on.
pageObjects :: [Int] -> [ByteString] -> [ByteString]
pageObjects parts contents =
  ["<< /Type /Catalog /Pages 2 0 R >>", pageNode parts, "<< /Type /Font /Subtype /Type1 /BaseFont /Helvetica >>"]
    <> concat (zipWith page [5, 7 ..] contents)
  where
    page at content =
      [ "<< /Type /Page /Parent 2 0 R /MediaBox [0 0 612 792] /Resources << /Font << /F1 3 0 R >> >> /Contents " <> reference at <> " >>"
      , stream "" content
      ]

-- | A stream of these bytes, with further entries for its dictionary.
stream :: ByteString -> ByteString -> ByteString
stream entries content = "<< /Length " <> number (BC.length content) <> entries <> " >>\nstream\n" <> content <> "\nendstream"

-- | A part of a page tree that leads to these objects.
pageNode :: [Int] -> ByteString
pageNode parts = "<< /Type /Pages /Kids [" <> BC.unwords (map reference parts) <> "] /Count " <> number (length parts) <> " >>"

-- | The content of a page with these lines, one below the other.
textContent :: [ByteString] -> ByteString
textContent rows = "BT /F1 12 Tf 72 720 Td" <> foldMap (\row -> " (" <> row <> ") Tj 0 -14 Td") rows <> " ET"

reference :: Int -> ByteString
reference n = number n <> " 0 R"

number :: Int -> ByteString
number = BC.pack . show
