-- | The digests that make a run idempotent and a posted line citable.
--
-- A text is first reduced to what changes its meaning ('normalize'): line
-- endings, invisible characters, trailing spaces and runs of blank lines are
-- not part of it. The report hash is then the digest of a fixed JSON shape,
-- so that a review of an unchanged issue and report can be skipped. A line
-- id names one posted line for a @/wrong@ mark.
module Dfreview.Fingerprint (normalize, reportHash, lineId) where

import Data.Aeson (object, (.=))
import Data.List (sortOn)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Json (canonicalJson, sha256Hex)
import Dfreview.Markdown (ownText)
import Dfreview.Regex (regex, replaceAll)
import Dfreview.Types.Milestone (ReportComment (..))

-- | A text without what does not change its meaning: line endings, invisible characters, trailing spaces, runs of blank lines.
normalize :: Text -> Text
normalize =
  T.strip
    . collapseBlankLines
    . T.intercalate "\n"
    . map (T.dropWhileEnd isTrailingSpace)
    . T.splitOn "\n"
    . T.filter (not . isDropped)
    . T.replace "\r\n" "\n"

-- | Lines of four or more newlines become two, as the owner of the hash
-- contract set it.
collapseBlankLines :: Text -> Text
collapseBlankLines = replaceAll (regex "\n{4,}") "\n\n"

isTrailingSpace :: Char -> Bool
isTrailingSpace c = c == ' ' || c == '\t'

-- | Controls, zero-width and bidirectional controls, and Unicode tag
-- characters: none of them changes what a text says.
isDropped :: Char -> Bool
isDropped c =
  (c >= '\x00' && c <= '\x08')
    || (c >= '\x0B' && c <= '\x1F')
    || c == '\x7F'
    || c == '\x061C'
    || (c >= '\x200B' && c <= '\x200F')
    || (c >= '\x202A' && c <= '\x202E')
    || (c >= '\x2060' && c <= '\x2064')
    || (c >= '\x2066' && c <= '\x2069')
    || c == '\xFEFF'
    || (c >= '\xE0000' && c <= '\xE007F')

-- | The hash of what a review reads of an issue: its number, its body and
-- its delivery comments (without the text they quote).
reportHash :: Int -> Text -> [ReportComment] -> Text
reportHash issue issueBody reports = sha256Hex (canonicalJson value)
  where
    value =
      object
        [ "v" .= (1 :: Int)
        , "issue" .= issue
        , "spec" .= hashText (normalize issueBody)
        , "reports" .= [reportEntry report | report <- sortOn reportId reports]
        ]
    reportEntry report =
      object
        [ "id" .= reportId report
        , "sha256" .= hashText (normalize (ownText (reportBody report)))
        ]

hashText :: Text -> Text
hashText = sha256Hex . TE.encodeUtf8

-- | The six hex characters that name a posted line for a @/wrong@ mark: issue, kind (@verdict@, @gate@, @evidence@, @run@), key.
lineId :: Int -> Text -> Text -> Text
lineId issue kind key =
  T.take 6 (sha256Hex (TE.encodeUtf8 (T.intercalate "|" ["v1", T.pack (show issue), kind, key])))
