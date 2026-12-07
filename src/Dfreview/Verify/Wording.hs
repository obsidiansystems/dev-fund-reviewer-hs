-- | A sentence the bot may post. It is one plain sentence: no links, no
-- mentions, no Markdown or HTML, no word that praises the work and no word
-- that tells the committee how to decide. Words between single backquotes
-- are a name or a template, and are read as such.
--
-- A word must not get past these checks by how it is spelled. The checks
-- therefore read the sentence as a reader sees it ('readAs'): full-width
-- and other compatibility letters as plain ones, with accents and
-- invisible characters dropped. A sentence that then still holds a letter
-- or digit outside ASCII is refused. That covers every letter of another
-- alphabet that looks like a Latin one, without a list of them.
module Dfreview.Verify.Wording (checkSentence) where

import Data.Char (isAlphaNum, isAscii)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, firstMatch, regexI, replaceAll)
import Dfreview.Text.Letters (readAs)

-- | Whether a sentence may be posted, or the sentence that tells the model
-- what to write instead.
checkSentence :: Text -> Either Text ()
checkSentence text
  | T.null (T.strip text) = Left "write one plain sentence that says what was found"
  | T.length text > 200 = Left "keep the sentence to at most 200 characters"
  | Just letter <- T.find (\c -> isAlphaNum c && not (isAscii c)) plain =
      Left ("write the sentence in plain English letters; \"" <> T.singleton letter <> "\" is not one, and a name that needs it goes between backquotes")
  | Just mark <- firstMatch markup plain = Left (markupRefusal mark)
  | Just word <- firstMatch quality plain = Left ("the word \"" <> word <> "\" praises the work: say what was found")
  | Just word <- firstMatch advice plain = Left ("\"" <> word <> "\" tells the committee how to decide: say what happened, or what a source says")
  | Just word <- firstMatch recommendation plain = Left ("\"" <> word <> "\" is a recommendation: say what happened, or what a source says")
  | otherwise = Right ()
  where
    plain = readAs (replaceAll codeSpan " " text)

-- | A link, an @mention, a Markdown link or HTML.
markup :: Regex
markup = regexI "https?://|www\\.|(?:^|[^A-Za-z0-9_])@[A-Za-z0-9][A-Za-z0-9-]*|\\]\\([^)]*\\)|<[A-Za-z/!][^>]*>"

-- | A word that says how good the work is.
quality :: Regex
quality = regexI "\\b(robust|comprehensive|solid|well[- ]structured|high[- ]quality|production[- ]ready|seamless(?:ly)?|impressive|likely|excellent|great|thorough(?:ly)?)\\b"

-- | A decision word in a frame that advises: after a modal, or "ready to".
advice :: Regex
advice =
  regexI
    ( "\\b(?:can|cannot|could|may|must|should|will|needs? to|ready to)\\b"
        <> "(?:\\s+\\w+){0,3}?\\s+"
        <> decisionWord
    )

-- | A first-person recommendation, which is no plain statement of fact.
recommendation :: Regex
recommendation = regexI "\\brecommend(?:s|ed|ing|ation|ations)?\\b"

decisionWord :: Text
decisionWord =
  "(?:accept(?:s|ed|ing|ance|ances)?|approv(?:e|es|ed|ing|al|als)"
    <> "|reject(?:s|ed|ing|ion|ions)?|merg(?:e|es|ed|ing|er|ers)?"
    <> "|pay(?:s|ing|ment|ments)?|paid|fund(?:s|ed|ing)?"
    <> "|grant(?:s|ed|ing)?|award(?:s|ed|ing)?"
    <> "|endors(?:e|es|ed|ing|ement|ements)?|ratif(?:y|ies|ied|ication)?"
    <> "|vot(?:e|es|ed|ing)?|sign[- ]?off(?:s|ed)?|green[- ]?light(?:s|ed|ing)?|lit"
    <> "|clos(?:e|es|ed|ing)|releas(?:e|es|ed|ing))\\b"

-- | A span between single backquotes on one line.
codeSpan :: Regex
codeSpan = regexI "`[^`\\n]*`"

markupRefusal :: Text -> Text
markupRefusal mark
  | "http" `T.isPrefixOf` T.toLower mark || "www." `T.isPrefixOf` T.toLower mark =
      "do not link: say what the page says, and let the claim beside the sentence carry the address"
  | "@" `T.isInfixOf` mark = "do not mention anyone: write the sentence without an @mention"
  | otherwise = "do not use Markdown or HTML: write one plain sentence"
