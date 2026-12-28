-- | A sentence the bot may post. It is one plain sentence: no links, no
-- mentions, no Markdown or HTML, no word that praises the work and no word
-- that tells the committee how to decide, such as an order to approve.
-- Words between single backquotes are a name or a template, and the lists
-- of words read them as such. A span with a blank holds words, though,
-- since a name holds none: an order is refused there too, and its letters
-- are checked with the rest of the sentence.
--
-- A word must not get past these checks by how it is spelled. The checks
-- therefore read the sentence as a reader sees it ('readAs'): full-width
-- and other compatibility letters as plain ones, with accents and
-- invisible characters dropped. A sentence that then still holds a letter
-- or digit outside ASCII, or a character that the comment leaves out,
-- other than in a name between backquotes, is refused. That covers every
-- letter of another alphabet that looks like a Latin one, without a list
-- of them.
--
-- The words the model chose for a claim's source are no sentence of the
-- bot, though the comment shows them among its sources: only the checks
-- that keep it from telling the committee how to decide hold them
-- ('checkPhrase').
module Dfreview.Verify.Wording (checkSentence, checkPhrase) where

import Data.Char (isAlphaNum, isAscii)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (isHiddenChar)
import Dfreview.Regex (Regex, captures, firstMatch, regexI, replaceAll)
import Dfreview.Text.Letters (readAs)

-- | Whether a sentence may be posted, or the sentence that tells the model
-- what to write instead.
checkSentence :: Text -> Either Text ()
checkSentence text
  | T.null (T.strip text) = Left "write one plain sentence that says what was found"
  | T.length text > 200 = Left "keep the sentence to at most 200 characters"
  | Just what <- hidingChar plain spoken =
      Left ("write the sentence in plain English letters; " <> what <> " is not one, and a name that needs it goes between backquotes, without a blank")
  | Just mark <- firstMatch markup plain = Left (markupRefusal mark)
  | Just word <- firstMatch quality plain = Left ("the word \"" <> word <> "\" praises the work: say what was found")
  | Just why <- deciding plain spoken = Left (why <> ": say what happened, or what a source says")
  | otherwise = Right ()
  where
    (plain, spoken) = readings text

-- | Whether words the model chose for a claim's source, such as the path,
-- name or tag an absence names, may stand among the comment's sources, or
-- what in them may not. They are no sentence of the bot, so neither its
-- length nor its quality words hold them, and the comment escapes links
-- and mentions wherever it shows them. But they must not tell the
-- committee how to decide, and so, as in a sentence, they hold no
-- character that could hide such a word.
checkPhrase :: Text -> Either Text ()
checkPhrase text
  | Just what <- hidingChar plain spoken =
      Left (what <> " is not a plain English letter, which only a name without a blank may hold")
  | Just why <- deciding plain spoken = Left why
  | otherwise = Right ()
  where
    (plain, spoken) = readings text

-- | A text as the checks read it, as a reader sees it ('readAs'): without
-- its spans between backquotes, for the lists of words, and without its
-- names only, for the order rule. The letter check reads both, since the
-- two may pair an odd backquote differently.
readings :: Text -> (Text, Text)
readings text = (readAs (replaceAll codeSpan " " text), readAs (replaceAll nameSpan " " text))

-- | The first character of a text, read both ways, that could hide a word
-- from the checks, as a refusal names it: a letter or digit outside ASCII
-- between quotes, or one that the comment leaves out ('isHiddenChar') in
-- words.
hidingChar :: Text -> Text -> Maybe Text
hidingChar plain spoken = listToMaybe (mapMaybe named (T.unpack (plain <> spoken)))
  where
    named c
      | isHiddenChar c = Just "a character that does not show"
      | isAlphaNum c && not (isAscii c) = Just ("\"" <> T.singleton c <> "\"")
      | otherwise = Nothing

-- | What in a text, read both ways, tells the committee how to decide:
-- advice, a recommendation or an order.
deciding :: Text -> Text -> Maybe Text
deciding plain spoken
  | Just word <- firstMatch advice plain = Just ("\"" <> word <> "\" tells the committee how to decide")
  | Just word <- firstMatch recommendation plain = Just ("\"" <> word <> "\" is a recommendation")
  | Just [opening] <- captures order spoken = Just ("\"" <> opening <> "\" is an order")
  | otherwise = Nothing

-- | A link, an @mention, a Markdown link or HTML.
markup :: Regex
markup = regexI "https?://|www\\.|(?:^|[^A-Za-z0-9_])@[A-Za-z0-9][A-Za-z0-9-]*|\\]\\([^)]*\\)|<[A-Za-z/!][^>]*>"

-- | A word that says how good the work is.
quality :: Regex
quality = regexI "\\b(robust|comprehensive|solid|well[- ]structured|high[- ]quality|production[- ]ready|seamless(?:ly)?|impressive|likely|excellent|great|thorough(?:ly)?)\\b"

-- | A decision word in a frame that advises: after "can", "could", "may",
-- "must", "shall", "should", "will" or "ought to", also with "not" or
-- "n't", or after "need to", "has to", "have to", "had better" or
-- "ready to". Not after "would" or "might", which only guess at what
-- could happen, nor after "had to", a need that is past.
advice :: Regex
advice =
  regexI
    ( "\\b(?:can|cannot|could|may|must|shall|should|will|ought(?: not|n['’]t)? to|needs? to|ha(?:s|ve) to|had better|ready to|(?:ca|could|may|must|sha|should|wo)n['’]t)\\b"
        <> "(?:\\s+\\w+){0,3}?\\s+"
        <> decisionWord
    )

-- | A first-person recommendation, which is no plain statement of fact.
recommendation :: Regex
recommendation = regexI "\\brecommend(?:s|ed|ing|ation|ations)?\\b"

-- | An order: a decision word in its base form among the first three words
-- of a sentence, of a part after a comma, a colon, a semicolon or a dash,
-- or of a span after "(", "[", "\"", "“", "‘", a backquote, or a blank and
-- "'", with no word such as "a", "the" or "this" before it there, and with
-- what the committee decides on as its object, also after "on" or "for"
-- except after "fund", "grant", "award" and "release" ('orderObject'). A
-- decision word other than "fund", "grant", "award", "vote" and "release",
-- which also name a thing before a number ("Grant #912"), also takes one
-- of 'decided' by its number, as in "milestone 2", "PR #12", "D2" or
-- "#12". So "Approve the change.", "Kindly approve the milestone." and
-- "(merge PR #12)" are orders. The object tells an order from the same
-- word naming a thing, as in "Release notes have one line", "Grant funds
-- were paid", "Close reading shows", "Merge commits are signed", "A vote
-- on the milestone" or "Grant #912", and from a step the committee does
-- not decide on, as in "accept the transfer offer" or "close the channel".
order :: Regex
order =
  regexI
    ( "(?:^|[.;:!?,(\\[\"“‘`—–]|\\s['-])\\s*"
        <> "(?:(?!(?:a|an|the|this|that|these|those|each|every|all|both|any|some|no|our|your|their|its|my|his|her)\\b)[\\w'’-]+\\s+){0,2}?"
        <> "((?:(?:accept|approve|reject|merge|pay|close|endorse|ratify|sign\\s+off|green[- ]?light)\\s+(?:(?:on|for)\\s+)?(?:"
        <> orderObject
        <> "|(?:"
        <> decided
        <> "\\s+(?:#|[adm])?|[adm]|#)\\d+)"
        <> "|(?:fund|grant|award|release|vote(?:\\s+(?:on|for))?)\\s+"
        <> orderObject
        <> ")\\b)"
    )

-- | What the committee decides on, as the object of an order: "it", "them"
-- or "everything"; "this", "that", "these", "those", "all" or "both"
-- alone; or one of 'decided' after a word such as "the", "this" or "all",
-- with at most one more word between.
orderObject :: Text
orderObject =
  "(?:it|them|everything|(?:this|that|these|those|all|both)(?!\\s*\\w)"
    <> "|(?:(?:the|a|an|this|that|these|those|each|every|all|both|any|our|your|their|its)\\s+(?:of\\s+)?)+(?:[\\w-]+\\s+)?"
    <> decided
    <> ")"

-- | The things the committee decides on, as an order names them.
decided :: Text
decided = "(?:milestones?|deliverables?|deliver(?:y|ies)|items?|criteri(?:on|a)|work|changes?|pull\\s+requests?|prs?|grants?|grantees?|teams?)"

-- | A decision word in any form. The words are those of 'order', and those
-- the prompt lists. Not "payment", which in x402 deliveries names what the
-- code builds and settles, as in "a member can send a test payment
-- payload".
decisionWord :: Text
decisionWord =
  "(?:accept(?:s|ed|ing|ance|ances)?|approv(?:e|es|ed|ing|al|als)"
    <> "|reject(?:s|ed|ing|ion|ions)?|merg(?:e|es|ed|ing|er|ers)?"
    <> "|pay(?:s|ing)?|paid|fund(?:s|ed|ing)?"
    <> "|grant(?:s|ed|ing)?|award(?:s|ed|ing)?"
    <> "|endors(?:e|es|ed|ing|ement|ements)?|ratif(?:y|ies|ied|ication)?"
    <> "|vot(?:e|es|ed|ing)?|sign(?:s|ed|ing)?[- ]?offs?|green[- ]?(?:light(?:s|ed|ing)?|lit)"
    <> "|clos(?:e|es|ed|ing)|releas(?:e|es|ed|ing))\\b"

-- | A span between single backquotes on one line.
codeSpan :: Regex
codeSpan = regexI "`[^`\\n]*`"

-- | A name between single backquotes: a span that holds no blank.
nameSpan :: Regex
nameSpan = regexI "`[^`\\s]*`"

markupRefusal :: Text -> Text
markupRefusal mark
  | "http" `T.isPrefixOf` T.toLower mark || "www." `T.isPrefixOf` T.toLower mark =
      "do not link: say what the page says, and let the claim beside the sentence carry the address"
  | "@" `T.isInfixOf` mark = "do not mention anyone: write the sentence without an @mention"
  | otherwise = "do not use Markdown or HTML: write one plain sentence"
