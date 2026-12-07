-- | Whether two organization names written on GitHub are one organization.
-- The names the Fund's lists and proposals hold are written by hand: with
-- and without a legal form, without case, with or without accents, as a
-- short form of a longer name, and sometimes several names in one cell.
-- This module is the one place that decides that two of them name the same
-- organization; the conflict rule, the team flags of reviewers.yml and the
-- champion rules all read it.
module Dfreview.People.Org
  ( sameOrg
  , splitOrgs
  , orgKeyOf
  ) where

import Data.Char (isAlphaNum)
import Data.List (find)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Text.Letters (readAs)

-- | Legal forms, dropped from the end of a name: @Noders LLC@ and
-- @Acme, Inc.@ name Noders and Acme.
legalForms :: Set Text
legalForms =
  Set.fromList ["inc", "llc", "ltd", "gmbh", "ag", "corp", "corporation", "limited", "co", "lda"]

-- | What people write when they have no organization. It names nobody, so
-- it never matches, not even itself.
noOrgNames :: Set Text
noOrgNames =
  Set.fromList ["independent", "individual", "freelance", "freelancer", "selfemployed", "none", "na", "tbd", "unknown"]

-- | A name's words without accents and case, legal forms dropped from the
-- end. An empty list for a placeholder: it names no organization.
orgWordsOf :: Text -> [Text]
orgWordsOf text = dropLegal (filter (not . T.null) (T.split (not . isWordChar) folded))
  where
    dropLegal words0 =
      let words1 = dropWhileEnd' (`Set.member` legalForms) words0
       in if Set.member (T.concat words1) noOrgNames then [] else words1
    folded = T.map plainLetter (readAs (T.toLower text))

-- | Words that are neither a legal form nor a placeholder, as one text
-- without the spaces: @"bit dynamics"@, @"bitdynamics gmbh"@ and
-- @"bit-dynamics"@ all give @"bitdynamics"@.
orgKeyOf :: Text -> Text
orgKeyOf = T.concat . orgWordsOf

-- | Drops from the end while the last word is a legal form, so that
-- @Acme Holding Co Ltd@ loses both.
dropWhileEnd' :: (a -> Bool) -> [a] -> [a]
dropWhileEnd' p = foldr (\x xs -> if p x && null xs then [] else x : xs) []

-- | A Latin letter with a stroke, or a ligature, as the plain letter that
-- people write for it. Unicode gives these letters no decomposition, so
-- 'readAs' leaves them as they are; every accented letter it has already
-- read as its base letter, so that @Zürich@ and @Zurich@ are one
-- organization.
plainLetter :: Char -> Char
plainLetter c = maybe c snd (find ((== c) . fst) strokeLetters)

strokeLetters :: [(Char, Char)]
strokeLetters =
  [ ('\xe6', 'a') -- ae
  , ('\xf0', 'd') -- eth
  , ('\xf8', 'o') -- o with stroke
  , ('\xdf', 's') -- sharp s
  , ('\x111', 'd') -- d with stroke
  , ('\x127', 'h') -- h with stroke
  , ('\x131', 'i') -- dotless i
  , ('\x142', 'l') -- l with stroke
  , ('\x167', 't') -- t with stroke
  ]

-- | Whether a character belongs to a word of a name: a letter or a digit.
isWordChar :: Char -> Bool
isWordChar = isAlphaNum

-- | @Obsidian Systems and FTP@ and @Denex / Cumberland@ name two
-- organizations each; @Edge & Node@ names one. Only a whole word @and@
-- splits.
splitOrgs :: Text -> [Text]
splitOrgs text = filter (not . T.null) (map T.strip (go (T.toLower text)))
  where
    go t
      | T.null t = []
      | otherwise =
          case T.breakOn " and " t of
            (before, rest)
              | not (T.null rest) -> before : go (T.drop 5 rest)
            _ -> splitSeparators t
    splitSeparators = map T.strip . T.split isSeparator
    isSeparator c = c `elem` ['/', ',', ';', '+']

-- | The names a text names: the whole text and each part 'splitOrgs' gives,
-- as non-empty lists of words. A part that is only a legal form, a
-- placeholder or a single letter names nobody.
orgNamesOf :: Text -> [NonEmpty Text]
orgNamesOf text = case filter ((> 1) . T.length . T.concat) (map orgWordsOf (text : splitOrgs text)) of
  [] -> []
  words0 -> mapMaybe NonEmpty.nonEmpty words0

-- | Whether one name's words start the other's: @Obsidian@ leads
-- @Obsidian Systems@.
leads :: [Text] -> [Text] -> Bool
leads short long =
  length short <= length long && all (uncurry (==)) (zip short long)

-- | Whether two names are one organization: the same letters and digits,
-- or one leads the other, whole or by any part. The cases are the names
-- the Fund writes: @Obsidian@ for @Obsidian Systems@, @Freename AG@ for
-- @Freename@, @Bit Dynamics@ for @BitDynamics@.
sameOrg :: Text -> Text -> Bool
sameOrg a b = any matches (orgNamesOf b)
  where
    matches nameB = any (\nameA -> leadsA nameA nameB || leadsA nameB nameA) (orgNamesOf a)
    leadsA nameA nameB = leads (NonEmpty.toList nameA) (NonEmpty.toList nameB) || joined nameA == joined nameB
    joined = T.concat . NonEmpty.toList
