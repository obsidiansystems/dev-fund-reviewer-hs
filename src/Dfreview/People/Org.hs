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
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T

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
orgWordsOf text = dropLegal (filter (not . T.null) (T.split (not . isWordChar) (folded)))
  where
    dropLegal words0 =
      let words1 = dropWhileEnd' (`Set.member` legalForms) words0
       in if Set.member (T.concat words1) noOrgNames then [] else words1
    folded = T.map foldMark (T.map foldLetter (T.toLower text))

-- | Words that are neither a legal form nor a placeholder, as one text
-- without the spaces: @"bit dynamics"@, @"bitdynamics gmbh"@ and
-- @"bit-dynamics"@ all give @"bitdynamics"@.
orgKeyOf :: Text -> Text
orgKeyOf = T.concat . orgWordsOf

-- | Drops from the end while the last word is a legal form, so that
-- @Acme Holding Co Ltd@ loses both.
dropWhileEnd' :: (a -> Bool) -> [a] -> [a]
dropWhileEnd' p = foldr (\x xs -> if p x && null xs then [] else x : xs) []

-- | The letter a character is read as, accents folded away. Precomposed
-- Latin letters with one accent are read as their base letter, so
-- @Zürich@ and @Zurich@ are one organization.
foldLetter :: Char -> Char
foldLetter c
  | c < '\x00c0' || c > '\x017f' = c
  | otherwise = maybe c (\(base, _) -> base) (lookup c latinAccents)

-- | Combining marks that follow a letter are dropped, so a name that is
-- already decomposed folds too.
foldMark :: Char -> Char
foldMark c
  | c >= '\x0300' && c <= '\x036f' = '\x0'
  | c >= '\x1ab0' && c <= '\x1aff' = '\x0'
  | c >= '\x1dc0' && c <= '\x1dff' = '\x0'
  | c >= '\x20d0' && c <= '\x20ff' = '\x0'
  | c >= '\xfe20' && c <= '\xfe2f' = '\x0'
  | otherwise = c

-- | Precomposed Latin letters and the letter they fold to.
latinAccents :: [(Char, (Char, Text))]
latinAccents =
  [ ('\xc0', ('a', "grave"))
  , ('\xc1', ('a', "acute"))
  , ('\xc2', ('a', "circ"))
  , ('\xc3', ('a', "tilde"))
  , ('\xc4', ('a', "umlaut"))
  , ('\xc5', ('a', "ring"))
  , ('\xc6', ('a', "e"))
  , ('\xc7', ('c', "cedilla"))
  , ('\xc8', ('e', "grave"))
  , ('\xc9', ('e', "acute"))
  , ('\xca', ('e', "circ"))
  , ('\xcb', ('e', "umlaut"))
  , ('\xcc', ('i', "grave"))
  , ('\xcd', ('i', "acute"))
  , ('\xce', ('i', "circ"))
  , ('\xcf', ('i', "umlaut"))
  , ('\xd0', ('d', "stroke"))
  , ('\xd1', ('n', "tilde"))
  , ('\xd2', ('o', "grave"))
  , ('\xd3', ('o', "acute"))
  , ('\xd4', ('o', "circ"))
  , ('\xd5', ('o', "tilde"))
  , ('\xd6', ('o', "umlaut"))
  , ('\xd8', ('o', "slash"))
  , ('\xd9', ('u', "grave"))
  , ('\xda', ('u', "acute"))
  , ('\xdb', ('u', "circ"))
  , ('\xdc', ('u', "umlaut"))
  , ('\xdd', ('y', "acute"))
  , ('\xdf', ('s', "s"))
  , ('\xe0', ('a', "grave"))
  , ('\xe1', ('a', "acute"))
  , ('\xe2', ('a', "circ"))
  , ('\xe3', ('a', "tilde"))
  , ('\xe4', ('a', "umlaut"))
  , ('\xe5', ('a', "ring"))
  , ('\xe6', ('a', "e"))
  , ('\xe7', ('c', "cedilla"))
  , ('\xe8', ('e', "grave"))
  , ('\xe9', ('e', "acute"))
  , ('\xea', ('e', "circ"))
  , ('\xeb', ('e', "umlaut"))
  , ('\xec', ('i', "grave"))
  , ('\xed', ('i', "acute"))
  , ('\xee', ('i', "circ"))
  , ('\xef', ('i', "umlaut"))
  , ('\xf0', ('d', "stroke"))
  , ('\xf1', ('n', "tilde"))
  , ('\xf2', ('o', "grave"))
  , ('\xf3', ('o', "acute"))
  , ('\xf4', ('o', "circ"))
  , ('\xf5', ('o', "tilde"))
  , ('\xf6', ('o', "umlaut"))
  , ('\xf8', ('o', "slash"))
  , ('\xf9', ('u', "grave"))
  , ('\xfa', ('u', "acute"))
  , ('\xfb', ('u', "circ"))
  , ('\xfc', ('u', "umlaut"))
  , ('\xfd', ('y', "acute"))
  , ('\xff', ('y', "umlaut"))
  , ('\x100', ('a', "macron"))
  , ('\x101', ('a', "macron"))
  , ('\x102', ('a', "breve"))
  , ('\x103', ('a', "breve"))
  , ('\x104', ('a', "ogonek"))
  , ('\x105', ('a', "ogonek"))
  , ('\x106', ('c', "acute"))
  , ('\x107', ('c', "acute"))
  , ('\x108', ('c', "circ"))
  , ('\x109', ('c', "circ"))
  , ('\x10a', ('c', "dot"))
  , ('\x10b', ('c', "dot"))
  , ('\x10c', ('c', "caron"))
  , ('\x10d', ('c', "caron"))
  , ('\x10e', ('d', "caron"))
  , ('\x10f', ('d', "caron"))
  , ('\x110', ('d', "stroke"))
  , ('\x111', ('d', "stroke"))
  , ('\x112', ('e', "macron"))
  , ('\x113', ('e', "macron"))
  , ('\x114', ('e', "breve"))
  , ('\x115', ('e', "breve"))
  , ('\x116', ('e', "dot"))
  , ('\x117', ('e', "dot"))
  , ('\x118', ('e', "ogonek"))
  , ('\x119', ('e', "ogonek"))
  , ('\x11a', ('e', "caron"))
  , ('\x11b', ('e', "caron"))
  , ('\x11c', ('g', "circ"))
  , ('\x11d', ('g', "circ"))
  , ('\x11e', ('g', "breve"))
  , ('\x11f', ('g', "breve"))
  , ('\x120', ('g', "dot"))
  , ('\x121', ('g', "dot"))
  , ('\x124', ('h', "circ"))
  , ('\x125', ('h', "circ"))
  , ('\x126', ('h', "stroke"))
  , ('\x127', ('h', "stroke"))
  , ('\x128', ('i', "tilde"))
  , ('\x129', ('i', "tilde"))
  , ('\x12a', ('i', "macron"))
  , ('\x12b', ('i', "macron"))
  , ('\x12c', ('i', "breve"))
  , ('\x12d', ('i', "breve"))
  , ('\x12e', ('i', "ogonek"))
  , ('\x12f', ('i', "ogonek"))
  , ('\x130', ('i', "dot"))
  , ('\x131', ('i', "dotless"))
  , ('\x134', ('j', "circ"))
  , ('\x135', ('j', "circ"))
  , ('\x136', ('k', "cedilla"))
  , ('\x137', ('k', "cedilla"))
  , ('\x139', ('l', "acute"))
  , ('\x13a', ('l', "acute"))
  , ('\x13b', ('l', "cedilla"))
  , ('\x13c', ('l', "cedilla"))
  , ('\x13d', ('l', "caron"))
  , ('\x13e', ('l', "caron"))
  , ('\x141', ('l', "stroke"))
  , ('\x142', ('l', "stroke"))
  , ('\x143', ('n', "acute"))
  , ('\x144', ('n', "acute"))
  , ('\x145', ('n', "cedilla"))
  , ('\x146', ('n', "cedilla"))
  , ('\x147', ('n', "caron"))
  , ('\x148', ('n', "caron"))
  , ('\x14c', ('o', "macron"))
  , ('\x14d', ('o', "macron"))
  , ('\x14e', ('o', "breve"))
  , ('\x14f', ('o', "breve"))
  , ('\x150', ('o', "double"))
  , ('\x151', ('o', "double"))
  , ('\x154', ('r', "acute"))
  , ('\x155', ('r', "acute"))
  , ('\x156', ('r', "cedilla"))
  , ('\x157', ('r', "cedilla"))
  , ('\x158', ('r', "caron"))
  , ('\x159', ('r', "caron"))
  , ('\x15a', ('s', "acute"))
  , ('\x15b', ('s', "acute"))
  , ('\x15c', ('s', "circ"))
  , ('\x15d', ('s', "circ"))
  , ('\x15e', ('s', "cedilla"))
  , ('\x15f', ('s', "cedilla"))
  , ('\x160', ('s', "caron"))
  , ('\x161', ('s', "caron"))
  , ('\x162', ('t', "cedilla"))
  , ('\x163', ('t', "cedilla"))
  , ('\x164', ('t', "caron"))
  , ('\x165', ('t', "caron"))
  , ('\x166', ('t', "stroke"))
  , ('\x167', ('t', "stroke"))
  , ('\x168', ('u', "tilde"))
  , ('\x169', ('u', "tilde"))
  , ('\x16a', ('u', "macron"))
  , ('\x16b', ('u', "macron"))
  , ('\x16c', ('u', "breve"))
  , ('\x16d', ('u', "breve"))
  , ('\x16e', ('u', "ring"))
  , ('\x16f', ('u', "ring"))
  , ('\x170', ('u', "double"))
  , ('\x171', ('u', "double"))
  , ('\x172', ('u', "ogonek"))
  , ('\x173', ('u', "ogonek"))
  , ('\x174', ('w', "circ"))
  , ('\x175', ('w', "circ"))
  , ('\x176', ('y', "circ"))
  , ('\x177', ('y', "circ"))
  , ('\x178', ('y', "umlaut"))
  , ('\x179', ('z', "acute"))
  , ('\x17a', ('z', "acute"))
  , ('\x17b', ('z', "dot"))
  , ('\x17c', ('z', "dot"))
  , ('\x17d', ('z', "caron"))
  , ('\x17e', ('z', "caron"))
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
  length short <= length long && all (\(a, b) -> a == b) (zip short long)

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
