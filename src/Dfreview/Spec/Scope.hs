-- | For whom a criterion of the proposal-wide acceptance section is set:
-- the milestones it names as its scope, or every milestone.
--
-- A milestone that a text names is its scope only where it is written as
-- one: at the start of the text or of a sentence (@Milestone 2: ...@), in
-- brackets on its own (@(M3)@), after a word of time
-- (@In Milestone 2, ...@, @... on crates.io by M3@), as a range
-- (@each milestone after Milestone 1@, @from Milestone 2 onward@), or as
-- the owner of a part of the review (@the Milestone 4 adoption gate@). A
-- milestone named in passing (@the crates built in M1@,
-- @code from Milestone 1@) is no scope.
module Dfreview.Spec.Scope
  ( Scope (..)
  , scopeIn
  , milestonesIn
  ) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (sortOn, unsnoc)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, captures, located, matches, regex, regexI)
import Dfreview.Spec.Plan (Plan (..))
import Dfreview.Spec.Reference (Several (..), compareNumbers, listAfter, milestoneWord, numKey, numberPattern)

-- | For whom a criterion is set.
data Scope
  = -- | Every milestone.
    Every
  | -- | The milestones it names.
    Named [Text]
  deriving stock (Eq, Show)

-- | The scope that a text gives, if it gives one. A range takes its
-- milestones from the plan.
scopeIn :: Plan -> Text -> Maybe Scope
scopeIn plan text
  -- a range with no milestone in it ("each milestone after the last one") still says for whom the text is set
  | not (null scopes) = Just (Named (nubOrdOn numKey (concat scopes)))
  | Just (_, final) <- unsnoc (planOrder plan), matches (planFinal plan) text = Just (Named [final])
  | any everyMilestone (located (planEvery plan) text) = Just Every
  | otherwise = Nothing
  where
    scopes = mapMaybe (scopeOf plan text) (mentionsIn plan text)
    -- "all milestones" after "upon completion of" is the end of the grant, not each milestone
    everyMilestone (at, whole, _) =
      not (matches (regexI "\\Aall\\b") whole)
        || not (matches doneBefore (T.take (min 40 at) (T.drop (max 0 (at - 40)) text)))

-- | The milestones a text names, as its scope or in passing. "Milestone 2
-- or 3" names both.
milestonesIn :: Plan -> Text -> [Text]
milestonesIn plan = concatMap mentionNumbers . mentionsIn plan . T.replace " or " " and "

-- | A place where a text names milestones.
data Mention = Mention
  { mentionAt :: Int
  , mentionEnd :: Int
  -- ^ Where it ends, with the range or the list after its first number.
  , mentionNumbers :: [Text]
  , mentionLater :: Bool
  -- ^ @Milestone 3+@: that milestone and the later ones.
  }

-- | How much of a text after a milestone's number its range or its list
-- is read in.
listRoom :: Int
listRoom = 240

-- | Where a text names milestones, in order: a milestone word with its
-- number; @M@ with its number where the proposal has that milestone, since
-- @M1@ may as well name a chip; and a phase, a stage or a tranche with its
-- number where the proposal's section is written with that word. A range
-- or a list that the bot cannot read names its first milestone.
mentionsIn :: Plan -> Text -> [Mention]
mentionsIn plan text = sortOn mentionAt (both <> phases)
  where
    wordMentions = readAll (located milestoneNamed text) [] (\gs -> at 1 gs) (\gs -> "s" `T.isSuffixOf` T.toLower (at 0 gs)) (\_ _ -> True)
    short = readAll (located shortNamed text) wordMentions (at 0) (const False) (\n _ -> Set.member (numKey n) (planKeys plan))
    both = sortOn mentionAt (wordMentions <> short)
    phases
      | Map.null (planWords plan) = []
      | otherwise =
          readAll
            (located phaseNamed text)
            both
            (at 2)
            (not . T.null . at 1)
            (\n gs -> maybe False (Set.member (T.toLower (at 0 gs))) (Map.lookup (numKey n) (planWords plan)))
    at i groups = fromMaybe "" (lookup i (zip [0 :: Int ..] groups))

    -- One kind of mention, in the text's order. A match inside the list of
    -- a mention before it, or inside a mention of another kind, is that
    -- mention's.
    readAll found taken first plural keep = go found taken 0
      where
        go [] _ _ = []
        go ((place, whole, groups) : more) others reached =
          let others' = dropWhile ((<= place) . mentionEnd) others
              inside = place < reached || maybe False ((<= place) . mentionAt) (listToMaybe others')
              end = place + T.length whole
              list = listAfter (first groups) (T.take listRoom (T.drop end text)) (plural groups)
              reached' = end + maybe 0 severalLength list
              numbers = filter (`keep` groups) (fromMaybe [first groups] (list >>= severalNumbers))
              later = charAt text (reached' - 1) == "+" || charAt text reached' == "+"
              made = Mention{mentionAt = place, mentionEnd = reached', mentionNumbers = numbers, mentionLater = later}
           in if inside
                then go more others' reached
                else [made | not (null numbers)] <> go more others' reached'

charAt :: Text -> Int -> Text
charAt text i = if i < 0 then "" else T.take 1 (T.drop i text)

-- | The milestones that a mention sets a text for, by the words around
-- it; nothing where it names no scope.
scopeOf :: Plan -> Text -> Mention -> Maybe [Text]
scopeOf plan text m
  -- "each milestone after Milestone 1", "every milestone up to Milestone 3"
  | Just [word] <- captures (planRange plan) before = Just (ranged (T.toLower word))
  | Just [word] <- captures fromBefore before =
      if T.toLower word /= "from" || mentionLater m || matches onward after
        then Just (from first True)
        else -- "from Milestone 2 to Milestone 4" is a range; "code from Milestone 1" names no scope
          if length numbers > 1 then Just numbers else Nothing
  | matches startsClause before || (matches (regex "[(\\[]\\s*\\z") before && matches (regex "\\A\\s*[)\\]]") after) = Just onwardNumbers
  -- "... is live — Milestone 4."
  | matches (regex "\\s[—–-]\\s*\\z") before && matches (regex "\\A\\s*[.;]?\\s*\\z") after = Just (mentionNumbers m)
  | (place, _, _) : _ <- located preposition before =
      let wordsBefore = T.words (T.take place before)
          (w1, w2, w3) = case reverse wordsBefore of
            a : b : c : _ -> (a, b, c)
            a : b : _ -> (a, b, "")
            a : _ -> (a, "", "")
            _ -> ("", "", "")
       in if matches participle w1 && not (matches be w2) && not ("ly" `T.isSuffixOf` T.toLower w2 && matches be w3)
            then Nothing
            else Just onwardNumbers
  | matches (regexI "(?:\\A|\\s)the\\s+\\z") before && matches ownPart after = Just (mentionNumbers m)
  | otherwise = Nothing
  where
    -- cut from a longer text, what is before starts with a mark that no
    -- pattern reads as the start of the text
    before
      | mentionAt m <= 120 = T.take (mentionAt m) text
      | otherwise = "\0" <> T.take 120 (T.drop (mentionAt m - 120) text)
    after = T.take 120 (T.drop (mentionEnd m) text)
    numbers = mentionNumbers m
    first = fromMaybe "" (listToMaybe numbers)
    final = maybe "" snd (unsnoc numbers)
    from n inclusive = [x | x <- planOrder plan, let c = compareNumbers x n, c == GT || (inclusive && c == EQ)]
    upTo n inclusive = [x | x <- planOrder plan, let c = compareNumbers x n, c == LT || (inclusive && c == EQ)]
    -- "Milestone 3+", "Milestone 2 onward": the later milestones too
    onwardNumbers
      | mentionLater m || matches onward after = nubOrdOn numKey (numbers <> from final False)
      | otherwise = numbers
    ranged word
      | word `elem` ["after", "following"] = from final False
      | word `elem` ["before", "until", "till"] = upTo first False
      | word == "through" || "up" `T.isPrefixOf` word = upTo final True
      | otherwise = from first True

-- Patterns ---------------------------------------------------------------

milestoneNamed :: Regex
milestoneNamed = regexI ("\\b(" <> milestoneWord <> ")\\s*#?\\s*(" <> numberPattern <> ")\\+?(?=\\W|\\z)")

-- | A milestone shortened to a capital M and its number (@M4@, @M2\/M3@).
-- At most a small letter follows the digits, so @M2M@ is none.
shortNamed :: Regex
shortNamed = regex "\\bM(\\d+(?:\\.\\d+)?[a-z]?)(?=\\W|\\z)"

-- | A phase, a stage or a tranche with its number.
phaseNamed :: Regex
phaseNamed = regexI ("\\b(phase|stage|tranche)(s?)\\s*#?\\s*(" <> numberPattern <> ")\\+?(?=\\W|\\z)")

-- | The start of the text or of one of its sentences or clauses, with
-- quotation marks and marks of emphasis left aside.
startsClause :: Regex
startsClause = regex "(?:\\A|[.;:!?]\\s)[\\s\"'“‘*_]*\\z"

-- | A word that makes the milestone after it the time of what is said.
preposition :: Regex
preposition = regexI "(?<=\\A|[\\s(,;:])(?:at|for|in|by|during|within|upon)\\s+\\z"

-- | "built" in "the crates built in M1": with no form of "be" before it,
-- a participle that describes the word before it.
participle :: Regex
participle =
  regexI
    ( "\\A(?:\\w+ed|built|made|done|written|run|begun|given|shown|taken|grown|known|drawn|set|put|kept|held"
        <> "|sent|spent|paid|found|brought|bought|sold|told|won|led|met|left)\\z"
    )

be :: Regex
be = regexI "\\A(?:is|are|was|were|be|been|being|gets?|got|becomes?)\\z"

-- | What "the Milestone 4" names when it is the milestone's own:
-- @the Milestone 4 adoption gate@, @the Milestone 2 review@.
ownPart :: Regex
ownPart =
  regexI
    ( "\\A(?:['’]s)?\\s+(?:[\\w-]+\\s+){0,2}?(?:gates?|tranches?|payments?|payouts?|acceptance|reviews?|reports?"
        <> "|deliver(?:y|ables?)|submissions?|completion|sign-?off|deadline)\\b"
    )

-- | @from Milestone 2 onward@, @Milestone 3 and later@, but not the "on" of
-- @for Milestone 2 on the following:@.
onward :: Regex
onward = regexI "\\A\\s*(?:on(?:wards?)?(?!\\s+the\\s+following\\b)|forward|and\\s+(?:later|beyond|after|on(?:wards?)?))\\b"

-- | "from" or "since" before a milestone.
fromBefore :: Regex
fromBefore = regexI "(?<=\\A|[\\s(,;:])(from|since|starting\\s+(?:with|from|at)|beginning\\s+(?:with|at))\\s+\\z"

-- | Words before "all milestones" that make it the end of the grant.
doneBefore :: Regex
doneBefore = regexI "\\b(?:after|upon|once|when|until|before|following|(?:end|completion|close|conclusion)\\s+of)\\s+(?:the\\s+)?\\z"
