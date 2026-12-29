-- | The fold "What the sources say": the words code read at each source
-- the verdicts cite. It comes after every section, so that a comment cut
-- to fit loses it first. A quote is text from outside, so it is escaped
-- as all such text is. It is the source's own words, which the wording
-- check of the bot's sentences ("Dfreview.Verify.Wording") does not hold.
module Dfreview.Post.Render.Quotes (quotesSection) where

import Data.Containers.ListUtils (nubOrd)
import Data.List (sortOn, transpose)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Input (ReviewData)
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Criteria (judgedCriteria)
import Dfreview.Post.Render.Fold (folded)
import Dfreview.Post.Render.Sources (numberedSources, sourceWords)
import Dfreview.Types.Claim (VerifiedClaim (..))
import Dfreview.Types.Milestone (Criterion (..))
import Dfreview.Types.Verdict (ItemVerdict (..), Verdict (..))

-- | The fold, as lines: each confirmed claim a criterion's verdict cites
-- that holds a quote, once, with the criteria that cite it and its source.
-- It takes one quote of each criterion in turn, those whose verdict is not
-- Met first, since a comment cut to fit loses the end of the fold. A review
-- without such a claim has no fold.
quotesSection :: ReviewData -> Rechecked -> [Text]
quotesSection review rechecked = folded "What the sources say" (nubOrd (concat (transpose quotes)))
  where
    judged = judgedCriteria review rechecked
    citing = [(criterionId c, verdictClaims v) | (c, Just v) <- judged]
    quotes = map (mapMaybe quoteLine . verdictClaims) (sortOn ((== Met) . verdictVerdict) (mapMaybe snd judged))
    quoteLine ident = line ident <$> (claimQuote =<< Map.lookup ident (recheckedClaims rechecked))
    line ident quote = "- " <> citedBy ident <> " " <> sourceWords (numberedSources rechecked [ident]) <> ": \"" <> plain 400 quote <> "\""
    citedBy ident = T.intercalate ", " ["**" <> item <> "**" | (item, ids) <- citing, ident `elem` ids]
