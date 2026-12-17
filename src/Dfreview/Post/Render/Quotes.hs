-- | The fold "What the sources say": the words code read at each source
-- the verdicts cite. It comes after every section, so that a comment cut
-- to fit loses it first. A quote is text from outside, so it is escaped
-- as all such text is.
module Dfreview.Post.Render.Quotes (quotesSection) where

import Data.List (nub)
import Data.Map.Strict qualified as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Sources (numberedSources, sourceWords)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Claim (VerifiedClaim (..))
import Dfreview.Types.Milestone (Criterion (..), Spec (..), contextSpec)
import Dfreview.Types.Verdict (ItemVerdict (..))

-- | The fold, as lines: each confirmed claim a criterion's verdict cites
-- that holds a quote, once, in the order the criteria first cite it, with
-- the criteria that cite it and its source. A review without such a claim
-- has no fold.
quotesSection :: ReviewData -> Rechecked -> [Text]
quotesSection review rechecked = case mapMaybe quoteLine (nub (concatMap snd citing)) of
  [] -> []
  quoted -> ["<details><summary>What the sources say</summary>", ""] <> quoted <> ["", "</details>", ""]
  where
    criteria = specCriteria (contextSpec (checksContext (reviewChecks review)))
    byItem = Map.fromList [(verdictItem v, v) | v <- recheckedVerdicts rechecked]
    citing = [(criterionId c, verdictClaims v) | c <- criteria, Just v <- [Map.lookup (criterionId c) byItem]]
    quoteLine ident = line ident <$> (claimQuote =<< Map.lookup ident (recheckedClaims rechecked))
    line ident quote = "- " <> citedBy ident <> " " <> sourceWords rechecked (numberedSources rechecked [ident]) <> ": \"" <> plain 400 quote <> "\""
    citedBy ident = T.intercalate ", " ["**" <> item <> "**" | (item, ids) <- citing, ident `elem` ids]
