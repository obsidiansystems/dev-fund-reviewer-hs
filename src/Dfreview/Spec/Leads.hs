-- | The scope that the words over a line give it, in a proposal-wide
-- acceptance section. "Each milestone is accepted when:" before a list
-- sets the list's items for every milestone, though no item says so.
module Dfreview.Spec.Leads (leadScopes) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Control.Applicative ((<|>))
import Data.Maybe (isJust, isNothing)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Spec.Draft (maxCriterion)
import Dfreview.Spec.Labels (Label (..), labelOf)
import Dfreview.Spec.Page (Line (..), Page, leadOf)
import Dfreview.Spec.Plan (Plan)
import Dfreview.Spec.Scope (Scope, scopeIn)
import Dfreview.Spec.Section (Block (..))
import Dfreview.Spec.Walk (Source, sourceOf)

-- | For each line of a proposal-wide acceptance section, the scope that
-- the words over it give. The first line of a list item, and a labelled
-- line with text, take it from the paragraph or the label line right
-- before their list (@Each milestone is accepted when:@), else from the
-- nearest heading. Any other line takes the heading's.
leadScopes :: Page -> Plan -> Block -> Map Int (Maybe Scope)
leadScopes page plan block = leadOut (foldl' (step source plan) start [blockStart block + 1 .. blockEnd block])
  where
    source = sourceOf page
    headingScope0 = scopeIn plan (blockHeading block)
    start = Lead{leadOut = Map.empty, leadHeading = headingScope0, leadLead = headingScope0, leadPara = [], leadItem = False, leadBlank = False}

put :: Int -> Maybe Scope -> Lead -> Lead
put n scope l = l{leadOut = Map.insert n scope (leadOut l)}

reset :: Int -> Lead -> Lead
reset n l = (put n (leadHeading l) l){leadLead = leadHeading l, leadPara = [], leadItem = False, leadBlank = False}

step :: Source -> Plan -> Lead -> Int -> Lead
step source plan l n = case source n of
  (_, Blank) -> l{leadBlank = True}
  (_, Heading h) -> reset n l{leadHeading = scopeIn plan (Md.headingText h)}
  (_, Rule) -> reset n l
  (_, TableHead _) -> reset n l
  (_, TableRest) -> reset n l
  (_, Bullet _) -> listed plan n True "" l
  (raw, Words) -> case labelOf False raw of
    Just label | not (T.null (labelRest label)) -> listed plan n False (T.strip raw) l
    label
      -- a line right under an item, or one indented after a blank line, goes on with the item
      | leadItem l && (not (leadBlank l) || leadOf raw > 0) && isNothing label -> (put n (leadHeading l) l){leadBlank = False}
      | otherwise ->
          let para = if leadBlank l || isJust label then [] else leadPara l
           in (put n (leadHeading l) l){leadPara = T.strip raw : para, leadItem = False, leadBlank = False}

listed :: Plan -> Int -> Bool -> Text -> Lead -> Lead
listed plan n bullet t l =
  let lead = case leadPara l of
        [] -> leadLead l
        para -> scopeIn plan (T.take maxCriterion (Md.plain (T.unwords (reverse para)))) <|> leadHeading l
   in (put n lead l)
        { leadLead = lead
        , -- a labelled line that ends in a colon also introduces the list under it
          leadPara = [t | not bullet, ":" `T.isSuffixOf` t]
        , leadItem = True
        , leadBlank = False
        }

-- | What is carried over the lines of a proposal-wide section.
data Lead = Lead
  { leadOut :: Map Int (Maybe Scope)
  , leadHeading :: Maybe Scope
  -- ^ The scope of the nearest heading.
  , leadLead :: Maybe Scope
  -- ^ The scope that the items of the open list get.
  , leadPara :: [Text]
  -- ^ The lines of the paragraph before a list, the newest first.
  , leadItem :: Bool
  , leadBlank :: Bool
  }
