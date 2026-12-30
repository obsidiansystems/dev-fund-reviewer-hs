-- | The scope that the words over a line give it, in a proposal-wide
-- acceptance section. "Each milestone is accepted when:" before a list
-- sets the list's items for every milestone, though no item says so.
module Dfreview.Spec.Leads (leadScopes) where

import Control.Applicative ((<|>))
import Control.Monad ((<=<))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown qualified as Md
import Dfreview.Regex (capture, regexI)
import Dfreview.Spec.Draft (maxCriterion)
import Dfreview.Spec.Labels (Label (..), labelOf)
import Dfreview.Spec.Page (Line (..), Page, leadOf)
import Dfreview.Spec.Plan (Plan)
import Dfreview.Spec.Reference (numKey)
import Dfreview.Spec.Scope (Scope (..), scopeIn)
import Dfreview.Spec.Section (Block (..))
import Dfreview.Spec.Sentences (sentences)
import Dfreview.Spec.Walk (Source, sourceOf)

-- | For each line of a proposal-wide acceptance section, the scope that
-- the words over it give. The first line of a list item, and a labelled
-- line with text, take it from the paragraph or the label line right
-- before their list (@Each milestone is accepted when:@), else from the
-- nearest heading. Any other line takes the heading's. A paragraph that
-- ends in a colon before labelled parts (@**Security:**@ and its list)
-- holds for each of them, as a heading does, up to the next heading or to
-- words over a list that name another milestone. A sentence that starts a
-- paragraph and ends in "the following" holds for the rest of it.
leadScopes :: Page -> Plan -> Block -> Map Int (Maybe Scope)
leadScopes page plan block = leadOut (foldl' (step source plan) start [blockStart block + 1 .. blockEnd block])
  where
    source = sourceOf page
    headingScope0 = scopeIn plan (blockHeading block)
    start =
      Lead
        { leadOut = Map.empty
        , leadSection = headingScope0
        , leadHeading = headingScope0
        , leadLead = headingScope0
        , leadPara = []
        , leadItem = False
        , leadBlank = False
        }

put :: Int -> Maybe Scope -> Lead -> Lead
put n scope l = l{leadOut = Map.insert n scope (leadOut l)}

reset :: Int -> Lead -> Lead
reset n l = (put n (leadHeading l) l){leadLead = leadHeading l, leadPara = [], leadItem = False, leadBlank = False}

step :: Source -> Plan -> Lead -> Int -> Lead
step source plan l n = case source n of
  (_, Blank) -> l{leadBlank = True}
  (_, Heading h) ->
    let scope = scopeIn plan (Md.headingText h)
     in reset n l{leadSection = scope, leadHeading = scope}
  (_, Rule) -> reset n l
  (_, TableHead _) -> reset n l
  (_, TableRest) -> reset n l
  (_, Bullet _) -> listed plan n True "" l
  (raw, Words) -> case labelOf False raw of
    Just label ->
      let part = introduced plan l
       in if T.null (labelRest label) then worded raw [] part else listed plan n False (T.strip raw) part
    Nothing
      -- a line right under an item, or one indented after a blank line, goes on with the item
      | leadItem l && (not (leadBlank l) || leadOf raw > 0) -> (put n (leadHeading l) l){leadBlank = False}
      | otherwise -> worded raw (if leadBlank l then [] else leadPara l) l
  where
    -- a label alone on its line, or a line of a paragraph with those before it
    worded raw before state =
      let now = state{leadPara = T.strip raw : before, leadItem = False, leadBlank = False}
          scope
            | null (drop openingLines before) =
                maybe (leadHeading now) (leadScope plan now) (leadSentence (leadText now))
            | otherwise = Map.findWithDefault (leadHeading now) (n - 1) (leadOut now)
       in put n scope now

-- | The most lines before a line of a paragraph that are still read with it
-- for the paragraph's first sentence. After them a line has the scope of the
-- one before it, so that a long paragraph is not read again at each line.
openingLines :: Int
openingLines = 5

-- | The first sentence of a paragraph, when it introduces the ones after
-- it, as @The committee judges each milestone on the following.@
leadSentence :: Text -> Maybe Text
leadSentence = capture (regexI "\\A(.*\\bthe following)[.:]") <=< listToMaybe . sentences . Md.seen

-- | What is carried over to a label. A paragraph right before it that ends
-- in a colon holds for each labelled part from here on, as a heading does.
introduced :: Plan -> Lead -> Lead
introduced plan l
  | ":" `T.isSuffixOf` said = l{leadHeading = scope, leadLead = scope, leadPara = []}
  | otherwise = l
  where
    said = leadText l
    scope = leadScope plan l said

-- | The scope that the paragraph or the label line before a line gives, or
-- else the heading's.
leadScope :: Plan -> Lead -> Text -> Maybe Scope
leadScope plan l said = scopeIn plan (T.take maxCriterion said) <|> leadHeading l

-- | That paragraph or label line, as a reader sees it.
leadText :: Lead -> Text
leadText = Md.plain . T.unwords . reverse . leadPara

listed :: Plan -> Int -> Bool -> Text -> Lead -> Lead
listed plan n bullet t l =
  let over = leadHeading l
      lead = if null (leadPara l) then leadLead l else leadScope plan l (leadText l)
   in (put n lead l)
        { leadHeading = if lead `leaves` over then leadSection l else over
        , leadLead = lead
        , -- a labelled line that ends in a colon also introduces the list under it
          leadPara = [t | not bullet, ":" `T.isSuffixOf` t]
        , leadItem = True
        , leadBlank = False
        }

-- | Whether the words over a list name a milestone that the scope over
-- them does not hold for.
leaves :: Maybe Scope -> Maybe Scope -> Bool
leaves (Just Every) (Just (Named _)) = True
leaves (Just (Named new)) (Just (Named over)) = any ((`notElem` map numKey over) . numKey) new
leaves _ _ = False

-- | What is carried over the lines of a proposal-wide section.
data Lead = Lead
  { leadOut :: Map Int (Maybe Scope)
  , leadSection :: Maybe Scope
  -- ^ The scope of the nearest heading alone.
  , leadHeading :: Maybe Scope
  -- ^ The scope of the nearest heading, or of a paragraph under it that
  -- leads into labelled parts.
  , leadLead :: Maybe Scope
  -- ^ The scope that the items of the open list get.
  , leadPara :: [Text]
  -- ^ The lines of the paragraph before a list, the newest first.
  , leadItem :: Bool
  , leadBlank :: Bool
  }
