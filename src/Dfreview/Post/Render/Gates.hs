-- | The @### Gates@ section: one line per committee gate, with its level
-- and its sources. A gate reports; it never stops a review. Its sources are
-- links, as the gate read each of them on GitHub: none is an address that
-- only a report or the model gave.
module Dfreview.Post.Render.Gates (gates, gateWords, gateSources) where

import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Fingerprint (lineId)
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Post.Render.Sources (Source, sourcesEnd)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Gate (GateLink (..), GateResult (..), gatesNotRun, levelWord)
import Dfreview.Types.Writes (StartArtifact (..))

-- | The section, as lines: one for each gate, or why none was run.
gates :: Int -> ReviewData -> [Text]
gates issue review = ["### Gates", "", lead, ""] <> gateLines
  where
    lead
      | isJust (startAsOf (reviewStart review)) = gatesNotRun
      | otherwise = "These gates show where the milestone stands in the committee's process. Each gate reports a result. No gate stops the review."
    gateLines = ["- `" <> lineId issue "gate" (gateId gate) <> "` " <> gateWords gate | gate <- checksGates (reviewChecks review)]

-- | A gate's words after its id, as its line shows them: its title, its
-- level, its summary and the addresses it read. The grader's sheet shows
-- a gate in these words ("Dfreview.Eval.Sheet.Reveal").
gateWords :: GateResult -> Text
gateWords gate =
  "**"
    <> plain 120 (gateTitle gate)
    <> "**: "
    <> levelWord (gateLevel gate)
    <> ". "
    <> sentence (plain 600 (gateSummary gate))
    <> sourcesEnd (gateSources gate)

-- | What a gate read to decide, as its line names it. The board has no
-- address, so it is words alone.
gateSources :: GateResult -> [Source]
gateSources gate =
  [ (gateLinkLabel link, if T.null url then Nothing else Just url)
  | link <- gateLinks gate
  , let url = gateLinkUrl link
  ]
