-- | The @### Gates@ section: one line per committee gate, with its level
-- and its sources. A gate reports; it never stops a review. A link a
-- source of the gate names is written as it is only when the second read
-- confirmed it; every other address is code.
module Dfreview.Post.Render.Gates (gates) where

import Data.Text (Text)
import Dfreview.Fingerprint (lineId)
import Dfreview.Post.Escape (plain)
import Dfreview.Post.Input (ReviewData (..))
import Dfreview.Post.Recheck (Rechecked (..))
import Dfreview.Post.Render.Sentence (sentence)
import Dfreview.Post.Render.Sources (sourceWords)
import Dfreview.Types.Artifacts (StaticAnalysisArtifact (..))
import Dfreview.Types.Gate (GateLink (..), GateResult (..), levelWord)

-- | The section, as lines.
gates :: Int -> ReviewData -> Rechecked -> [Text]
gates issue review rechecked = ["### Gates", "", lead, ""] <> gateLines
  where
    lead = "These are the committee's gates. Each gate reports a result. No gate stops the review."
    gateLines = map (gateLine issue rechecked) (checksGates (reviewChecks review))

-- | One gate's line: its id, its title, its level, its summary and the
-- addresses it read.
gateLine :: Int -> Rechecked -> GateResult -> Text
gateLine issue rechecked gate =
  "- `"
    <> lineId issue "gate" (gateId gate)
    <> "` **"
    <> plain 120 (gateTitle gate)
    <> "**: "
    <> levelWord (gateLevel gate)
    <> ". "
    <> sentence (plain 600 (gateSummary gate))
    <> sources
  where
    sources = case gateLinks gate of
      [] -> ""
      links -> " Sources: " <> sourceWords rechecked (map sourceOf links) <> "."
    sourceOf link = (gateLinkLabel link, Just (gateLinkUrl link))
