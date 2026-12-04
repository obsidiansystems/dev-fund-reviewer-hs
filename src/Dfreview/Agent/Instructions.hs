-- | The instructions of the model passes, read from the instruction
-- folders: a pass's own prompt, and the knowledge pack every pass that
-- judges criteria is given.
module Dfreview.Agent.Instructions
  ( instructionsOf
  , knowledgeOf
  ) where

import Data.List (isSuffixOf, sort)
import Data.Text (Text)
import Data.Text.IO qualified as TIO
import Dfreview.Config (Root, rootFile)
import System.Directory (listDirectory)
import System.FilePath ((</>))

-- | The prompt of a pass: @prompts/<name>.md@.
instructionsOf :: Root -> FilePath -> IO Text
instructionsOf root name = TIO.readFile (rootFile root ("prompts" </> name <> ".md"))

-- | The Canton knowledge pack: every Markdown file of @knowledge/canton/@,
-- in name order, so that the start of a pass's prompt is the same on every
-- run and the model provider can cache it.
knowledgeOf :: Root -> IO [Text]
knowledgeOf root = do
  names <- listDirectory dir
  mapM (TIO.readFile . (dir </>)) (sort (filter (".md" `isSuffixOf`) names))
  where
    dir = rootFile root "knowledge/canton"
