-- | Claims about the delivered code: lines of a file, a file or folder in
-- the tree, and a name anywhere in the repository. Each reads the delivered
-- copy on disk through 'Sources' and fills what a reader can open.
module Dfreview.Verify.Claims.Repo
  ( verifyText
  , verifyFile
  , verifyName
  ) where

import Data.Containers.ListUtils (nubOrd)
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (shownChars, shownFile)
import Dfreview.Text (sentenceList)
import Dfreview.Types.Claim (ClaimInput (..), Trust (..), VerifiedClaim)
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Verify.Claims.Common
import Dfreview.Verify.Sources (Facts, Sources (..))
import Dfreview.Workspace (Hit (..), searchCap, skippedFolders)

-- | Lines of a file at the delivered commit, as GitHub shows the file
-- ('shownFile').
verifyText :: Sources -> Facts -> ClaimInput -> Text -> FilePath -> Int -> Int -> IO (Either Text VerifiedClaim)
verifyText sources facts input repo path from to = case targetOf facts repo of
  Nothing -> pure (Left (repo <> " is not a delivered repository in this review"))
  Just target -> do
    let own = treePath sources (targetRepo target) path
    content <- sourceFile sources (targetRepo target) own
    pure $ case content of
      Nothing -> Left (T.pack path <> " is not readable in " <> targetRepo target <> " at " <> shortSha target)
      Just text -> do
        sliced <- lineSlice from to (shownFile (T.pack own) text)
        pure
          ( verified
              input
              Harness
              (standingAt target)
              (T.pack path <> " " <> linesWords from to <> " at " <> targetRepo target <> "@" <> shortSha target)
              (quoteText sliced)
              [blobUrl (targetRepo target) (targetSha target) (T.pack own) (Just (from, to))]
          )

-- | Whether a path is in the delivered tree. A folder counts when a file of
-- the tree lies under it.
verifyFile :: Sources -> Facts -> ClaimInput -> Text -> FilePath -> Bool -> IO (Either Text VerifiedClaim)
verifyFile sources facts input repo given present = case targetOf facts repo of
  Nothing -> pure (Left (repo <> " is not a delivered repository in this review"))
  Just target -> case normalizePath given of
    Nothing -> pure (Left "a path names a file or a folder from the repository root")
    Just path
      | not present, Left why <- chosenWords (T.pack path) -> pure (Left why)
    Just path -> case sourceFiles sources (targetRepo target) of
      Nothing -> pure (Left (unreadCode target))
      Just files ->
        let own = ownPath files path
            where_ = targetRepo target <> "@" <> shortSha target
         in if isJust own /= present
              then pure (Left (T.pack path <> (if present then " is not in the tree" else " is in the tree")))
              else
                pure
                  ( Right
                      ( verified
                          input
                          Harness
                          (standingAt target)
                          (T.pack path <> (if present then " is in " else " is not in ") <> where_)
                          Nothing
                          [ case own of
                              Just file | file `elem` files -> blobUrl (targetRepo target) (targetSha target) (T.pack file) Nothing
                              _ -> treeUrl (targetRepo target) (targetSha target)
                          ]
                      )
                  )

-- | Whether a name occurs in the delivered code. A present name must occur
-- as a whole word; an absent one must occur nowhere. A list of files cannot
-- show that a name is missing, so an absence says it is the bot's own
-- search and names the folders of the repository that the search skips, and
-- its source is the tree the search read.
verifyName :: Sources -> Facts -> ClaimInput -> Text -> Text -> Bool -> IO (Either Text VerifiedClaim)
verifyName sources facts input repo given present
  | T.null (T.strip name) = pure (Left "a name to search for is needed")
  | not present, Left why <- chosenWords name = pure (Left why)
  | otherwise = case withFiles <$> targetOf facts repo of
      Nothing -> pure (Left (repo <> " is not a delivered repository in this review"))
      -- a search in code that was not read finds nothing, which shows no absence
      Just (target, Nothing) -> pure (Left (unreadCode target))
      Just (target, Just files) -> do
        hits <- sourceSearch sources (targetRepo target) name
        let good = wholeWordHits name hits
            where_ = targetRepo target <> "@" <> shortSha target
            stopped = if length hits < searchCap then "" else ", where the search stopped at " <> T.pack (show searchCap) <> " lines"
            -- the folders stand before the repository, since the comment cuts the words of a link at 80 characters
            searched = case nubOrd (concatMap skippedFolders files) of
              [] -> " in the text files at "
              folders -> " outside the " <> sentenceList (map T.pack folders) <> " folders of "
        if present
          then case good of
            [] -> pure (Left (name <> " is not found as a whole word" <> searched <> where_ <> stopped))
            first : _ ->
              pure
                ( Right
                    ( verified
                        input
                        Harness
                        (standingAt target)
                        (name <> " occurs at " <> T.pack (hitPath first) <> ":" <> T.pack (show (hitLine first)) <> " in " <> where_)
                        (quoteText (T.intercalate "\n" [showHit hit | hit <- take 5 good]))
                        [blobUrl (targetRepo target) (targetSha target) (T.pack (hitPath hit)) (Just (hitLine hit, hitLine hit)) | hit <- take 3 good]
                    )
                )
          else case hits of
            -- without the place, whose path is the team's word; search_code shows it in a data block
            _ : _ ->
              pure (Left (name <> " is in " <> where_ <> ", so it is not absent; present true needs it as a whole word"))
            [] ->
              pure
                ( Right
                    ( verified
                        input
                        Harness
                        (standingAt target)
                        ("the bot's search finds no " <> name <> searched <> where_)
                        Nothing
                        [treeUrl (targetRepo target) (targetSha target)]
                    )
                )
  where
    -- the search leaves out the characters a reader does not see, so the name is read without them too
    name = shownChars given
    withFiles target = (target, sourceFiles sources (targetRepo target))
    showHit hit = T.pack (show (hitLine hit)) <> ": " <> hitText hit

-- | Why a claim about code that could not be read is refused.
unreadCode :: Target -> Text
unreadCode target = "the delivered code of " <> targetRepo target <> " could not be read"

shortSha :: Target -> Text
shortSha target = T.take 12 (targetSha target)
