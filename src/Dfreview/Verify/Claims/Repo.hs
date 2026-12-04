-- | Claims about the delivered code: lines of a file, a file or folder in
-- the tree, and a name anywhere in the repository. Each reads the delivered
-- copy on disk through 'Sources' and fills what a reader can open.
module Dfreview.Verify.Claims.Repo
  ( verifyText
  , verifyFile
  , verifyName
  ) where

import Data.List (isPrefixOf)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Types.Claim (ClaimInput (..), Trust (..), VerifiedClaim)
import Dfreview.Types.Milestone (Target (..))
import Dfreview.Verify.Claims.Common
import Dfreview.Verify.Sources (Facts, Sources (..))
import Dfreview.Workspace (Hit (..))

-- | Lines of a file at the delivered commit.
verifyText :: Sources -> Facts -> ClaimInput -> IO (Either Text VerifiedClaim)
verifyText sources facts input@(TextAtRef repo path from to) = case targetOf facts repo of
  Nothing -> pure (Left (repo <> " is not a delivered repository in this review"))
  Just target -> do
    content <- sourceFile sources (targetRepo target) path
    pure $ case content of
      Nothing -> Left (T.pack path <> " is not readable in " <> targetRepo target <> " at " <> shortSha target)
      Just text -> do
        sliced <- lineSlice from to text
        pure
          ( verified
              input
              Harness
              (standingAt target)
              (T.pack (show (to - from + 1)) <> " lines of " <> T.pack path <> " at " <> targetRepo target <> "@" <> shortSha target)
              (quoteText sliced)
              [blobUrl (targetRepo target) (targetSha target) (T.pack path) (Just (from, to))]
          )
verifyText _ _ _ = pure (Left "a TEXT_AT_REF claim names lines of a file")

-- | Whether a path is in the delivered tree. A folder counts when a file of
-- the tree lies under it.
verifyFile :: Sources -> Facts -> ClaimInput -> IO (Either Text VerifiedClaim)
verifyFile sources facts input@(FileAtRef repo given present) = case targetOf facts repo of
  Nothing -> pure (Left (repo <> " is not a delivered repository in this review"))
  Just target -> case normalizePath given of
    Nothing -> pure (Left "a path names a file or a folder from the repository root")
    Just path -> case sourceFiles sources (targetRepo target) of
      Nothing -> pure (Left ("the delivered code of " <> targetRepo target <> " could not be read"))
      Just files ->
        let there = any (\file -> path == file || (path <> "/") `isPrefixOf` file) (map normalize files)
            exact = path `elem` map normalize files
            where_ = targetRepo target <> "@" <> shortSha target
         in if there /= present
              then pure (Left (T.pack path <> (if there then " is in the tree" else " is not in the tree")))
              else
                pure
                  ( Right
                      ( verified
                          input
                          Harness
                          (standingAt target)
                          (T.pack path <> (if present then " is in " else " is not in ") <> where_)
                          Nothing
                          [ if present && exact
                              then blobUrl (targetRepo target) (targetSha target) (T.pack path) Nothing
                              else treeUrl (targetRepo target) (targetSha target)
                          ]
                      )
                  )
  where
    normalize file = fromMaybe file (normalizePath file)
verifyFile _ _ _ = pure (Left "a FILE_AT_REF claim names a path and whether it is in the tree")

-- | Whether a name occurs in the delivered code. A present name must occur
-- as a whole word; an absent one must occur nowhere.
verifyName :: Sources -> Facts -> ClaimInput -> IO (Either Text VerifiedClaim)
verifyName sources facts input@(NameAtRef repo name present)
  | T.null (T.strip name) = pure (Left "a name to search for is needed")
  | otherwise = case targetOf facts repo of
      Nothing -> pure (Left (repo <> " is not a delivered repository in this review"))
      Just target -> do
        hits <- sourceSearch sources (targetRepo target) name
        let good = wholeWordHits name hits
            where_ = targetRepo target <> "@" <> shortSha target
        if present
          then case good of
            [] -> pure (Left (name <> " is not found as a whole word in " <> where_))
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
            first : _ -> pure (Left (name <> " is in " <> where_ <> " at " <> T.pack (hitPath first) <> ":" <> T.pack (show (hitLine first)) <> ", so present must be true"))
            [] ->
              pure
                ( Right
                    ( verified
                        input
                        Harness
                        (standingAt target)
                        (name <> " occurs nowhere in " <> where_)
                        Nothing
                        [treeUrl (targetRepo target) (targetSha target)]
                    )
                )
  where
    showHit hit = T.pack (show (hitLine hit)) <> ": " <> hitText hit
verifyName _ _ _ = pure (Left "a NAME_AT_REF claim names a name and whether it is there")

shortSha :: Target -> Text
shortSha target = T.take 12 (targetSha target)
