-- | Reading the proposal file a PR changes: the files of the PR that could hold a
-- proposal, the newest text at or before the cutoff or the PR's head, and the
-- Champion and Organization fields of an approved text. A file renamed since it
-- was approved is followed to its new path, so an amendment is not lost by the
-- rename that came with it. The deciding rules for which files count and what to
-- read are pure; the reads themselves are thin.
module Dfreview.Spec.Proposal
  ( Loaded (..)
  , ReadResult (..)
  , readProposal
  , commitsPath
  , withoutCommit
  ) where

import Data.Aeson (FromJSON (..), withObject, (.:))
import Data.Char (chr, isAlphaNum, ord)
import Data.Maybe (catMaybes, isJust)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Time (UTCTime)
import Dfreview.GitHub
  ( GhError (..)
  , GitHub
  , Pull (..)
  , describeError
  , failRead
  , getPull
  , ghGet
  , ghGetAll
  , ghRaw
  )
import Dfreview.Spec.Proposal.File (CommitFiles (..), proposalFiles, renamedTo)
import Dfreview.Text (isoSeconds)
import Dfreview.Types.Milestone (Proposal (..))

-- | The Fund's own repository.
fundRepository :: Text
fundRepository = "canton-foundation/canton-dev-fund"

newtype CommitRef = CommitRef {commitRefSha :: Text}

instance FromJSON CommitRef where
  parseJSON = withObject "commit" $ \o -> CommitRef <$> o .: "sha"

-- | A proposal file read.
newtype Loaded = Loaded
  { loadedProposal :: Proposal
  -- ^ The file, with its section still to be tied.
  }
  deriving stock (Eq, Show)

-- | What a PR the issue names gave: its proposal files, or why it gave none.
data ReadResult
  = -- | The proposal files read, and the notes their reading made.
    ReadFiles [Loaded] [Text]
  | -- | Why there is no proposal file, and the notes made on the way.
    ReadNone Text [Text]

-- | Read the proposal files of one PR. With a cutoff, a merged file is read at
-- its newest commit up to then; the head of an unmerged PR is not read.
readProposal :: GitHub -> Maybe UTCTime -> Int -> IO ReadResult
readProposal gh cutoff n = do
  pullResult <- getPull gh fundRepository n
  case pullResult of
    Left GhNotFound -> pure (ReadNone ("PR #" <> number n <> " was not found") [])
    Left err -> failRead ("PR #" <> number n) err
    Right pull -> do
      let merged = isJust (pullMergedAt pull) && isJust (pullMergeCommit pull)
      if not merged && isJust cutoff
        then
          pure
            ( ReadNone
                ("PR #" <> number n <> " is not merged, and the text its head had at the cutoff is not read")
                []
            )
        else do
          listed <- ghGetAll gh 3 ("repos/" <> fundRepository <> "/pulls/" <> number n <> "/files")
          case listed of
            Left (GhFailed message)
              | "longer than" `T.isInfixOf` message ->
                  pure
                    ( ReadNone
                        ( "PR #"
                            <> number n
                            <> " changes at least 300 files, so the bot cannot tell which of them is the grant's proposal"
                        )
                        []
                    )
            Left err -> failRead ("the files of PR #" <> number n) err
            Right files -> do
              let paths = proposalFiles files
              if null paths
                then pure (ReadNone ("PR #" <> number n <> " changes no proposal file") [])
                else
                  if length paths > 3
                    then
                      pure
                        ( ReadNone
                            ( "PR #"
                                <> number n
                                <> " changes "
                                <> number (length paths)
                                <> " proposal files, more than the 3 the bot reads, so it cannot tell which is the grant's"
                            )
                            []
                        )
                    else do
                      results <- mapM (readFileAt gh cutoff pull merged) paths
                      let (mayLoads, notesList) = unzip results
                          loads = catMaybes mayLoads
                          notes = concat notesList
                      if null loads
                        then pure (ReadNone ("the proposal file of PR #" <> number n <> " could not be read") notes)
                        else pure (ReadFiles loads notes)

-- | Read one file at the place the PR says: the merge commit or the default
-- branch's current text, or the PR's head.
readFileAt :: GitHub -> Maybe UTCTime -> Pull -> Bool -> Text -> IO (Maybe Loaded, [Text])
readFileAt gh cutoff pull merged path
  | merged = do
      (found, notes) <- readMerged gh cutoff pull path
      let load (txt, commit, readAt) = makeProposal pull readAt commit txt
      pure (load <$> found, notes)
  | otherwise = do
      let headSha = pullHeadSha pull
      answer <- ghRaw gh fundRepository headSha (T.unpack path)
      case answer of
        Right txt -> pure (Just (makeProposal pull path headSha txt), [nobodyApproved (pullNumber pull) headSha])
        Left GhNotFound -> do
          answer' <- ghRaw gh fundRepository ("refs/pull/" <> number (pullNumber pull) <> "/head") (T.unpack path)
          case answer' of
            Right txt ->
              pure
                ( Just (makeProposal pull path ("refs/pull/" <> number (pullNumber pull) <> "/head") txt)
                , [nobodyApproved (pullNumber pull) headSha]
                )
            Left GhNotFound -> pure (Nothing, [path <> " could not be read at the head of PR #" <> number (pullNumber pull)])
            Left err -> failRead path err
        Left err -> failRead path err

-- | The proposal file's newest text at or before the cutoff, the commit it was
-- read at, and the path it was read at, which is not the path asked for once a
-- rename has been followed. A file renamed since it was approved is followed to its new path:
-- the amendment that renamed it is part of the record, and the commit that took
-- the old path away names the new one. A file that cannot be found is read at the
-- merge commit, which is the approved text.
readMerged :: GitHub -> Maybe UTCTime -> Pull -> Text -> IO (Maybe (Text, Text, Text), [Text])
readMerged gh cutoff pull path = atPath path [] (0 :: Int)
  where
    atPath here notes hops = do
      commits <- ghGet gh (commitsPath here cutoff)
      case commits of
        Left err -> failRead ("the commits of " <> here) err
        Right (c : _) -> readHere here (commitRefSha c) notes hops
        Right [] -> case withoutCommit cutoff here of
          Right ref -> readHere here ref notes hops
          Left note -> pure (Nothing, notes <> [note])

    readHere here ref notes hops = do
      answer <- ghRaw gh fundRepository ref (T.unpack here)
      case answer of
        Right txt -> pure (Just (txt, ref, here), notes)
        Left GhNotFound -> hop here ref notes hops
        Left err -> failRead here err

    -- The path is gone at that commit. A rename says where the file went, and a
    -- hop stays at or before the cutoff: the commit came from a listing the
    -- cutoff bounded, and the new path is listed under the cutoff again.
    hop here ref notes hops
      | hops >= maxRenames = fallback notes
      | otherwise = do
          renamed <- renameInCommit here ref 1
          case renamed of
            Left err -> fallback (notes <> [describeError err])
            Right Nothing -> fallback notes
            Right (Just new) ->
              atPath
                new
                (notes <> [here <> " was renamed to " <> new <> ", so the text at its new path is read"])
                (hops + 1)

    -- A commit names its files in pages, so the rename that took the path away
    -- may be on a later page than the first. Pages are read until one comes back
    -- with no files in it, or until the last page worth asking for.
    renameInCommit here ref page
      | page > maxFilePages = pure (Right Nothing)
      | otherwise = do
          answer <- ghGet gh (commitPath ref page)
          case answer of
            Left err -> pure (Left err)
            Right (CommitFiles []) -> pure (Right Nothing)
            Right (CommitFiles files) -> case renamedTo files here of
              Just new -> pure (Right (Just new))
              Nothing -> renameInCommit here ref (page + 1)

    commitPath ref page =
      "repos/"
        <> fundRepository
        <> "/commits/"
        <> ref
        <> "?per_page=100&page="
        <> T.pack (show page)

    -- The approved text, at the path the proposal PR wrote it to.
    fallback notes = case pullMergeCommit pull of
      Nothing -> pure (Nothing, notes)
      Just sha -> do
        answer <- ghRaw gh fundRepository sha (T.unpack path)
        case answer of
          Right txt ->
            pure
              ( Just (txt, sha, path)
              , notes <> ["the file is not on the default branch, so the merge commit is read"]
              )
          Left GhNotFound -> pure (Nothing, notes)
          Left err -> failRead path err

-- | How many renames a proposal file is followed through before the bot reads
-- the approved text instead. An amendment that renames a proposal renames it
-- once, so this is a guard against a history that goes round about.
maxRenames :: Int
maxRenames = 5

-- | How many pages of a commit's file list are read looking for a rename. A
-- commit that renamed a proposal renames it on one page of its list; this is a
-- guard against a read that never ends, not a claim about where the rename is.
maxFilePages :: Int
maxFilePages = 30

makeProposal :: Pull -> Text -> Text -> Text -> Loaded
makeProposal pull path commit txt =
  Loaded
    { loadedProposal =
        Proposal
          { proposalPr = pullNumber pull
          , proposalPath = T.unpack path
          , proposalCommit = commit
          , proposalText = txt
          , proposalAuthor = pullAuthor pull
          , proposalMergedAt = pullMergedAt pull
          , proposalSection = Nothing
          , proposalParts = []
          , proposalOutside = Nothing
          , proposalGrant = []
          }
    }

-- | What to read of a path GitHub lists no commit of: without a cutoff,
-- the default branch's text (@HEAD@); with one, nothing, and the note that
-- says why.
withoutCommit :: Maybe UTCTime -> Text -> Either Text Text
withoutCommit cutoff here = case cutoff of
  Nothing -> Right "HEAD"
  Just _ -> Left ("no commit of " <> here <> " is at or before the cutoff")

commitsPath :: Text -> Maybe UTCTime -> Text
commitsPath path cutoff =
  "repos/"
    <> fundRepository
    <> "/commits?path="
    <> encodeQuery path
    <> maybe "" (\t -> "&until=" <> encodeQuery (isoSeconds t)) cutoff
    <> "&per_page=1"

encodeQuery :: Text -> Text
encodeQuery = T.concatMap encodeChar
  where
    encodeChar c
      | isAlphaNum c || c `elem` ("-._~/" :: String) = T.singleton c
      | otherwise = "%" <> hexDigit (ord c `div` 16) <> hexDigit (ord c `mod` 16)
    hexDigit n
      | n < 10 = T.singleton (chr (ord '0' + n))
      | otherwise = T.singleton (chr (ord 'A' + n - 10))

nobodyApproved :: Int -> Text -> Text
nobodyApproved n commit =
  "PR #"
    <> number n
    <> " is not merged: the text at "
    <> T.take 12 commit
    <> " is read, and nobody has approved it"

number :: Int -> Text
number = T.pack . show
