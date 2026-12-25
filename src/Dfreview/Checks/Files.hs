-- | MS-FILES, MS-LICENSE and MS-CI: the repository paths the delivery report
-- names, a license file and the project's own CI, at each delivered commit.
-- The three are read from the same delivered tree and reported together. A
-- named document that no tree holds is asked for at the deployments the
-- report links.
module Dfreview.Checks.Files (fileChecks, pathChecks, servedDocuments, servedAt, servedAnswer, notAsked, servedChecks, licenseChecks) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (find, partition)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Attestations (isDelivered)
import Dfreview.Checks.Ci (ciChecks)
import Dfreview.Checks.Input (CheckInput (..), allTreesRead, deliveredTrees, fileUrl, markGuess, reportText, unreadRepos)
import Dfreview.Checks.Paths (candidatePaths, licenseFile, mayBeServed, pathInFiles)
import Dfreview.Checks.Url (dropScheme)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Evidence.Signals.Kinds (deploymentLinks)
import Dfreview.Http (Response (..), escapedPart, httpGet)
import Dfreview.Markdown (codeSpans, ownText)
import Dfreview.Page (answeredPage)
import Dfreview.Regex (Regex, firstMatch, regex)
import Dfreview.Text (isAre, mentioned, plural, sentenceList)
import Dfreview.Types.Check (Check (..), CheckCode (..), Severity (..), Status (..), reportNames)
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..))
import Dfreview.Verify.Claims.Common (treeUrl)
import Network.URI (URI (..), escapeURIString, isAllowedInURI, nullURI, parseURI, relativeTo)

-- | The file, license and CI checks of the delivery.
fileChecks :: CheckInput -> IO [Check]
fileChecks input = do
  let rules = inputRules input
      unresolved = inputUnresolved input
      trees = deliveredTrees input
      (served, paths) = servedDocuments (reportPaths input) unresolved trees
      (asked, total) = servedAt (reportText (inputContext input)) served
  answers <- mapM (\url -> servedAnswer (map fst trees) url <$> httpGet (inputHttp input) url) asked
  ci <- ciChecks input
  pure $
    pathChecks rules paths unresolved trees
      <> servedChecks rules trees served (notAsked asked total <> answers)
      <> licenseChecks rules trees
      <> ci

-- | The paths the report names in code spans.
reportPaths :: CheckInput -> [Text]
reportPaths input =
  candidatePaths
    [ spanText
    | comment <- contextDelivery (inputContext input)
    , (_, spanText) <- codeSpans (ownText (reportBody comment))
    ]

-- | The paths named in the report, split into those a delivered tree holds
-- and those it does not. A path may be written with the repository name in
-- front; that prefix is not part of the path in the tree. While a delivered
-- tree could not be read, or the delivered commit of a repository is not
-- known, a path the others do not hold may be in it, so it is unverified
-- rather than missing. So is every path when no delivered repository was
-- identified.
pathChecks :: Rules -> [Text] -> [Text] -> [(Target, Maybe [FilePath])] -> [Check]
pathChecks rules named unresolved trees
  | null named = []
  | allTreesRead trees unresolved = passChecks <> failChecks
  | otherwise = passChecks <> unreadChecks
  where
    readable = [(target, files) | (target, Just files) <- trees]
    unread = unreadRepos trees unresolved
    (found, missing) = partition holds named
    holds path = any (\(_, files) -> inTree files path) readable
    inTree files path = pathInFiles files (stripRepoPrefix path readable)
    at = deliveredAt readable
    -- the pass names the trees that hold a found path, not every tree
    holding = [tree | tree@(_, files) <- readable, any (inTree files) found]
    passChecks =
      [ check rules "MS-FILES" Pass (plural (length found) "path") (mentioned found <> " found in " <> deliveredAt holding <> ".")
      | not (null found)
      ]
    failChecks =
      [ ( check
            rules
            "MS-FILES"
            Fail
            (plural (length missing) "path" <> " missing")
            (theReportNames missing <> ", which " <> isAre (length missing) <> " not in " <> at <> ".")
        )
          { checkCode = Just Absent
          }
      | not (null missing)
      ]
    unreadChecks =
      [ check rules "MS-FILES" Unverified (plural (length missing) "path" <> " not known") (theReportNames missing <> whyNotKnown)
      | not (null missing)
      ]
    whyNotKnown
      | null unread = ", and no delivered repository was identified, so nothing was looked up."
      | otherwise =
          (if null readable then "" else ", which " <> isAre (length missing) <> " not in " <> at)
            <> "; the delivered code of "
            <> sentenceList unread
            <> " could not be read."

-- | The start of a sentence on paths of the report.
theReportNames :: [Text] -> Text
theReportNames = reportNames . mentioned

-- | The named documents that a deployment may serve ('mayBeServed') and that
-- no tree holds, and the other paths. While a tree that may hold such a
-- document could not be read, all are among the others.
servedDocuments :: [Text] -> [Text] -> [(Target, Maybe [FilePath])] -> ([Text], [Text])
servedDocuments named unresolved trees
  | allTreesRead trees unresolved = partition served named
  | otherwise = ([], named)
  where
    served path = mayBeServed path && not (any (`pathInFiles` path) files)
    files = [held | (_, Just held) <- trees]

-- | The most addresses that are asked for the documents of one report: as
-- many answers as the comment's line has room for.
askedAtMost :: Int
askedAtMost = 3

-- | The address of each document at the root of each deployment the report
-- links, once whatever the case of the host and the scheme: the first ones,
-- up to 'askedAtMost', and how many addresses there are. A link that cannot
-- be read as an address is left out.
servedAt :: Text -> [Text] -> ([Text], Int)
servedAt report documents = (take askedAtMost addresses, length addresses)
  where
    addresses = [T.pack (show (atRoot document `relativeTo` site)) | site <- sites, document <- documents]
    atRoot document = nullURI{uriPath = "/" <> T.unpack (escapedPart document)}
    sites = nubOrdOn uriAuthority (mapMaybe (readAddress . snd) (deploymentLinks report))
    -- in lower case, since nothing after the host and its port is used
    readAddress = parseURI . escapeURIString isAllowedInURI . T.unpack . T.toLower

-- | What an address answered for a document, in one sentence, and whether
-- the commit it gives is one of the delivered commits. A web page is no such
-- document: a deployment may give its own for every address.
servedAnswer :: [Target] -> Text -> Either Text Response -> Text
servedAnswer targets url answer =
  dropScheme url <> case answer of
    Right response
      | not ("html" `T.isInfixOf` T.toLower (responseContentType response))
      , Right (_, text) <- answeredPage response ->
          maybe " is there, and the review found no commit in it." given (firstMatch commitPattern text)
    _ -> " could not be read."
  where
    given commit =
      " gives commit "
        <> T.take 12 commit
        <> (if isDelivered targets commit then ", a delivered commit." else ", not a delivered commit.")

-- | A commit hash that stands alone, short or full: no number, and no part
-- of a longer identifier.
commitPattern :: Regex
commitPattern = regex "(?<![\\w-])(?=[0-9]*[a-f])(?:[0-9a-f]{40}|[0-9a-f]{7,12})(?![\\w-])"

-- | How many of the addresses were asked, where not all were.
notAsked :: [Text] -> Int -> [Text]
notAsked asked total =
  [ "Only the first " <> T.pack (show count) <> " of " <> T.pack (show total) <> " addresses were asked."
  | let count = length asked
  , count < total
  ]

-- | The check of the documents a deployment may serve, with the answers, or
-- with where such a document may be when no deployment was asked. It is
-- marked when a delivered commit is a guess, since the answers are held to
-- the delivered commits.
servedChecks :: Rules -> [(Target, Maybe [FilePath])] -> [Text] -> [Text] -> [Check]
servedChecks rules trees served answers =
  [ markGuess trees . check rules "MS-FILES" Unverified (plural (length served) "document" <> " not in the delivered code") $
      T.unwords ((theReportNames served <> ", which no delivered tree holds" <> ending) : answers)
  | not (null served)
  ]
  where
    ending = if null answers then "; such a document may be one a deployment serves or a build writes." else "."

deliveredAt :: [(Target, [FilePath])] -> Text
deliveredAt trees =
  sentenceList [targetRepo target <> " at " <> T.take 12 (targetSha target) | (target, _) <- trees]

-- | A report may write @owner\/name\/src\/A.hs@; the tree holds @src\/A.hs@.
stripRepoPrefix :: Text -> [(Target, [FilePath])] -> Text
stripRepoPrefix path trees =
  case find (\target -> prefixOf (T.toLower (targetRepo target)) (T.toLower path)) (map fst trees) of
    Just target -> T.drop (T.length (targetRepo target) + 1) path
    Nothing -> path
  where
    prefixOf prefix text = (prefix <> "/") `T.isPrefixOf` text

-- | The root license file of each delivered tree; unverified for a tree
-- that could not be read.
licenseChecks :: Rules -> [(Target, Maybe [FilePath])] -> [Check]
licenseChecks rules trees = concatMap one trees
  where
    one (target, Nothing) =
      [check rules "MS-LICENSE" Unverified (targetRepo target) ("The delivered code of " <> targetRepo target <> " at " <> T.take 12 (targetSha target) <> " could not be read.")]
    one (target, Just files) =
      let repo = targetRepo target
          short = T.take 12 (targetSha target)
       in case licenseFile files of
            Just file ->
              [ (check rules "MS-LICENSE" Pass repo (T.pack file <> " is in " <> repo <> " at " <> short <> "."))
                  { checkUrl = Just (fileUrl target file Nothing)
                  }
              ]
            Nothing ->
              [ ( check
                    rules
                    "MS-LICENSE"
                    Fail
                    repo
                    (repo <> " has no license file at the delivered commit " <> short <> ".")
                )
                  { checkSeverity = Minor
                  , checkUrl = Just (treeUrl repo (targetSha target))
                  }
              ]
