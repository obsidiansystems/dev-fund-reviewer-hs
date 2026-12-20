-- | MS-FILES, MS-LICENSE and MS-CI: the repository paths the delivery report
-- names, a license file and the project's own CI, at each delivered commit.
-- The three are read from the same delivered tree and reported together.
module Dfreview.Checks.Files (fileChecks, pathChecks, licenseChecks) where

import Data.List (find)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Ci (ciChecks)
import Dfreview.Checks.Input (CheckInput (..), deliveredTrees, unreadRepos)
import Dfreview.Checks.Paths (candidatePaths, licenseFile, mayBeServed, pathInFiles)
import Dfreview.Config.Rules (Rules, check)
import Dfreview.Markdown (codeSpans, ownText)
import Dfreview.Text (plural, sentenceList)
import Dfreview.Types.Check (Check (..), CheckCode (..), Severity (..), Status (..))
import Dfreview.Types.Milestone (Context (..), ReportComment (..), Target (..))

-- | The file, license and CI checks of the delivery.
fileChecks :: CheckInput -> IO [Check]
fileChecks input = do
  let trees = deliveredTrees input
      paths = reportPaths input
  ci <- ciChecks input
  pure (pathChecks (inputRules input) paths (inputUnresolved input) trees <> licenseChecks (inputRules input) trees <> ci)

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
-- tree could not be read, or the cited version of a delivered repository
-- could not be looked up, a path the others do not hold may be in it, so
-- it is unverified rather than missing. So is a document named in lower
-- case with no folder that no tree holds ('mayBeServed').
pathChecks :: Rules -> [Text] -> [Text] -> [(Target, Maybe [FilePath])] -> [Check]
pathChecks _ _ _ [] = []
pathChecks rules named unresolved trees
  | null named = []
  | otherwise = passChecks <> failChecks <> unreadChecks <> servedChecks
  where
    readable = [(target, files) | (target, Just files) <- trees]
    unread = unreadRepos trees unresolved
    found = [path | path <- named, holds path]
    missing = [path | path <- named, not (holds path), path `notElem` served]
    -- with every tree read, a document that may be served is still not known
    served = [path | null unread, path <- named, not (holds path), mayBeServed path]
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
            (plural (length missing) "path")
            ( "The delivery report names "
                <> mentioned missing
                <> ", which "
                <> isAre
                <> " not in "
                <> at
                <> "."
            )
        )
          { checkCode = Just Absent
          }
      | not (null missing)
      , null unread
      ]
    unreadChecks =
      [ check rules "MS-FILES" Unverified (plural (length missing) "path" <> " not known") $
          "The delivery report names "
            <> mentioned missing
            <> (if null readable then "" else ", which " <> isAre <> " not in " <> at)
            <> "; the delivered code of "
            <> sentenceList unread
            <> " could not be read."
      | not (null missing)
      , not (null unread)
      ]
    servedChecks =
      [ check rules "MS-FILES" Unverified (plural (length served) "document" <> " not known") $
          "The delivery report names "
            <> mentioned served
            <> ", which no delivered tree holds; such a document may be one a deployment serves or a build writes."
      | not (null served)
      ]
    isAre = if length missing == 1 then "is" else "are"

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
                  { checkUrl = Just ("https://github.com/" <> repo <> "/blob/" <> targetSha target <> "/" <> T.pack file)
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
                  , checkUrl = Just ("https://github.com/" <> repo <> "/tree/" <> targetSha target)
                  }
              ]

-- | A list of paths as one sentence names them.
mentioned :: [Text] -> Text
mentioned paths
  | length paths <= 8 = sentenceList paths
  | otherwise = sentenceList (take 8 paths) <> " and " <> T.pack (show (length paths - 8)) <> " more"
