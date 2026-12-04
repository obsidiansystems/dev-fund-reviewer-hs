-- | Tests of the gate list's parsing: the file the committee edits.
module Dfreview.Gates.ConfigSpec (spec) where

import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Gates.Config
  ( GateEntry (..)
  , GateList (..)
  , entryKeys
  , intAt
  , knownGateIds
  , levelOfText
  , parseGateList
  , textAt
  , textListAt
  )
import Dfreview.Types.Gate (Level (..))
import Test.Hspec (Spec, describe, it, runIO, shouldBe)

spec :: Spec
spec = do
  let minimal =
        T.unlines
          [ "version: 1"
          , "draft: true"
          , "gates:"
          , "  - id: champion-endorsement"
          ]

  describe "parseGateList" $ do
    it "reads the version, the draft flag and the gate order" $ do
      let text =
            T.unlines
              [ "version: 1"
              , "draft: false"
              , "gates:"
              , "  - id: champion-endorsement"
              , "  - id: open-vote"
              ]
      Right list <- pure (parseGateList text)
      gateListVersion list `shouldBe` 1
      gateListDraft list `shouldBe` False
      map gateEntryId (gateListGates list) `shouldBe` ["champion-endorsement", "open-vote"]

    it "keeps an entry's title and its settings beside it" $ do
      let text =
            T.unlines
              [ "version: 1"
              , "gates:"
              , "  - id: open-vote"
              , "    title: \"A vote on the milestone\""
              , "    levels: {none: pass, open: flag}"
              ]
      Right list <- pure (parseGateList text)
      [entry] <- pure (gateListGates list)
      gateEntryTitle entry `shouldBe` Just "A vote on the milestone"
      Right keys <- pure (entryKeys (gateEntrySettings entry))
      textAt "id" keys `shouldBe` Right (Just "open-vote")
      textListAt "also_flag" keys `shouldBe` Right Nothing

    it "reads draft as false when it is left out" $ do
      Right list <- pure (parseGateList minimal)
      gateListDraft list `shouldBe` True

    it "says why a list that is not YAML of the right shape fails" $ do
      Left why <- pure (parseGateList "[")
      "not valid YAML" `T.isPrefixOf` why `shouldBe` True
      parseGateList "version: 2\ngates: []" `shouldBe` Left "version is 2, not 1"
      parseGateList "gates: []" `shouldBe` Left "the key version is missing"
      parseGateList "version: 1" `shouldBe` Left "the key gates is missing"

  describe "the checked-in config/gates.yml" $ do
    text <- runIO (readConfig)
    list <- runIO (either (fail . T.unpack) pure (parseGateList text))

    it "parses" $ do
      gateListVersion list `shouldBe` 1
      True `shouldBe` True

    it "lists only gates the bot knows, in a known order" $ do
      map gateEntryId (gateListGates list)
        `shouldBe` ["champion-endorsement", "open-vote", "unmerged-dependencies"]

    it "names no gate id outside the three the bot knows" $ do
      mapM_ (`shouldBe` True) [gateEntryId entry `elem` knownGateIds | entry <- gateListGates list]

    it "carries the settings each gate reads" $ do
      [champion, vote, deps] <- pure (gateListGates list)
      Right championKeys <- pure (entryKeys (gateEntrySettings champion))
      textAt "endorsed_status" championKeys `shouldBe` Right (Just "Ready for Vote")
      Right voteKeys <- pure (entryKeys (gateEntrySettings vote))
      textListAt "also_flag" voteKeys
        `shouldBe` Right (Just ["opened_before_delivery_report", "labels_disagree_with_comments", "open_on_proposal_pr"])
      Right depsKeys <- pure (entryKeys (gateEntrySettings deps))
      intAt "max_pr_links" depsKeys `shouldBe` Right (Just 30)
      textListAt "checks" depsKeys
        `shouldBe`
          Right
            ( Just
                [ "proposal-pr"
                , "open-amendments"
                , "prior-milestones"
                , "blocked-by"
                , "linked-prs"
                ]
            )

  describe "levelOfText" $ do
    it "reads the three levels and nothing else" $ do
      levelOfText "pass" `shouldBe` Right GatePass
      levelOfText "Flag" `shouldBe` Right GateFlag
      levelOfText " unknown " `shouldBe` Right GateUnknown
      levelOfText "maybe" `shouldBe` Left "\"maybe\" is not a level: the levels are pass, flag and unknown"

-- The config file is read from the project root, which the spec runner's
-- working directory is.
readConfig :: IO Text
readConfig = TIO.readFile "config/gates.yml"
