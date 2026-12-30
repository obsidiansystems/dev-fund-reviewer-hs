-- | The three Fund-side lists: the examples in @fund/@ parse, the
-- organizations match by the names the Fund writes, and a login's capacity
-- follows the conflict rule.
module Dfreview.PeopleSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.People
import Dfreview.Types.People
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import Test.Hspec

-- | The project's root, so the tests read the example lists in @fund/@.
fundDir :: IO FilePath
fundDir = do
  root <- lookupEnv "DFREVIEW_ROOT"
  pure (fromMaybe "." root </> "fund")

exampleFile :: String -> IO Text
exampleFile name = do
  dir <- fundDir
  T.pack <$> readFile (dir </> name)

reviewers :: IO People
reviewers = do
  yaml <- exampleFile "reviewers.example.yml"
  pure (either (error . T.unpack) id (parseReviewers yaml (Just sigDirectory)))

sigDirectory :: Text
sigDirectory =
  T.unlines
    [ "## Wallet Apps"
    , ""
    , "| Name | Organization | GitHub |"
    , "|---|---|---|"
    , "| Ann Example | Example Labs | ann-example |"
    , "| Cid Example | FTP | cid-ftp |"
    , "| Dee Example | Bit Dynamics | @Dee-Example |"
    , "| Eve Example | Example Labs | [eve-example](https://github.com/eve-example) |"
    , "| Fay Example | Example Labs | Fay Example |"
    , ""
    , "## DAR Package Management & App Lifecycle"
    , ""
    , "| Name | Organization | GitHub |"
    , "|---|---|---|"
    , "| Dee Example | Gateway.FM | dee-example |"
    , "| Obi Example | Obsidian Systems | obi-example |"
    ]

reviewersWithSig :: IO People
reviewersWithSig = do
  yaml <- exampleFile "reviewers.example.yml"
  pure (either (error . T.unpack) id (parseReviewers yaml (Just sigDirectory)))

-- | The listed reviewers of a reviewers.yml that includes no SIG directory.
reviewersOf :: Text -> IO People
reviewersOf yaml = either (fail . T.unpack) pure (parseReviewers yaml Nothing)

spec :: Spec
spec = do
  describe "Dfreview.People" $ do
    it "parses the reviewers example" $ do
      people <- reviewers
      isReviewer people "hythloda" `shouldBe` True
      isReviewer people "HYTHLODA" `shouldBe` True
      isReviewer people "nobody-here" `shouldBe` False
      hasRole people Committee "shaul-da" `shouldBe` True
      hasRole people Foundation "pedrodneves" `shouldBe` True
      hasRole people DigitalAsset "guillaumedejenlis-da" `shouldBe` True
      isTeamStaff people "ali-abrar" `shouldBe` True

    it "adds the SIG directory rows as listed reviewers with role sig" $ do
      people <- reviewersWithSig
      isReviewer people "ann-example" `shouldBe` True
      hasRole people Sig "ann-example" `shouldBe` True
      isTeamStaff people "cid-ftp" `shouldBe` True
      isTeamStaff people "obi-example" `shouldBe` True
      hasRole people Sig "fay-example" `shouldBe` False

    it "gives a login in a SIG table and in a group of reviewers.yml both roles" $ do
      let yaml =
            T.unlines
              [ "version: 1"
              , "include:"
              , "  sig_directory: sig-directory.md"
              , "reviewers:"
              , "  committee:"
              , "    - {login: ann-example, org: \"Example Labs\"}"
              ]
      case parseReviewers yaml (Just sigDirectory) of
        Left why -> expectationFailure (T.unpack why)
        Right people -> do
          hasRole people Sig "ann-example" `shouldBe` True
          hasRole people Committee "ann-example" `shouldBe` True

    it "refuses reviewers.yml that includes the SIG directory without its text" $ do
      yaml <- exampleFile "reviewers.example.yml"
      parseReviewers yaml Nothing `shouldSatisfy` isLeft

    it "names the SIG directory that reviewers.yml includes" $ do
      yaml <- exampleFile "reviewers.example.yml"
      sigDirectoryPath yaml `shouldBe` Just "sig-directory.md"

    it "names no SIG directory when reviewers.yml includes none" $ do
      let yaml =
            T.unlines
              [ "version: 1"
              , "reviewers:"
              , "  foundation:"
              , "    - {login: ann-example, org: \"Canton Foundation\"}"
              ]
      sigDirectoryPath yaml `shouldBe` Nothing
      isLeft (parseReviewers yaml Nothing) `shouldBe` False

    it "keeps the team of a login listed twice when the entry read last gives none" $ do
      let yaml =
            T.unlines
              [ "teams:"
              , "  ftp: [\"FTP\"]"
              , "reviewers:"
              , "  foundation:"
              , "    - {login: ann-staff, org: \"FTP\"}"
              , "  committee:"
              , "    - {login: ann-staff, org: null}"
              ]
      people <- reviewersOf yaml
      isTeamStaff people "ann-staff" `shouldBe` True

    it "makes a login team staff by its team field alone" $ do
      let yaml = T.unlines ["reviewers:", "  committee:", "    - {login: obi-staff, org: null, team: obsidian}"]
      people <- reviewersOf yaml
      isTeamStaff people "obi-staff" `shouldBe` True

    it "refuses a login whose entries name two teams" $ do
      let yaml =
            T.unlines
              [ "reviewers:"
              , "  foundation:"
              , "    - {login: ann-staff, team: ftp}"
              , "  committee:"
              , "    - {login: ann-staff, team: obsidian}"
              ]
      parseReviewers yaml Nothing `shouldBe` Left "reviewers.yml: ann-staff has two teams"

    it "keeps the one team that a login written with capitals names twice" $ do
      let yaml =
            T.unlines
              [ "reviewers:"
              , "  foundation:"
              , "    - {login: Ann-Staff, team: ftp}"
              , "  committee:"
              , "    - {login: Ann-Staff, team: ftp}"
              ]
      people <- reviewersOf yaml
      isTeamStaff people "ann-staff" `shouldBe` True

    it "reads the team field before the team of the login's organization" $ do
      let yaml =
            T.unlines
              [ "teams:"
              , "  ftp: [\"FTP\"]"
              , "reviewers:"
              , "  committee:"
              , "    - {login: obi-staff, org: \"FTP\", team: obsidian}"
              ]
      people <- reviewersOf yaml
      fmap personTeam (Map.lookup "obi-staff" (peopleByLogin people)) `shouldBe` Just (Just Obsidian)

    it "parses the tagging example" $ do
      yaml <- exampleFile "tagging.example.yml"
      case parseTagging yaml of
        Left why -> fail (T.unpack why)
        Right tagging -> do
          taggingMaxTags tagging `shouldBe` 3
          tagsFor tagging ["daml-tooling"] ["A threat model is published."] `shouldBe` ["hrischuk-da", "mziolekda", "nycnewman"]
          tagsFor tagging ["wallet-apps"] [] `shouldBe` ["joel-da", "mjuchli-da"]
          tagsFor tagging [] ["nothing to match here"] `shouldBe` []

    it "never tags a login on the never list" $ do
      yaml <- exampleFile "tagging.example.yml"
      case parseTagging yaml of
        Left why -> fail (T.unpack why)
        Right tagging ->
          tagsFor tagging ["daml-tooling"] ["An audit is published.", "install the demo"]
            `shouldBe` ["hrischuk-da", "mziolekda", "jatinp26"]

    it "refuses a tagging list with max_tags outside 1..3" $ do
      parseTagging "max_tags: 4" `shouldSatisfy` isLeft
      parseTagging "max_tags: 0" `shouldSatisfy` isLeft

    it "parses the grantees example as an empty list of grants" $ do
      yaml <- exampleFile "grantees.example.yml"
      parseGrants yaml `shouldBe` Right []

    it "reads the grants of grantees.yml by their PR" $ do
      let yaml =
            T.unlines
              [ "grants:"
              , "  - pr: 42"
              , "    logins: [alice-dev, bob-dev]"
              , "    orgs: [\"Example Labs\"]"
              ]
      grants <- either (fail . T.unpack) pure (parseGrants yaml)
      case grants of
        [grant] -> do
          grantPr grant `shouldBe` 42
          grantLogins grant `shouldBe` ["alice-dev", "bob-dev"]
          grantOrgs grant `shouldBe` ["Example Labs"]
        _ -> fail "expected one grant"

    it "refuses grantees.yml that lists a PR twice" $ do
      let yaml =
            T.unlines
              [ "grants:"
              , "  - {pr: 42, logins: [alice-dev]}"
              , "  - {pr: 42, logins: [bob-dev]}"
              ]
      parseGrants yaml `shouldSatisfy` isLeft

    describe "sameOrg, by the names the Fund writes" $ do
      it "matches a short name to the longer name it starts" $ do
        sameOrg "Obsidian" "Obsidian Systems" `shouldBe` True
        sameOrg "FTP Tech" "FTP" `shouldBe` True
        sameOrg "Freename AG" "freename" `shouldBe` True
        sameOrg "Acme, Inc." "Acme" `shouldBe` True
        sameOrg "Bit Dynamics" "BitDynamics" `shouldBe` True

      it "matches without case and accents" $
        sameOrg "Zürich Labs" "Zurich Labs" `shouldBe` True

      it "matches the initials of a name of three words or more to it, and of no shorter one" $ do
        sameOrg "FCS" "Finoa Consensus Services GmbH" `shouldBe` True
        sameOrg "Finoa Consensus Services" "FCS" `shouldBe` True
        sameOrg "FC" "Finoa Consensus Services" `shouldBe` False
        sameOrg "DA" "Digital Asset" `shouldBe` False

      it "reads the parts of a name that names two organizations" $ do
        sameOrg "Obsidian Systems and FTP" "FTP" `shouldBe` True
        sameOrg "Denex / Cumberland" "Cumberland" `shouldBe` True

      it "does not match names that only share a legal form or a word" $ do
        sameOrg "Obsidian Systems" "Obsidian Labs" `shouldBe` False
        sameOrg "Acme, Inc." "Globex, Inc." `shouldBe` False
        sameOrg "Digital Asset" "Digital Assets Group" `shouldBe` False
        sameOrg "Edge & Node" "Node" `shouldBe` False

      it "never matches a placeholder, not even itself" $ do
        sameOrg "Independent" "Independent" `shouldBe` False
        sameOrg "N/A" "N/A" `shouldBe` False

    describe "capacity, with the conflict rule" $ do
      it "makes a listed reviewer from the grant's organization the grantee" $ do
        people <- reviewersWithSig
        capacity people [] ["Digital Asset"] "shaul-da" `shouldBe` AsGrantee
        capacity people [] ["Example Labs"] "shaul-da" `shouldBe` AsReviewer

      it "makes a listed reviewer from an organization a grant names the grantee" $ do
        people <- reviewersWithSig
        capacity people ["obi-example"] [] "obi-example" `shouldBe` AsGrantee

      it "keeps a grantee a grantee" $ do
        people <- reviewersWithSig
        capacity people ["alice-dev"] [] "alice-dev" `shouldBe` AsGrantee

      it "leaves everyone else other" $ do
        people <- reviewersWithSig
        capacity people [] [] "ann-example" `shouldBe` AsReviewer
        capacity people [] ["Example Labs"] "stranger" `shouldBe` AsOther
        capacity people [] ["Digital Asset"] "stranger" `shouldBe` AsOther

  describe "where a list is read from" $ do
    it "names the Fund's path for a review of a real grant" $
      listsFile False "reviewers" `shouldBe` ".github/dev-fund-reviewer/reviewers.yml"

    it "names the bot's own example file when the examples are asked for" $
      listsFile True "reviewers" `shouldBe` "fund/reviewers.example.yml"

    it "says whose list a verdict was worked from" $ do
      describeListsSource ListsFund `shouldBe` "the Fund's repository"
      describeListsSource (ListsExamples "fund/reviewers.example.yml")
        `shouldBe` "the bot's own example list fund/reviewers.example.yml"
  where
    isLeft (Left _) = True
    isLeft _ = False
