module Dfreview.Eval.CompositionSpec (spec) where

import Data.Set qualified as Set
import Dfreview.Eval.Composition
import Dfreview.Types.Check (Status (..))
import Dfreview.Types.Sandbox (LogFile (..), Network (..), RunRecord (..), Signed (..))
import Test.Hspec

-- | A scored milestone, with or without LocalNet steps, whose run the
-- grader started.
scored :: Bool -> Int -> Measured
scored localnet issue =
  Measured
    { measuredIssue = issue
    , measuredMilestone = Nothing
    , measuredRevealed = True
    , measuredLocalnet = localnet
    , measuredStarter = Just "grader"
    , measuredTeamStaff = False
    }

-- | A milestone whose lines the grader has not seen yet.
unrevealed :: Int -> Measured
unrevealed issue = (scored False issue){measuredRevealed = False}

-- | A scored milestone with LocalNet steps, whose run staff of one of the
-- teams started.
byStaff :: Int -> Measured
byStaff issue = (scored True issue){measuredStarter = Just "staff", measuredTeamStaff = True}

-- | A scored issue of the milestone 98/1.
twin :: Bool -> Int -> Measured
twin localnet issue = (scored localnet issue){measuredMilestone = Just "98/1"}

-- | This grant's own issue is 900; 800 is another grant of one of the
-- teams; 700 is held out.
made :: [Measured] -> Composition
made = composition (Set.fromList [900]) (Set.fromList [800, 900]) (Just (Set.fromList [700]))

-- | Ten milestones of other grants, three of them with LocalNet steps.
others :: [Measured]
others = map (scored True) [1, 2, 3] <> map (scored False) [4 .. 10]

spec :: Spec
spec = describe "Dfreview.Eval.Composition" $ do
  it "is enough with the own delivery, ten other milestones and three LocalNet runs" $ do
    let result = made (scored False 900 : others)
    compositionProblems result `shouldBe` []
    compositionOwn result `shouldBe` [900]
    length (compositionOther result) `shouldBe` 10
    compositionLocalnet result `shouldBe` [1, 2, 3]

  it "is not enough without this grant's own delivery" $
    meetsComposition (made others) `shouldBe` False

  it "is not enough with nine other milestones" $
    meetsComposition (made (scored False 900 : drop 1 (reverse others))) `shouldBe` False

  it "is not enough with two LocalNet runs" $
    meetsComposition (made (scored False 900 : scored False 1 : drop 1 others)) `shouldBe` False

  it "does not count a held-out milestone or another grant of the teams" $ do
    let result = made (scored False 900 : scored True 700 : scored True 800 : drop 2 others)
    compositionNotCounted result `shouldBe` [700, 800]
    length (compositionOther result) `shouldBe` 8
    meetsComposition result `shouldBe` False

  it "does not count a milestone the grader has not seen the lines of" $ do
    let result = made (scored False 900 : unrevealed 10 : take 9 others)
    compositionUnrevealed result `shouldBe` [10]
    length (compositionOther result) `shouldBe` 9
    meetsComposition result `shouldBe` False

  it "does not count a run that staff of either team started or that names nobody, but for this grant's own" $ do
    let result = made (byStaff 900 : byStaff 11 : (scored True 12){measuredStarter = Nothing} : drop 1 others)
    compositionOwn result `shouldBe` [900]
    compositionNotCounted result `shouldBe` [11, 12]
    length (compositionOther result) `shouldBe` 9

  it "takes a run whose starter is an empty login as one that names nobody" $
    compositionNotCounted (made (scored False 900 : (scored True 11){measuredStarter = Just ""} : others)) `shouldBe` [11]

  it "counts two issues of one milestone once, by the one with LocalNet steps" $ do
    let result = made (scored False 900 : twin False 11 : twin True 12 : drop 3 others)
    compositionNotCounted result `shouldBe` [11]
    compositionLocalnet result `shouldBe` [12]
    length (compositionOther result) `shouldBe` 8

  it "counts the lower number of two issues of one milestone when LocalNet steps do not decide" $ do
    let result = made (scored False 900 : twin True 12 : twin True 11 : others)
    compositionNotCounted result `shouldBe` [12]
    compositionOther result `shouldBe` [1 .. 11]

  it "counts a milestone by the issue whose run the grader started, though staff's run of its twin has the LocalNet steps" $ do
    let result = made (scored False 900 : (byStaff 11){measuredMilestone = Just "98/1"} : twin False 12 : others)
    compositionNotCounted result `shouldBe` [11]
    compositionOther result `shouldBe` [1 .. 10] <> [12]
    compositionLocalnet result `shouldBe` [1, 2, 3]

  it "says once of each run that does not count why it does not" $ do
    compositionProblems (made (scored False 900 : byStaff 700 : byStaff 11 : twin True 12 : twin True 13 : others))
      `shouldBe` [ "Issue #700 does not count: held out, or one of the two teams' own milestones."
                 , "Issue #11 does not count: staff of either team started the run, the run names nobody who started it, or its start does not record whether staff did."
                 , "Issue #13 does not count: another scored issue of the same milestone counts."
                 ]
    compositionProblems (made (scored False 900 : byStaff 700 : scored True 800 : byStaff 11 : (byStaff 14){measuredStarter = Nothing} : map (twin True) [12, 13, 15] <> others))
      `shouldBe` [ "Issues #700, #800 do not count: held out, or one of the two teams' own milestones."
                 , "Issues #11, #14 do not count: staff of either team started the run, the run names nobody who started it, or its start does not record whether staff did."
                 , "Issues #13, #15 do not count: another scored issue of the same milestone counts."
                 ]

  it "says what the measurement still lacks, of no milestone, of one and of several" $ do
    compositionProblems (made [])
      `shouldBe` [ "This milestone's own delivery is not among the scored milestones."
                 , "Only 0 milestones of other grants were scored; the Milestone 1 row needs at least 10."
                 , "The bot ran LocalNet steps on only 0 of them; the Milestone 1 row needs at least 3."
                 ]
    compositionProblems (made [scored False 900, scored False 1, unrevealed 11])
      `shouldBe` [ "Only 1 milestone of other grants was scored; the Milestone 1 row needs at least 10."
                 , "The bot ran LocalNet steps on only 0 of them; the Milestone 1 row needs at least 3."
                 , "Issue #11 has no second sheet yet, so its lines are not scored."
                 ]
    compositionProblems (made [scored False 900, scored True 1, scored True 2, unrevealed 11, unrevealed 12])
      `shouldBe` [ "Only 2 milestones of other grants were scored; the Milestone 1 row needs at least 10."
                 , "The bot ran LocalNet steps on only 2 of them; the Milestone 1 row needs at least 3."
                 , "Issues #11, #12 have no second sheet yet, so their lines are not scored."
                 ]

  it "is not enough while there is no draw to show what is held out" $
    compositionProblems (composition (Set.fromList [900]) Set.empty Nothing (scored False 900 : others))
      `shouldBe` ["There is no draw yet, so nothing shows that the scored milestones are outside the held-out 20."]

  it "refuses a second run of an issue, which would add its lines again, and names each such issue once" $ do
    sameIssueProblems (scored False 900 : others) `shouldBe` []
    sameIssueProblems (scored False 4 : byStaff 3 : scored True 3 : others)
      `shouldBe` [ "more than one run folder is of issue 3, and the score takes one for each issue"
                 , "more than one run folder is of issue 4, and the score takes one for each issue"
                 ]

  it "totals the lines of the milestones that count, and of no other run" $ do
    let runs = scored False 900 : scored True 700 : byStaff 11 : twin False 12 : twin True 13 : others
    countedLines (made runs) [(m, measuredIssue m) | m <- runs] `shouldBe` 900 : 13 : [1 .. 10]

  describe "groupsOf and problemsOf" $ do
    let groups = groupsOf (Set.fromList [900]) (Set.fromList [800, 900]) (Just (Set.fromList [700]))
    it "puts in the twins a scored issue whose milestone another issue counts for" $
      map measuredIssue (groupTwins (groups (scored True 900 : twin True 41 : twin False 42 : others))) `shouldBe` [42]

    it "says there is no draw yet only when there is none" $ do
      let enough = groups (scored True 900 : others)
          noDraw = "There is no draw yet, so nothing shows that the scored milestones are outside the held-out 20."
      problemsOf (Just (Set.fromList [700])) enough `shouldBe` []
      problemsOf Nothing enough `shouldBe` [noDraw]

  describe "showsLocalnet" $ do
    it "takes a LocalNet run with a log that passed or failed" $
      map (showsLocalnet . localnetRun) [Pass, Fail] `shouldBe` [True, True]

    it "does not take a run that could show nothing, one without a log, or one on another network" $
      map showsLocalnet [localnetRun Unverified, (localnetRun Pass){recordLog = Nothing}, (localnetRun Pass){recordNetwork = Offline}]
        `shouldBe` [False, False, False]

  describe "ranOnLocalnet" $
    it "takes no LocalNet run from a payload that is not a test host's result" $
      ranOnLocalnet Signed{signedPayload = "not a result", signedSignature = Nothing} `shouldBe` False

-- | A run on the review's LocalNet, with its log, that ended so.
localnetRun :: Status -> RunRecord
localnetRun status =
  RunRecord
    { recordId = "r1"
    , recordRepo = "acme/widget"
    , recordSha = "a1b2c3"
    , recordCommand = "make localnet-test"
    , recordStatus = status
    , recordDetail = "how it ended"
    , recordExit = Nothing
    , recordTimedOut = False
    , recordNetwork = Localnet
    , recordTests = Nothing
    , recordLog = Just LogFile{logName = "r1.log", logBytes = 10, logSha256 = "00"}
    }
