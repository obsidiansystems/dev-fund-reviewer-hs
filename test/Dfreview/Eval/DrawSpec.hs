module Dfreview.Eval.DrawSpec (spec) where

import Data.Aeson (eitherDecodeStrict)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Eval.Draw
import Dfreview.Eval.Draw.Plan
import Dfreview.Eval.Draw.Pool
import Dfreview.Eval.Frame
import Dfreview.Eval.Ledger
import Dfreview.Json (encodePretty)
import Test.Hspec

-- Computed from eval/labels.json and eval/exclusions.json at the snapshot
-- of 2026-10-28: the in-scope, high-confidence, non-excluded issues with a
-- delivery comment.
eligibleAccepted :: [Int]
eligibleAccepted = [208, 209, 210, 243, 245, 247, 271, 284, 434, 436, 437, 477, 547, 561, 618]

eligibleSentBack :: [Int]
eligibleSentBack = [250]

frame :: IO Frame
frame = readFrame "eval/labels.json" >>= either (fail . T.unpack) pure

ledger :: IO Ledger
ledger = readLedger "eval/exclusions.json" >>= either (fail . T.unpack) pure

seedHex :: Text
seedHex = T.replicate 8 "0123abcd"

otherSeed :: Text
otherSeed = T.replicate 8 "4567ef90"

spec :: Spec
spec = describe "Dfreview.Eval.Draw" $ do
  describe "stratumOf" $
    it "admits a high-confidence label when the plan lowers sent-back to medium" $ do
      let plan = defaultPlan{planMinSentBack = Medium}
          sentBack = issue 1 Nothing LabelSentBack
      stratumOf plan sentBack `shouldBe` Just SentBack
      stratumOf plan sentBack{frameIssueConfidence = Just Medium} `shouldBe` Just SentBack
      stratumOf defaultPlan sentBack{frameIssueConfidence = Just Medium} `shouldBe` Nothing

  describe "pool on the real frame and ledger" $ do
    it "gives 15 eligible accepted and 1 eligible sent-back issue" $ do
      f <- frame
      l <- ledger
      let p = pool defaultPlan f l
      map frameIssueNumber (poolAccepted p) `shouldBe` eligibleAccepted
      map frameIssueNumber (poolSentBack p) `shouldBe` eligibleSentBack

    it "refuses the default sizes: 1 + 19 needs more accepted issues than the pool has" $ do
      let outcome = sizes defaultPlan (Sizes (length eligibleAccepted) (length eligibleSentBack))
      either (\m -> T.isInfixOf "20 are needed" m `shouldBe` True) (\_ -> expectationFailure "expected Left") outcome

    it "refuses to draw on the real pool for the same reason" $ do
      f <- frame
      l <- ledger
      either (\m -> T.isInfixOf "20 are needed" m `shouldBe` True) (\_ -> expectationFailure "expected Left") (draw seedHex f l)

  describe "pool" $
    it "refuses an issue when the ledger names another issue of its milestone, and says which one" $ do
      let p = pool defaultPlan twinFrame emptyLedger{ledgerCategories = Map.singleton "backtest" (Category "r" Nothing (Just [1, 4]) Nothing Nothing Nothing)}
      [(refusedNumber r, refusalName (refusedReason r), refusedDetail r) | r <- poolRefused p]
        `shouldBe` [ (1, "excluded", Just ["backtest"])
                   , (2, "same-milestone", Just ["1"])
                   , (3, "same-milestone", Just ["4"])
                   , (4, "excluded", Just ["backtest"])
                   ]
      map frameIssueNumber (poolSentBack p) `shouldBe` [5, 6]

  describe "sizes" $ do
    it "caps the sent-back stratum at 10 and fills accepted to 20" $
      sizes defaultPlan (Sizes 30 14) `shouldBe` Right (Sizes 10 10)

    it "errors when the pool holds no sent-back issue" $ do
      let outcome = sizes defaultPlan (Sizes 30 0)
      either (\m -> T.isInfixOf "no catch share" m `shouldBe` True) (\_ -> expectationFailure "expected Left") outcome

    it "errors when the pool cannot fill 20" $ do
      let outcome = sizes defaultPlan (Sizes 5 3)
      either (\m -> T.isInfixOf "20 are needed" m `shouldBe` True) (\_ -> expectationFailure "expected Left") outcome

  describe "rank and order" $ do
    it "gives sha256 of seed:number" $
      rank "abc" 1 `shouldBe` "bfcf0b9cbe9d8208b2cddd9a01c31a9a60698a106a0e4fc1664233a15f16acec"

    it "orders by the hash, ties by number" $
      order "abc" [3, 1, 2] `shouldBe` [3, 2, 1]

    it "orders the real accepted stratum by the hash of seed:number" $ do
      f <- frame
      l <- ledger
      let p = pool defaultPlan f l
      take 3 (order "abc" (map frameIssueNumber (poolAccepted p))) `shouldBe` [245, 618, 436]

  describe "draw" $ do
    it "refuses a seed that is not 64 lower-case hex digits" $ do
      f <- frame
      l <- ledger
      draw "not a seed" f l `shouldBe` Left "no seed: the draw needs the published beacon value (eval/METHOD.md section 4)"

    it "is deterministic in the seed and disjoint from the ledger" $ do
      f <- frame
      l <- ledger
      case (drawWith f l, drawWithPlan planSmall otherSeed f l) of
        (Right d1, Right d3) ->
          case via (drawWith f l) of
            Left why -> expectationFailure (T.unpack why)
            Right d2 -> do
              let chosen = heldOutAccepted d1 <> heldOutSentBack d1
              heldOutAccepted d1 `shouldBe` heldOutAccepted d2
              heldOutSentBack d1 `shouldBe` heldOutSentBack d2
              heldOutAccepted d1 `shouldNotBe` heldOutAccepted d3
              Set.disjoint (Set.fromList chosen) (excluded l) `shouldBe` True
              sizesAccepted (heldOutSizes d1) + sizesSentBack (heldOutSizes d1) `shouldBe` 4
        _ -> expectationFailure "expected a draw"

    it "is read back whole from the JSON that is written of it" $ do
      held <- either (fail . T.unpack) pure =<< (drawWith <$> frame <*> ledger)
      eitherDecodeStrict (encodePretty held) `shouldBe` Right held

    it "puts the same-milestone twins of drawn issues in the guard" $ do
      let f = twinFrame
          l = emptyLedger
      case drawWithPlan twinPlan seedHex f l of
        Left why -> expectationFailure (T.unpack why)
        Right d -> do
          let drawn = heldOutAccepted d <> heldOutSentBack d
              keyOf n = case [frameIssueMilestone i | i <- frameIssues f, frameIssueNumber i == n] of
                (Just k : _) -> Just k
                _ -> Nothing
              twinsOf n =
                [ frameIssueNumber i
                | i <- frameIssues f
                , frameIssueMilestone i == keyOf n
                , frameIssueNumber i /= n
                ]
              guard = Set.fromList (heldOutGuard d)
          mapM_ (\n -> mapM_ (\twin -> Set.member twin guard `shouldBe` True) (twinsOf n)) drawn

  describe "withTwins" $
    it "adds the frame's issues of the same milestone, and every issue that a ledger entry of it names" $
      map (\n -> withTwins [n] twinFrame twinLedger) [2, 7, 3, 9, 5] `shouldBe` [[1, 2, 7, 8], [1, 2, 7, 8], [3, 4, 9], [3, 4, 9], [5, 6]]

  describe "milestoneKey" $ do
    it "takes an issue's key from the frame, or else from a ledger entry that names the issue" $ do
      f <- frame
      l <- ledger
      -- 421 has its key in the frame; 649 and 883 are the issues of ledger
      -- entries, 882 is in the via of 883's, and 874 has no key
      map (milestoneKey f l) [421, 649, 882, 883, 874] `shouldBe` [Just "187/1", Just "187/1", Just "298/3", Just "298/3", Nothing]

    it "takes the frame's key where the ledger gives another, and the ledger's where the frame gives none" $ do
      l <- ledger
      let f = twinFrame{frameIssues = [issue 883 (Just "12/1") LabelAccepted, issue 882 Nothing LabelAccepted]}
      map (milestoneKey f l) [883, 882] `shouldBe` [Just "12/1", Just "298/3"]

via :: a -> a
via = id

drawWith :: Frame -> Ledger -> Either Text HeldOut
drawWith = drawWithPlan planSmall seedHex

planSmall :: Plan
planSmall = defaultPlan{planTotal = 4, planSentBackCap = 1, planSentBackMin = 1}

twinPlan :: Plan
twinPlan = defaultPlan{planTotal = 4, planSentBackCap = 1, planSentBackMin = 1}

-- Six issues, two per milestone key: every drawn issue has a twin in the
-- frame, so the guard must hold it.
twinFrame :: Frame
twinFrame =
  Frame
    { frameVersion = 1
    , frameSnapshot = "test"
    , frameMethod = Nothing
    , frameIssues =
        [ issue 1 (Just "12/1") LabelAccepted
        , issue 2 (Just "12/1") LabelAccepted
        , issue 3 (Just "13/1") LabelAccepted
        , issue 4 (Just "13/1") LabelAccepted
        , issue 5 (Just "14/1") LabelSentBack
        , issue 6 (Just "14/1") LabelSentBack
        ]
    }

-- Two entries that tie issues 7, 8 and 9, which 'twinFrame' does not hold,
-- to two of its milestones. The second names its issue in the list alone,
-- and has no via.
twinLedger :: Ledger
twinLedger = emptyLedger{ledgerCategories = Map.fromList [("sameMilestone", Category "r" Nothing Nothing (Just [entry, listed]) Nothing Nothing)]}
  where
    listed = entry{entryIssue = Nothing, entryIssues = Just [9], entryMilestone = Just "13/1", entryVia = Nothing}
    entry =
      LedgerEntry
        { entryIssue = Just 7
        , entryIssues = Just [8]
        , entryDate = Nothing
        , entryBy = Nothing
        , entryWhat = Nothing
        , entryTeam = Nothing
        , entryWhy = Nothing
        , entrySource = Nothing
        , entryMilestone = Just "12/1"
        , entryVia = Just [1]
        }

emptyLedger :: Ledger
emptyLedger =
  Ledger
    { ledgerVersion = 1
    , ledgerUpdated = "test"
    , ledgerMethod = Nothing
    , ledgerNote = Nothing
    , ledgerCategories = Map.empty
    }

issue :: Int -> Maybe Text -> FrameLabel -> FrameIssue
issue n key label =
  FrameIssue
    { frameIssueNumber = n
    , frameIssueTitle = Just "Test milestone 1"
    , frameIssueKind = Project
    , frameIssueClosed = Just "2026-10-28"
    , frameIssueMilestone = key
    , frameIssueLabel = Just label
    , frameIssueConfidence = Just High
    , frameIssueNeverAccepted = Nothing
    , frameIssueDelivery = Just delivery
    , frameIssueExcluded = Nothing
    }
  where
    delivery =
      Delivery
        { deliveryId = 100 + n
        , deliveryAt = read "2026-06-30 13:03:42 UTC"
        , deliveryBy = "someone"
        , deliveryEditedAfterT = Nothing
        , deliveryEditedAfterReply = Nothing
        , deliveryEarlier = Nothing
        , deliveryEarlierByAuthor = Nothing
        }
