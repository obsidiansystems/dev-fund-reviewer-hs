-- | The checklist file loads, and the names in it are ones the code knows:
-- a typo in the policy must stop the load, not silence an item.
module Dfreview.Evidence.ChecklistSpec (spec) where

import Data.Aeson (eitherDecode, encode)
import Data.Text qualified as T
import Dfreview.Evidence.Checklist
import Dfreview.Evidence.TestAsk (docsEntry)
import System.FilePath ((</>))
import Test.Hspec

-- | The real file, from the project root the spec runs in.
checklistPath :: FilePath
checklistPath = "criteria/evidence-checklist.json"

-- | A text as a file, for the load to read from the test folder.
fixturePath :: FilePath
fixturePath = "test/Dfreview/Evidence/fixtures"

spec :: Spec
spec = describe "Dfreview.Evidence.Checklist" $ do
  it "loads the shipped checklist with its items and version" $ do
    loaded <- loadChecklist checklistPath
    case loaded of
      Left why -> expectationFailure (T.unpack why)
      Right list -> do
        checklistVersion list `shouldNotBe` ""
        length (checklistItems list) `shouldSatisfy` (> 20)

  it "reads every name in the file: the load of a good file succeeds" $ do
    loaded <- loadChecklist checklistPath
    case loaded of
      Left why -> expectationFailure (T.unpack why)
      Right list -> mapM_ (const (pure ())) (checklistItems list)

  it "reads back the shipped checklist as a job writes it" $ do
    loaded <- loadChecklist checklistPath
    case loaded of
      Left why -> expectationFailure (T.unpack why)
      Right list -> eitherDecode (encode list) `shouldBe` Right list

  it "reads an item that an older run's checks hold, which names no exception, as one with none" $
    eitherDecode "{\"id\":\"EC-12\",\"title\":\"One docs entry point\",\"when\":\"the milestone delivers documentation\",\"applies_to\":[],\"blocks\":\"never\",\"ask\":\"Give one docs URL.\",\"present_if\":[]}"
      `shouldBe` Right docsEntry{itemNotMissingIf = []}

  it "refuses a file whose signal name is not one the code knows" $ do
    loaded <- loadChecklist (fixturePath </> "bad-signal.json")
    case loaded of
      Left _ -> pure ()
      Right _ -> expectationFailure "a file with an unknown signal name loaded"

  it "refuses a file whose condition name is not one the code knows" $ do
    loaded <- loadChecklist (fixturePath </> "bad-condition.json")
    case loaded of
      Left _ -> pure ()
      Right _ -> expectationFailure "a file with an unknown condition name loaded"

  it "refuses a file whose milestone kind is not one the code knows" $ do
    loaded <- loadChecklist (fixturePath </> "bad-kind.json")
    case loaded of
      Left _ -> pure ()
      Right _ -> expectationFailure "a file with an unknown milestone kind loaded"

  it "refuses a file with duplicate item ids" $ do
    loaded <- loadChecklist (fixturePath </> "bad-duplicate-id.json")
    case loaded of
      Left _ -> pure ()
      Right _ -> expectationFailure "a file with duplicate item ids loaded"

  it "refuses a file that is missing" $ do
    loaded <- loadChecklist (fixturePath </> "not-there.json")
    case loaded of
      Left _ -> pure ()
      Right _ -> expectationFailure "a missing file loaded"
