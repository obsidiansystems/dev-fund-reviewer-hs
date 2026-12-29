-- | A review step's findings file: a file in the form docs/steps.md shows
-- is read, and a file with another field, kind of claim or value is refused
-- at the place of its first fault, which @dfreview check-findings@ prints.
module Dfreview.Types.FindingsSpec (spec) where

import Data.Aeson (eitherDecode)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Dfreview.Types.Claim (ClaimInput (..), Ecosystem (..))
import Dfreview.Types.Findings
import Test.Hspec

spec :: Spec
spec = describe "Findings" $ do
  it "reads a file in the form docs/steps.md shows" $ do
    Right found <- pure (eitherDecode (file [finding controller [transferLines]]))
    findingsStep found `shouldBe` "security-review"
    findingsFindings found `shouldBe` [Finding{findingKey = "transfer-controller", findingSeverity = High, findingStatement = "The Transfer choice names the receiver as its only controller.", findingClaims = [TextAtRef "example-org/example-app" "daml/Transfer.daml" 41 47]}]

  it "reads a file of a step that found nothing" $
    fmap findingsFindings (eitherDecode (file [])) `shouldBe` Right []

  it "refuses a file of another schema" $
    faultOf "{\"schema\": \"dfreview.findings/2\", \"step\": \"security-review\", \"findings\": []}"
      `shouldBe` Just "Error in $.schema: the schema is dfreview.findings/1"

  it "refuses a step's name that starts with a digit or has 41 characters" $
    mapM_
      (\step -> faultOf (fileOf step []) `shouldBe` Just "Error in $.step: a step's name is 1 to 40 lower-case letters, digits and hyphens, and starts with a letter")
      ["2-security-review", BLC.replicate 41 'a']

  it "refuses a file with 51 findings, at its findings" $
    faultOf (file (replicate 51 (finding controller [transferLines])))
      `shouldBe` Just "Error in $.findings: a file has at most 50 findings"

  it "refuses a finding with no claim, at its claims" $
    faultOf (file [finding controller []])
      `shouldBe` Just "Error in $.findings[0].claims: a finding has 1 to 10 claims"

  it "refuses a finding with 11 claims, at its claims" $
    faultOf (file [finding controller (replicate 11 transferLines)])
      `shouldBe` Just "Error in $.findings[0].claims: a finding has 1 to 10 claims"

  it "refuses a field the form does not have, such as the line FTP's prototype gave a NAME_AT_REF" $
    faultOf (file [finding controller [nameWithLine]])
      `shouldBe` Just "Error in $.findings[0].claims[0].line: dfreview.findings/1 has no such field"

  it "refuses a field the form does not have on a finding or on the file, such as a verdict" $ do
    faultOf (file [withVerdict (finding controller [transferLines])])
      `shouldBe` Just "Error in $.findings[0].verdict: dfreview.findings/1 has no such field"
    faultOf (withVerdict (file []))
      `shouldBe` Just "Error in $.verdict: dfreview.findings/1 has no such field"

  it "refuses a second finding with the key of an earlier one, at its key" $
    faultOf (file [finding controller [transferLines], finding controller [transferLines]])
      `shouldBe` Just "Error in $.findings[1].key: an earlier finding has the key transfer-controller"

  it "refuses a key that is empty, starts with a hyphen, has 65 characters, or holds an upper-case letter or a letter outside ASCII" $
    mapM_
      (\key -> faultOf (file [findingOf key controller [transferLines]]) `shouldBe` Just "Error in $.findings[0].key: a key is 1 to 64 lower-case letters, digits and hyphens, and starts with a letter or a digit")
      ["", "-transfer", BLC.replicate 65 'a', "transfer-Controller", "transfer-contr\\u00f4leur"]

  it "reads a key that starts with a digit" $
    faultOf (file [findingOf "2-controllers" controller [transferLines]]) `shouldBe` Nothing

  it "refuses a claim that names no place" $
    faultOf (file [finding controller ["{\"type\": \"NOT_VERIFIABLE\", \"reason\": \"NEEDS_DEVICE\"}"]])
      `shouldBe` Just "Error in $.findings[0].claims[0].type: a finding does not cite NOT_VERIFIABLE"

  it "refuses a claim of a web page, of a comment of another account or of a Scan answer" $ do
    faultOf (file [finding controller ["{\"type\": \"URL_TEXT\", \"url\": \"https://example.org/page\", \"quote\": \"uses the Widget daily\"}"]])
      `shouldBe` Just "Error in $.findings[0].claims[0].type: a finding does not cite URL_TEXT"
    faultOf (file [finding controller ["{\"type\": \"DELIVERED_PAGE\", \"url\": \"https://example.org/page\", \"quote\": \"uses the Widget daily\"}"]])
      `shouldBe` Just "Error in $.findings[0].claims[0].type: a finding does not cite DELIVERED_PAGE"
    faultOf (file [finding controller ["{\"type\": \"COMMENT_TEXT\", \"comment\": 3, \"start_line\": 1, \"end_line\": 1}"]])
      `shouldBe` Just "Error in $.findings[0].claims[0].type: a finding does not cite COMMENT_TEXT"
    faultOf (file [finding controller ["{\"type\": \"SCAN_FACT\", \"path\": \"/v1/contracts/abc\", \"pointer\": \"/count\"}"]])
      `shouldBe` Just "Error in $.findings[0].claims[0].type: a finding does not cite SCAN_FACT"

  it "reads a claim on a package as one that is there, unless it says that it is not" $ do
    let package present = "{\"type\": \"PACKAGE_AT_DATE\", \"ecosystem\": \"crates\", \"name\": \"widget\", \"version\": \"0.1.0\"" <> present <> "}"
        claimsOf present = concatMap findingClaims . findingsFindings <$> eitherDecode (file [finding controller [package present]])
    map claimsOf ["", ", \"present\": true", ", \"present\": false"]
      `shouldBe` map (\present -> Right [PackageAtDate Crates "widget" "0.1.0" present]) [True, True, False]

  it "refuses a statement of two lines" $
    faultOf (file [finding "The Transfer choice names the receiver.\\nIt has no other controller." [transferLines]])
      `shouldBe` Just "Error in $.findings[0].statement: a statement is one line of 1 to 200 characters, with no control character"

  it "refuses a statement that is empty, has 201 characters, or holds a line or paragraph separator" $
    mapM_
      (\statement -> faultOf (file [finding statement [transferLines]]) `shouldBe` Just "Error in $.findings[0].statement: a statement is one line of 1 to 200 characters, with no control character")
      ["", BLC.replicate 201 'a', "The Transfer choice names the receiver.\\u2028It has no other controller.", "The Transfer choice names the receiver.\\u2029It has no other controller."]

-- | The fault the reader stops at, as @dfreview check-findings@ prints it
-- after the file's name, or 'Nothing' when it reads the text.
faultOf :: BL.ByteString -> Maybe String
faultOf text = case eitherDecode text :: Either String Findings of
  Left why -> Just why
  Right _ -> Nothing

-- | A findings file of a security review step, with these findings.
file :: [BL.ByteString] -> BL.ByteString
file = fileOf "security-review"

-- | A findings file of the step with this name, with these findings.
fileOf :: BL.ByteString -> [BL.ByteString] -> BL.ByteString
fileOf step findings = "{\"schema\": \"dfreview.findings/1\", \"step\": \"" <> step <> "\", \"findings\": [" <> BL.intercalate ", " findings <> "]}"

-- | A high finding named transfer-controller, with this statement and these
-- claims.
finding :: BL.ByteString -> [BL.ByteString] -> BL.ByteString
finding = findingOf "transfer-controller"

-- | A high finding with this key, statement and claims.
findingOf :: BL.ByteString -> BL.ByteString -> [BL.ByteString] -> BL.ByteString
findingOf key statement claims = "{\"key\": \"" <> key <> "\", \"severity\": \"high\", \"statement\": \"" <> statement <> "\", \"claims\": [" <> BL.intercalate ", " claims <> "]}"

-- | The statement of the finding docs/steps.md shows.
controller :: BL.ByteString
controller = "The Transfer choice names the receiver as its only controller."

-- | Lines 41 to 47 of a Daml file of the delivery.
transferLines :: BL.ByteString
transferLines = "{\"type\": \"TEXT_AT_REF\", \"repo\": \"example-org/example-app\", \"path\": \"daml/Transfer.daml\", \"start_line\": 41, \"end_line\": 47}"

-- | A name in the delivery, with the line FTP's prototype took beside it.
nameWithLine :: BL.ByteString
nameWithLine = "{\"type\": \"NAME_AT_REF\", \"repo\": \"example-org/example-app\", \"name\": \"Transfer\", \"present\": true, \"line\": 41}"

-- | An object with a verdict before its fields, which the form does not
-- have.
withVerdict :: BL.ByteString -> BL.ByteString
withVerdict object = "{\"verdict\": \"fail\", " <> BL.drop 1 object
