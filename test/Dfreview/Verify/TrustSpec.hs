-- | Whose word an address is: a known third party's file or release, the
-- Fund's own repository, a delivered repository, a writable GitHub page, or
-- just another page; and the ref a file's address names.
module Dfreview.Verify.TrustSpec (spec) where

import Control.Monad (forM_)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Config (ThirdParties (..))
import Dfreview.Types.Claim (Trust (..))
import Dfreview.Verify.Trust (FileRef (..), fileRef, trustOfUrl)
import Test.Hspec

spec :: Spec
spec = do
  describe "trustOfUrl" trustOfUrlSpec
  describe "fileRef" fileRefSpec

trustOfUrlSpec :: Spec
trustOfUrlSpec = do
  let parties = ThirdParties ["thirdparty"] ["example.org"] []
      delivered = ["acme/widget", "other/delivered"]

  it "is Independent for a listed owner's file at a branch" $
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/blob/main/src/lib.rs"
      `shouldBe` Independent

  it "is Web for a listed owner's raw file on github.com, which GitHub serves from raw.githubusercontent.com" $
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/raw/main/src/lib.rs"
      `shouldBe` Web

  it "is Web for a listed owner's file on raw.githubusercontent.com" $
    trustOfUrl parties delivered "https://raw.githubusercontent.com/thirdparty/lib/main/src/lib.rs"
      `shouldBe` Web

  it "is Independent for a listed owner's file, the owner written with capitals in the address or in the list" $ do
    trustOfUrl parties delivered "https://github.com/ThirdParty/lib/blob/main/src/lib.rs" `shouldBe` Independent
    trustOfUrl (ThirdParties ["ThirdParty"] [] []) delivered "https://github.com/thirdparty/lib/blob/main/src/lib.rs" `shouldBe` Independent

  it "reads www.github.com as github.com" $ do
    trustOfUrl parties delivered "https://www.github.com/thirdparty/lib/blob/main/src/lib.rs" `shouldBe` Independent
    trustOfUrl parties delivered "https://www.github.com/acme/widget/blob/main/src/main.rs" `shouldBe` Grantee

  it "is Independent for a listed owner's release" $
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/releases/tag/v1.0.0"
      `shouldBe` Independent

  it "is Web for a listed file with a query" $
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/blob/main/README.md?plain=1"
      `shouldBe` Web

  it "is Web for a file of an owner who is not listed" $
    trustOfUrl parties delivered "https://github.com/stranger/lib/blob/main/src/lib.rs"
      `shouldBe` Web

  it "is Web for a listed owner's page that is not a file or a release by its tag" $ do
    trustOfUrl parties delivered "https://github.com/thirdparty/lib" `shouldBe` Web
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/tree/main" `shouldBe` Web
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/releases/latest" `shouldBe` Web

  it "is Web for a listed owner's file over http" $
    trustOfUrl parties delivered "http://github.com/thirdparty/lib/blob/main/src/lib.rs"
      `shouldBe` Web

  it "is Grantee for the Fund's own repository" $
    trustOfUrl parties delivered "https://github.com/canton-foundation/canton-dev-fund/issues/7"
      `shouldBe` Grantee

  it "is Grantee for a file of the Fund's own repository" $
    trustOfUrl parties delivered "https://github.com/canton-foundation/canton-dev-fund/blob/main/README.md"
      `shouldBe` Grantee

  it "is Grantee for the Fund's own repository written with capitals, though its owner is listed" $
    trustOfUrl (ThirdParties ["canton-foundation"] [] []) delivered "https://github.com/Canton-Foundation/Canton-Dev-Fund/blob/main/README.md"
      `shouldBe` Grantee

  it "is Grantee for a delivered repository's own pages" $
    trustOfUrl parties delivered "https://github.com/acme/widget/blob/main/src/main.rs"
      `shouldBe` Grantee

  it "is Grantee for a raw file of a delivered repository" $
    trustOfUrl parties delivered "https://raw.githubusercontent.com/acme/widget/main/src/main.rs"
      `shouldBe` Grantee

  it "is Grantee for a delivered repository named with capitals" $
    trustOfUrl parties ["Acme/Widget"] "https://github.com/acme/widget/blob/main/src/main.rs"
      `shouldBe` Grantee

  it "is Grantee for an issue page, whatever the owner" $
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/issues/7"
      `shouldBe` Grantee

  it "is Grantee for a pull request, a discussion, a wiki or a gist, whatever the owner" $ do
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/pull/7" `shouldBe` Grantee
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/pulls" `shouldBe` Grantee
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/discussions/7" `shouldBe` Grantee
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/wiki" `shouldBe` Grantee
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/gists" `shouldBe` Grantee

  it "is Grantee for an owner that owns a delivered repository" $
    trustOfUrl parties delivered "https://github.com/acme/other/blob/main/x.rs"
      `shouldBe` Grantee

  it "is Grantee for an owner that owns a delivered repository, written with capitals" $
    trustOfUrl parties delivered "https://github.com/Acme/other/blob/main/x.rs"
      `shouldBe` Grantee

  it "is Grantee for the Fund's own repository with a fragment" $
    trustOfUrl parties delivered "https://github.com/canton-foundation/canton-dev-fund#readme"
      `shouldBe` Grantee

  it "is Grantee for a GitHub address that names no repository" $
    trustOfUrl parties delivered "https://github.com/thirdparty"
      `shouldBe` Grantee

  it "is Grantee for an issue and Independent for a listed owner's file or release, the path written with capitals" $ do
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/Issues/7" `shouldBe` Grantee
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/Blob/main/src/lib.rs" `shouldBe` Independent
    trustOfUrl parties delivered "https://github.com/thirdparty/lib/Releases/Tag/v1.0.0" `shouldBe` Independent

  it "is Independent for a page on a listed host" $
    trustOfUrl parties delivered "https://example.org/page"
      `shouldBe` Independent

  it "is Independent for a page on a listed host written with capitals" $
    trustOfUrl parties delivered "https://Example.org/page"
      `shouldBe` Independent

  it "is Independent for a page on a listed host with a port" $
    trustOfUrl parties delivered "https://example.org:443/page"
      `shouldBe` Independent

  it "is Independent for a page on a listed host, the scheme written with capitals" $
    trustOfUrl parties delivered "HTTPS://example.org/page"
      `shouldBe` Independent

  it "is Web for a page on a listed host over http" $
    trustOfUrl parties delivered "http://example.org/page"
      `shouldBe` Web

  it "is Web for a page on a listed host with a query" $
    trustOfUrl parties delivered "https://example.org/page?id=1"
      `shouldBe` Web

  it "ends the host at a query or a fragment that follows it with no slash" $ do
    trustOfUrl parties delivered "https://example.org:443?id=1" `shouldBe` Web
    trustOfUrl parties delivered "https://example.org#top" `shouldBe` Independent

  it "is Web for a page on another host" $
    trustOfUrl parties delivered "https://elsewhere.example/page"
      `shouldBe` Web

  it "is Web for an address that does not parse" $
    trustOfUrl parties delivered "example.org/page"
      `shouldBe` Web

  it "is Web for an address whose user name is a listed host" $
    trustOfUrl parties delivered "https://example.org:x@elsewhere.example/page"
      `shouldBe` Web

  it "is Independent for a page on a listed host with an @ in its path" $
    trustOfUrl parties delivered "https://example.org/@acme/widget"
      `shouldBe` Independent

fileRefSpec :: Spec
fileRefSpec = do
  it "reads each start of the path before the file as a name of a branch or a tag" $
    fileRef "https://github.com/thirdparty/lib/blob/release/1.0/src/lib.rs"
      `shouldBe` Just (AtName "thirdparty/lib" ["release", "release/1.0", "release/1.0/src"])

  it "reads www.github.com as github.com, and blob in any letter case" $ do
    fileRef "https://www.github.com/thirdparty/lib/blob/main/lib.rs" `shouldBe` Just (AtName "thirdparty/lib" ["main"])
    fileRef "https://github.com/thirdparty/lib/Blob/main/lib.rs" `shouldBe` Just (AtName "thirdparty/lib" ["main"])

  it "reads a name with a digit, a dot, a hyphen and an underscore, and one of three hex digits, too few for a hash" $ do
    fileRef "https://github.com/third-party/lib_2.0/blob/v1.0_rc-2/lib.rs" `shouldBe` Just (AtName "third-party/lib_2.0" ["v1.0_rc-2"])
    fileRef "https://github.com/thirdparty/lib/blob/abc/lib.rs" `shouldBe` Just (AtName "thirdparty/lib" ["abc"])

  it "reads a name or a path with a hyphen and a g that no hash follows" $
    fileRef "https://github.com/thirdparty/lib/blob/release-gate/docs/user-guide.md"
      `shouldBe` Just (AtName "thirdparty/lib" ["release-gate", "release-gate/docs"])

  it "reads a whole hash as a commit, in any letter case" $ do
    fileRef ("https://github.com/thirdparty/lib/blob/" <> wholeHash <> "/src/lib.rs") `shouldBe` Just (AtCommit "thirdparty/lib" wholeHash)
    fileRef ("https://github.com/thirdparty/lib/blob/" <> T.toUpper wholeHash <> "/src/lib.rs") `shouldBe` Just (AtCommit "thirdparty/lib" wholeHash)

  it "reads HEAD as the default branch, and in small letters as a name" $ do
    fileRef "https://github.com/thirdparty/lib/blob/HEAD/src/lib.rs" `shouldBe` Just AtHead
    fileRef "https://github.com/thirdparty/lib/blob/head/src/lib.rs" `shouldBe` Just (AtName "thirdparty/lib" ["head", "head/src"])

  it "places no ref where GitHub could read the address as something else, at a character that a repository's name cannot have, or with no file after the ref" $
    forM_ unplaced $ \path ->
      (path, fileRef ("https://github.com/thirdparty/" <> path)) `shouldBe` (path, Just Unplaced)

  it "reads no ref of a raw file, a release or a page on another host" $
    forM_ ["https://raw.githubusercontent.com/thirdparty/lib/main/src/lib.rs", "https://github.com/thirdparty/lib/releases/tag/v1.0.0", "https://example.org/thirdparty/lib/blob/main/src/lib.rs"] $ \url ->
      (url, fileRef url) `shouldBe` (url, Nothing)

wholeHash :: Text
wholeHash = "3a5b8c1d2e3f4a5b6c7d8e9f0a1b2c3d4e5f6a7b"

-- | A shorter hash, down to git's four digits; git's revision syntax and
-- its describe form; a pull request's ref and a full ref name; a percent
-- escape, after a name and after a whole hash; a letter outside ASCII and a
-- plus; dot parts; repository names GitHub does not give; and a ref with no
-- file after it.
unplaced :: [Text]
unplaced =
  [ "lib/blob/3a5b8c1/lib.rs"
  , "lib/blob/3a5b/lib.rs"
  , "lib/blob/main~1/lib.rs"
  , "lib/blob/main^/lib.rs"
  , "lib/blob/main:src/lib.rs"
  , "lib/blob/main@{1}/lib.rs"
  , "lib/blob/main/v1.0-2-g3a5b8c1/lib.rs"
  , "lib/blob/pull/12/head/lib.rs"
  , "lib/blob/refs/heads/main/lib.rs"
  , "lib/blob/main/src%2Flib.rs"
  , "lib/blob/" <> wholeHash <> "/src%2Flib.rs"
  , "lib/blob/main/docs/caf\xe9.md"
  , "lib/blob/main/docs/c++.md"
  , "lib/blob/main/docs/../lib.rs"
  , "lib/blob/main/./lib.rs"
  , "l%69b/blob/main/lib.rs"
  , "../blob/main/lib.rs"
  , "lib/blob/main"
  ]
