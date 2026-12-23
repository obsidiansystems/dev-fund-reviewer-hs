-- | Whose word an address is: a known third party's file or release, the
-- Fund's own repository, a delivered repository, a writable GitHub page, or
-- just another page.
module Dfreview.Verify.TrustSpec (spec) where

import Dfreview.Config (ThirdParties (..))
import Dfreview.Types.Claim (Trust (..))
import Dfreview.Verify.Trust (trustOfUrl)
import Test.Hspec

spec :: Spec
spec = describe "trustOfUrl" $ do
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
