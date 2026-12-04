-- | Pinning a LocalNet version: the images a compose configuration names,
-- and the pin file written for them.
module Dfreview.Host.Admin.LocalnetPullSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Text (Text)
import Data.Time (fromGregorian)
import Dfreview.Host.Admin.LocalnetPull
import Dfreview.Sandbox.Localnet.Tree (imageRefs, pinnedByDigest)
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Host.Admin.LocalnetPull" $ do
  it "lists the services of a compose configuration with their images" $
    composeImages
      ( object
          [ "services"
              .= object
                [ "splice" .= object ["image" .= ("ghcr.io/x/splice:0.9.3" :: Text)]
                , "canton" .= object ["image" .= ("ghcr.io/x/canton:0.9.3" :: Text)]
                , "built-here" .= object ["build" .= ("." :: Text)]
                ]
          ]
      )
      `shouldBe` Just [("canton", "ghcr.io/x/canton:0.9.3"), ("splice", "ghcr.io/x/splice:0.9.3")]

  it "strips the tag of a reference, but not the port of a registry" $ do
    repositoryOf "ghcr.io/x/canton:0.9.3" `shouldBe` "ghcr.io/x/canton"
    repositoryOf "localhost:5000/canton" `shouldBe` "localhost:5000/canton"
    repositoryOf "localhost:5000/canton:0.9.3" `shouldBe` "localhost:5000/canton"

  it "takes the digest of the image's own repository" $
    digestFor "ghcr.io/x/canton" "docker.io/mirror/canton@sha256:aaa\nghcr.io/x/canton@sha256:bbb\n" `shouldBe` Just "sha256:bbb"

  it "writes a pin file that names every image by digest" $ do
    let yaml = imagesYaml "0.9.3" (fromGregorian 2026 11 8) [("canton", "ghcr.io/x/canton:0.9.3@sha256:bbb"), ("splice", "ghcr.io/x/splice:0.9.3@sha256:ccc")]
    imageRefs yaml `shouldBe` ["ghcr.io/x/canton:0.9.3@sha256:bbb", "ghcr.io/x/splice:0.9.3@sha256:ccc"]
    imageRefs yaml `shouldSatisfy` all pinnedByDigest
