-- | Whether an image is found on either of Docker's image stores: its
-- identity as each store printed it, and the id an image is started by.
module Dfreview.Sandbox.ImagesSpec (spec) where

import Data.Aeson (Value, eitherDecodeFileStrict')
import Data.Text (Text)
import Dfreview.Sandbox.Images
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Images" $ do
  it "gives an image the identity it was pinned with, on either of Docker's image stores" $ do
    identities <- mapM (fmap imageIdentity . inspected) ["classic-run", "containerd-run", "classic-proxy", "containerd-proxy"]
    identities `shouldBe` map Just [runIdentity, runIdentity, proxyIdentity, proxyIdentity]

  it "takes the image under the pinned tag only when it has the pinned identity, by the id its store gives it" $ do
    runImage <- inspected "containerd-run"
    proxyImage <- inspected "containerd-proxy"
    taggedId runPin runImage `shouldBe` Just "sha256:e61a4252f63cd07603ba8ff091752fe80cbdc7b332b8af4285941be019c578ef"
    taggedId runPin proxyImage `shouldBe` Nothing

-- | What @docker image inspect@ printed of one image.
inspected :: FilePath -> IO Value
inspected name = eitherDecodeFileStrict' ("test/fixtures/images/" <> name <> ".json") >>= either fail pure

-- | The identities the recorded images were pinned with.
runIdentity, proxyIdentity :: Text
runIdentity = "sha256:54f6fcecdbb346c1890c87bc2d0be6a2dfd0c70361c8c039acda96db6e5a9e9a"
proxyIdentity = "sha256:e974b344af7c2ca171196c6bdc0d8ac2b88ebd01607700b795b9c007afe83bd9"

-- | The run image's pin when the fixtures were recorded.
runPin :: Pin
runPin =
  Pin
    { pinId = "sha256:5f109d54f35d479b12ee1910a8e02acbdeca24762678712ca1d3887f4f31a049"
    , pinTag = "dfreview-run:jnq4gfv5x494g2h8mf4j2k256jm6s4gs"
    , pinIdentity = runIdentity
    }
