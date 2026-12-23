-- | Whether an image is found on either of Docker's image stores: its
-- identity as each store printed it, and the id an image is started by;
-- and which pins of @sandbox\/images.json@ are refused.
module Dfreview.Sandbox.ImagesSpec (spec) where

import Data.Aeson (Value (..), eitherDecodeFileStrict', object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Containers.ListUtils (nubOrd)
import Data.Either (isRight)
import Data.Text (Text)
import Dfreview.Config (Root (..))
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

  it "does not take the image with the pinned identity by an id that is not an image id" $ do
    runImage <- inspected "containerd-run"
    taggedId runPin (withId "--privileged" runImage) `shouldBe` Nothing

  it "gives no identity to an image whose fields are not of the types docker prints" $ do
    imageIdentity (toJSON [object ["Architecture" .= (1 :: Int)]]) `shouldBe` Nothing
    imageIdentity (toJSON [object ["Config" .= object ["Cmd" .= ("sh" :: Text)]]]) `shouldBe` Nothing
    imageIdentity (toJSON [object ["Config" .= True]]) `shouldBe` Nothing

  it "gives no identity to an answer that is not a list of one image" $ do
    imageIdentity (object []) `shouldBe` Nothing
    imageIdentity (toJSON ([] :: [Value])) `shouldBe` Nothing
    imageIdentity (toJSON [object [], object []]) `shouldBe` Nothing

  it "gives images that differ in one field different identities" $ do
    let withConfig fields = object ["Config" .= object fields]
        text = String "x"
        images =
          [object [], object ["Architecture" .= text], object ["Os" .= text], object ["Variant" .= text], object ["RootFS" .= object ["Layers" .= [text]]]]
            <> [withConfig [name .= text] | name <- ["User", "WorkingDir", "StopSignal"]]
            <> [withConfig [name .= [text]] | name <- ["Entrypoint", "Cmd", "Env", "Shell"]]
            <> [withConfig [name .= object ["x" .= object []]] | name <- ["Volumes", "ExposedPorts"]]
            <> [withConfig ["Labels" .= object ["x" .= text]], withConfig ["Healthcheck" .= object ["Test" .= [text]]]]
        identities = [imageIdentity (toJSON [image]) | image <- images]
    identities `shouldSatisfy` notElem Nothing
    nubOrd identities `shouldBe` identities

  it "reads the pins of this repository's sandbox/images.json" $
    loadImages (Root ".") >>= (`shouldSatisfy` isRight)

  it "refuses a pin whose id or identity is not an image id, or whose tag starts like an option" $ do
    pinProblem "run" runPin `shouldBe` Nothing
    pinProblem "run" runPin{pinId = "5f109d54"} `shouldBe` Just "sandbox/images.json: the run image id is not sha256:<64 hex>: 5f109d54"
    pinProblem "run" runPin{pinIdentity = "54f6fcec"} `shouldBe` Just "sandbox/images.json: the run image identity is not sha256:<64 hex>: 54f6fcec"
    pinProblem "run" runPin{pinTag = "--privileged"} `shouldBe` Just "sandbox/images.json: the run image tag starts like an option: --privileged"

-- | What @docker image inspect@ printed of one image.
inspected :: FilePath -> IO Value
inspected name = eitherDecodeFileStrict' ("test/fixtures/images/" <> name <> ".json") >>= either fail pure

-- | What @docker image inspect@ printed, with another id for its image.
withId :: Text -> Value -> Value
withId ident = \case
  Array images -> Array (fmap renamed images)
  other -> other
  where
    renamed = \case
      Object image -> Object (KeyMap.insert "Id" (String ident) image)
      other -> other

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
