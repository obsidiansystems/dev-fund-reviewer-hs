-- | Which of a host's labelled resources the reaper removes, and the
-- records the setup writes: Docker's runtimes and the image ids.
module Dfreview.Host.Admin.ReapSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Text (Text)
import Dfreview.Host.Admin.Daemon (withRuntime, withoutRuntime)
import Dfreview.Host.Admin.Images
import Dfreview.Host.Admin.Reap
import Dfreview.Process (Finished (..))
import Test.Hspec

spec :: Spec
spec = do
  describe "Dfreview.Host.Admin.Reap" $ do
    let listing = "abc123 dfr-sbx-s0123456789ab-run1-test s0123456789ab 1000\ndef456 somebody-elses s0123456789ab 1000\n987fed dfr-sbx-sffffffffffff sffffffffffff\n"
        resources = parseResources Container listing

    it "reads id, name, session and deadline" $
      take 1 resources `shouldBe` [Resource Container "abc123" "dfr-sbx-s0123456789ab-run1-test" "s0123456789ab" (Just 1000)]

    it "leaves alone what carries the label under another name" $
      map resourceId (filter owned resources) `shouldBe` ["abc123", "987fed"]

    it "removes a resource only after its deadline plus the margin" $ do
      map (expired 1900 900) (take 1 resources) `shouldBe` [False]
      map (expired 1901 900) (take 1 resources) `shouldBe` [True]

    it "never expires a resource whose deadline it cannot read" $
      map (expired 999999 900) (drop 2 resources) `shouldBe` [False]

    it "reads a listing that Docker could not make as a failure, not as no resources" $
      readListing Container Finished{finishedExit = 1, finishedOut = "", finishedErr = "Cannot connect to the Docker daemon"}
        `shouldBe` Left "docker could not list the containers: Cannot connect to the Docker daemon"

    it "reads the resources of a listing that Docker made, and none of an empty one" $ do
      readListing Container Finished{finishedExit = 0, finishedOut = listing, finishedErr = ""} `shouldBe` Right resources
      readListing Container Finished{finishedExit = 0, finishedOut = "", finishedErr = ""} `shouldBe` Right []

  describe "Dfreview.Host.Admin.Daemon" $ do
    let runsc = object ["path" .= ("/usr/bin/runsc" :: Text)]

    it "registers a runtime and keeps the other settings" $
      withRuntime "runsc" runsc (object ["log-driver" .= ("json-file" :: Text)])
        `shouldBe` object ["log-driver" .= ("json-file" :: Text), "runtimes" .= object ["runsc" .= runsc]]

    it "changes nothing when the runtime is registered already" $ do
      let settings = withRuntime "runsc" runsc (object [])
      withRuntime "runsc" runsc settings `shouldBe` settings

    it "removes one runtime and keeps the others" $
      withoutRuntime "runsc-dfr-kvm" (withRuntime "runsc-dfr-kvm" runsc (withRuntime "runsc" runsc (object [])))
        `shouldBe` withRuntime "runsc" runsc (object [])

    it "leaves settings without runtimes as they are" $
      withoutRuntime "runsc-dfr-kvm" (object []) `shouldBe` object []

  describe "Dfreview.Host.Admin.Images" $ do
    it "reads the image docker loaded from its last line" $
      loadedImage "Loaded image: dfreview-proxy:abc\nLoaded image: dfreview-run:def\n" `shouldBe` Just "dfreview-run:def"

    it "reads an image's id and size" $
      parseInspect "sha256:aa 123" `shouldBe` Just ("sha256:aa", 123)

    it "replaces an entry's tag, id, identity and size and keeps its other fields" $
      withBuilt "run" Built{builtTag = "dfreview-run:new", builtId = "sha256:new", builtIdentity = "sha256:same", builtBytes = 5} images
        `shouldBe` object
          [ "run" .= object ["tag" .= ("dfreview-run:new" :: Text), "id" .= ("sha256:new" :: Text), "identity" .= ("sha256:same" :: Text), "bytes" .= (5 :: Int), "daml" .= ["3.6.3" :: Text]]
          , "proxy" .= object ["id" .= ("sha256:proxy" :: Text)]
          ]

    it "reads the nixpkgs revision of a lock file" $
      lockedNixpkgs (object ["nodes" .= object ["nixpkgs" .= object ["locked" .= object ["rev" .= ("718f" :: Text)]]]]) `shouldBe` Just "718f"

images :: Value
images =
  object
    [ "run" .= object ["tag" .= ("dfreview-run:old" :: Text), "id" .= ("sha256:old" :: Text), "bytes" .= (1 :: Int), "daml" .= ["3.6.3" :: Text]]
    , "proxy" .= object ["id" .= ("sha256:proxy" :: Text)]
    ]
