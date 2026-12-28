-- | The names and labels a session gives its resources, and the commands
-- that make its disk.
module Dfreview.Sandbox.NamesSpec (spec) where

import Data.Text qualified as T
import Data.Time (UTCTime)
import Data.Time.Clock.POSIX (posixSecondsToUTCTime)
import Dfreview.Process (Cmd (..))
import Dfreview.Sandbox.Disk (createCommands)
import Dfreview.Sandbox.Names
import Test.Hspec

spec :: Spec
spec = describe "Dfreview.Sandbox.Names" $ do
  it "gives a session a folder name that the reaper recognizes" $ do
    sessionDirName (sessionTag "554-1-1") `shouldSatisfy` isSessionDirName
    sessionDirName (sessionTag "any text at all / ..") `shouldSatisfy` isSessionDirName

  it "recognizes no other folder as a session's" $ do
    isSessionDirName "dfr-sbx-s0123" `shouldBe` False
    isSessionDirName "dfr-sbx-s0123456789ab.bak" `shouldBe` False
    isSessionDirName "sessions" `shouldBe` False

  it "gives different sessions different names" $
    sessionTag "554-1-1" `shouldNotBe` sessionTag "554-1-2"

  it "starts every name with the prefix that cleanup looks for" $ do
    let tag = sessionTag "554-1-1"
    [sessionNetwork tag, proxyContainer tag, runContainer tag "repo-0a1b2c3d" "fetch", localnetProject tag]
      `shouldSatisfy` all (T.isPrefixOf ownedPrefix)

  describe "projectFilter" $
    it "asks Docker for the containers that compose labelled with the project's name, so that a session finds only its own LocalNet" $
      map projectFilter ["dfr-ln-s0123456789ab", "dfr-ln-sba9876543210"]
        `shouldBe` [ ["--filter", "label=com.docker.compose.project=dfr-ln-s0123456789ab"]
                   , ["--filter", "label=com.docker.compose.project=dfr-ln-sba9876543210"]
                   ]

  it "keeps bridge names within the 15 characters Linux allows" $
    map T.length [sessionBridge 250, localnetBridge 250, egressBridge] `shouldSatisfy` all (<= 15)

  it "gives each session number its own subnet and proxy address" $ do
    sessionSubnet 4 `shouldBe` "10.231.4.0/24"
    sessionProxyAddress 4 `shouldBe` "10.231.4.2"
    localnetSubnet 4 `shouldBe` "10.232.4.0/24"

  it "labels a resource with its session, its deadline in seconds and its role" $
    labelArgs (Labels "s0123456789ab" deadline) "fetch"
      `shouldBe` ["--label", "dfreview.session=s0123456789ab", "--label", "dfreview.deadline=1800000000", "--label", "dfreview.role=fetch"]

  describe "unixSeconds" $
    it "gives a time in whole seconds since 1970, without the part of a second after them" $
      map (unixSeconds . posixSecondsToUTCTime) [0, 1800000000, 1800000000.9] `shouldBe` ["0", "1800000000", "1800000000"]

  it "mounts a session's disk without set-uid programs or device files" $ do
    let commands = createCommands "/srv/s" 30
    map cmdProgram commands `shouldBe` ["fallocate", "mkfs.ext4", "mount"]
    cmdArgs (last commands) `shouldBe` ["-o", "loop,nosuid,nodev", "/srv/s/ws.img", "/srv/s/w"]
    cmdArgs (head' commands) `shouldBe` ["-l", "30G", "/srv/s/ws.img"]
  where
    head' = \case
      first : _ -> first
      [] -> Cmd "" []

deadline :: UTCTime
deadline = posixSecondsToUTCTime 1800000000
