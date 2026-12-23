-- | The egress network's commands, run against stand-ins for @iptables@
-- and @docker@. The stand-ins are small shell scripts on the @PATH@ that
-- keep each chain as a file of rules, so these examples show what a real
-- chain would hold after each command.
module Dfreview.Host.Admin.EgressSpec (spec) where

import Control.Exception (bracket)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Dfreview.Host.Admin.Egress
import Dfreview.Host.Admin.Iptables (egressRules, inputDropRule)
import Dfreview.Sandbox.Names (defaultResolvers)
import System.Directory (doesFileExist, getPermissions, setOwnerExecutable, setPermissions)
import System.Environment (getEnv, setEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec

spec :: Spec
spec = around withStandIns $ describe "Dfreview.Host.Admin.Egress" $ do
  it "creates the network and puts its rules first, in order" $ \state -> do
    setChain state "DOCKER-USER" ["-j RETURN"]
    apply
    chain state "DOCKER-USER" `shouldReturn` (ours <> ["-j RETURN"])
    doesFileExist (state </> "network") `shouldReturn` True

  it "changes nothing when it is run again" $ \state -> do
    apply
    calls <- TIO.readFile (state </> "iptables.log")
    apply
    chain state "DOCKER-USER" `shouldReturn` ours
    -- the second run only lists the chain
    later <- TIO.readFile (state </> "iptables.log")
    drop (length (T.lines calls)) (T.lines later) `shouldBe` ["-w -S DOCKER-USER"]

  it "moves its rules back in front of a rule that was put before them" $ \state -> do
    apply
    stored <- chain state "DOCKER-USER"
    setChain state "DOCKER-USER" ("-i eth0 -j ACCEPT" : stored)
    apply
    chain state "DOCKER-USER" `shouldReturn` (ours <> ["-i eth0 -j ACCEPT"])

  it "replaces rules of an older version and leaves other rules alone" $ \state -> do
    setChain state "DOCKER-USER" ["-i dfr-sbx-e -p tcp -m tcp --dport 80 -j RETURN", "-i docker0 -j DROP", "-i dfr-sbx-e -j DROP"]
    apply
    chain state "DOCKER-USER" `shouldReturn` (ours <> ["-i docker0 -j DROP"])

  it "removes its rules and the network, and nothing else" $ \state -> do
    setChain state "DOCKER-USER" ["-j RETURN"]
    apply
    remove
    chain state "DOCKER-USER" `shouldReturn` ["-j RETURN"]
    doesFileExist (state </> "network") `shouldReturn` False

  it "puts the INPUT drop rule first, once" $ \state -> do
    setChain state "INPUT" ["-p tcp -m tcp --dport 22 -j ACCEPT", T.unwords inputDropRule, "-j ACCEPT", T.unwords inputDropRule]
    inputDropUp
    chain state "INPUT" `shouldReturn` [T.unwords inputDropRule, "-p tcp -m tcp --dport 22 -j ACCEPT", "-j ACCEPT"]

  it "removes every copy of the INPUT drop rule" $ \state -> do
    setChain state "INPUT" [T.unwords inputDropRule, "-j ACCEPT", T.unwords inputDropRule]
    inputDropDown
    chain state "INPUT" `shouldReturn` ["-j ACCEPT"]

-- | The rules 'apply' puts into @DOCKER-USER@, one a line.
ours :: [Text]
ours = map T.unwords (egressRules defaultResolvers)

chain :: FilePath -> FilePath -> IO [Text]
chain state name = do
  present <- doesFileExist (state </> name)
  if present then T.lines <$> TIO.readFile (state </> name) else pure []

setChain :: FilePath -> FilePath -> [Text] -> IO ()
setChain state name = TIO.writeFile (state </> name) . T.unlines

-- | Run an example with the stand-ins first on the @PATH@ and a fresh,
-- empty state folder.
withStandIns :: (FilePath -> IO ()) -> IO ()
withStandIns body =
  withSystemTempDirectory "dfreview-egress" $ \dir -> do
    install (dir </> "iptables") iptablesStandIn
    install (dir </> "docker") dockerStandIn
    bracket (getEnv "PATH") (setEnv "PATH") $ \path -> do
      setEnv "PATH" (dir <> ":" <> path)
      setEnv "FAKE_STATE" dir
      body dir
  where
    install path text = do
      TIO.writeFile path text
      permissions <- getPermissions path
      setPermissions path (setOwnerExecutable True permissions)

-- | @iptables@ with the four operations the commands use. A chain is the
-- file of its name in @$FAKE_STATE@, one rule a line. An inserted rule is
-- kept as iptables prints it, with its address first.
iptablesStandIn :: Text
iptablesStandIn =
  T.unlines
    [ "#!/bin/sh"
    , "echo \"$*\" >> \"$FAKE_STATE/iptables.log\""
    , "if [ \"$1\" = -w ]; then shift; fi"
    , "op=$1; shift"
    , "case $op in"
    , "  -S)"
    , "    if [ $# -eq 0 ]; then chains='INPUT DOCKER-USER'; else chains=$1; fi"
    , "    for c in $chains; do"
    , "      if [ \"$c\" = INPUT ]; then echo '-P INPUT ACCEPT'; else echo \"-N $c\"; fi"
    , "      if [ -f \"$FAKE_STATE/$c\" ]; then sed \"s/^/-A $c /\" \"$FAKE_STATE/$c\"; fi"
    , "    done ;;"
    , "  -I)"
    , "    f=$FAKE_STATE/$1; pos=$2; shift 2; touch \"$f\""
    , "    { head -n $((pos - 1)) \"$f\"; echo \"$*\" | sed 's/^\\(.*\\) \\(-d [^ ]*\\)/\\2 \\1/'; tail -n +\"$pos\" \"$f\"; } > \"$f.new\" && mv \"$f.new\" \"$f\" ;;"
    , "  -D)"
    , "    f=$FAKE_STATE/$1; shift; touch \"$f\""
    , "    grep -qxF -- \"$*\" \"$f\" || exit 1"
    , "    awk -v r=\"$*\" '!done && $0 == r { done = 1; next } { print }' \"$f\" > \"$f.new\" && mv \"$f.new\" \"$f\" ;;"
    , "  -C)"
    , "    f=$FAKE_STATE/$1; shift; touch \"$f\""
    , "    grep -qxF -- \"$*\" \"$f\" ;;"
    , "  *) exit 2 ;;"
    , "esac"
    ]

-- | @docker@ with the three network operations the commands use. The
-- egress network exists when the file @network@ does.
dockerStandIn :: Text
dockerStandIn =
  T.unlines
    [ "#!/bin/sh"
    , "case \"$1 $2\" in"
    , "  'network inspect') [ -f \"$FAKE_STATE/network\" ] ;;"
    , "  'network create') touch \"$FAKE_STATE/network\" ;;"
    , "  'network rm') rm -f \"$FAKE_STATE/network\" ;;"
    , "  *) exit 2 ;;"
    , "esac"
    ]
