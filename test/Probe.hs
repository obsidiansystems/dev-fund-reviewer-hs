module Probe (spec) where
import Test.Hspec
import Dfreview.Evidence.Artifacts
spec :: Spec
spec = it "probe" $ do
  print (artifactsIn "The parties on the ledger are alice::1220abcdef0123456789abcdef0123456789abcdef0123456789abcdef0123456, and the update 1220fedcba0123456789abcdef0123456789abcdef0123456789abcdef0123456 was posted.")
