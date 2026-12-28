-- | Tests of downloading a file for the setup of the test host.
module Dfreview.Host.Admin.DownloadSpec (spec) where

import Data.Text qualified as T
import Dfreview.Host.Admin.Download (download)
import Test.Hspec (Spec, describe, it, shouldSatisfy)

spec :: Spec
spec = describe "download" $
  it "says of a download that could not be made the reason alone, not the request" $ do
    -- nothing listens on this port
    result <- download "https://127.0.0.1:1/runsc" "/dev/null"
    result `shouldSatisfy` either ("could not download https://127.0.0.1:1/runsc: InternalException (HostCannotConnect" `T.isPrefixOf`) (const False)
