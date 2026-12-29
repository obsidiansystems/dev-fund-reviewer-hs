-- | Tests of the guarded reader of web pages: which addresses it takes as
-- public, where it follows a redirect, when it sends a read again, and what
-- it says of a page that could not be read.
module Dfreview.HttpSpec (spec) where

import Control.Monad (filterM, forM_)
import Data.Aeson (Value (..))
import Dfreview.Http (Http (..), Response (..), addressAt, escapedPath, httpGet, httpGetWith, isPublicAddress, newHttp, plainAddress, readAddress, redirectTarget, textAnswer)
import Dfreview.StandIn (Call (..), asking, literalAddress, webReader)
import Network.HTTP.Client qualified as Client
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = do
  describe "textAnswer" $
    it "gives a text in UTF-8 in place of what an answer held, at the same address" $ do
      let image = Response{responseStatus = 200, responseBody = "\x89PNG", responseCut = False, responseUrl = "https://team.example/logo", responseContentType = "image/png"}
      textAnswer "R\xe9sum\xe9" image `shouldBe` image{responseBody = "R\xc3\xa9sum\xc3\xa9", responseContentType = "text/plain; charset=utf-8"}
  describe "redirectTarget" $ do
    it "follows a redirect to a path on the same host" $
      redirectTarget answered "/docs/setup"
        `shouldBe` Just "https://team.example/docs/setup"
    it "follows a redirect to another host" $
      redirectTarget answered "https://other.example/docs" `shouldBe` Just "https://other.example/docs"
    it "follows an address relative to the page that gives it, with the port and the scheme of that page" $
      map (redirectTarget (Client.parseRequest_ "http://team.example:3000/docs/start?page=1")) ["/login", "setup", "../api", "?page=2", "//cdn.example/x"]
        `shouldBe` map Just ["http://team.example:3000/login", "http://team.example:3000/docs/setup", "http://team.example:3000/api", "http://team.example:3000/docs/start?page=2", "http://cdn.example/x"]
    it "escapes a letter outside ASCII and a space, and leaves what is escaped" $
      redirectTarget answered "/r\xc3\xa9sum\xc3\xa9 of%20us" `shouldBe` Just "https://team.example/r%C3%A9sum%C3%A9%20of%20us"
    it "does not follow what is not UTF-8 text or no address" $
      map (redirectTarget answered) ["/\xff", "/%zz"] `shouldBe` [Nothing, Nothing]
  describe "addressAt" $
    it "reads a link from the address of the page that holds it, and none that is no address" $
      map (\link -> readAddress "https://team.example/docs/r\xe9sum\xe9" >>= (`addressAt` link)) ["next", "/a b", "%zz"]
        `shouldBe` [Just "https://team.example/docs/next", Just "https://team.example/a%20b", Nothing]
  describe "readAddress" $
    it "escapes what an address may not hold, and gives nothing for a path or a text" $
      map (fmap show . readAddress) ["https://team.example/r\xe9sum\xe9", "/docs", "the guide"]
        `shouldBe` [Just "https://team.example/r%C3%A9sum%C3%A9", Nothing, Nothing]
  describe "plainAddress" $
    it "reads the escapes of plain characters and takes the steps up the path, also an escaped one and one after two slashes, and keeps an escaped slash" $
      map (fmap show . plainAddress) ["https://team.example/%64ocs/x/../r\xe9sum\xe9", "https://team.example/a/%2e%2e/b%2Fc", "https://team.example/a//../docs", "the guide"]
        `shouldBe` [Just "https://team.example/docs/r%C3%A9sum%C3%A9", Just "https://team.example/b%2Fc", Just "https://team.example/docs", Nothing]
  describe "escapedPath" $
    it "keeps the slashes of a path, and escapes in its parts a space, a bracket, an at sign, a hash and a letter outside ASCII" $
      escapedPath "docs/r\xe9sum\xe9 (v2)/@acme#1.md" `shouldBe` "docs/r%C3%A9sum%C3%A9%20%28v2%29/%40acme%231.md"
  describe "isPublicAddress" $ do
    it "refuses the unspecified, private, carrier-grade NAT, loopback and link-local ranges of IPv4 and all from multicast up, from first address to last, and no address beside them" $ do
      let refused = ["0.0.0.0", "0.255.255.255", "10.0.0.0", "10.255.255.255", "100.64.0.0", "100.127.255.255", "127.0.0.0", "127.255.255.255", "169.254.0.0", "169.254.255.255", "172.16.0.0", "172.31.255.255", "192.168.0.0", "192.168.255.255", "224.0.0.0", "255.255.255.255"]
          beside = ["1.0.0.0", "9.255.255.255", "11.0.0.0", "100.63.255.255", "100.128.0.0", "126.255.255.255", "128.0.0.0", "169.253.255.255", "169.255.0.0", "172.15.255.255", "172.32.0.0", "192.167.255.255", "192.169.0.0", "223.255.255.255"]
      filterM isPublic (refused <> beside) `shouldReturn` beside
    it "refuses the unspecified, loopback, private, link-local and multicast addresses of IPv6, and judges an IPv4 address mapped into it as that address" $ do
      let refused = ["::", "::1", "fc00::1", "fd00::1", "fe80::1", "febf::1", "ff02::1", "::ffff:192.168.0.1"]
          public = ["::ffff:93.184.216.34", "2606:2800:220:1:248:1893:25c8:1946"]
      filterM isPublic (refused <> public) `shouldReturn` public
  describe "httpGet" $ do
    let reading answer address = asking answer (\gh -> httpGet (webReader gh) address)
    it "follows a redirect to another page at a public address" $ do
      (page, paths) <- reading moved "https://93.184.216.34/old"
      responseUrl <$> page `shouldBe` Right "https://93.184.216.34/new"
      paths `shouldBe` ["/old", "/new"]
    it "refuses a redirect to a link-local address before it reads there" $
      reading moved "https://93.184.216.34/away"
        `shouldReturn` (Left "the address is not a public one: https://169.254.169.254/latest/meta-data", ["/away"])
    it "refuses a redirect to an address of another scheme than http and https" $
      reading (const (302, "ftp://other.example/docs")) "https://93.184.216.34/start"
        `shouldReturn` (Left "not an address: ftp://other.example/docs", ["/start"])
    it "reads nothing at an address with a word before it" $
      reading moved "POST https://93.184.216.34/old"
        `shouldReturn` (Left "not an address: POST https://93.184.216.34/old", [])
    it "reads a page of a host by its name, and refuses a host with one address that is not public, and one that no lookup finds" $ do
      let at addresses = asking (const (200, Null)) (\gh -> httpGet (webReader gh){httpAddresses = const addresses} "https://team.example/docs")
          refused = (Left "the address is not a public one: https://team.example/docs", [])
          both = (<>) <$> literalAddress "93.184.216.34" <*> literalAddress "10.0.0.1"
      (page, paths) <- at (literalAddress "93.184.216.34")
      (responseUrl <$> page, paths) `shouldBe` (Right "https://team.example/docs", ["/docs"])
      mapM at [both, pure [], ioError (userError "no such host")] `shouldReturn` [refused, refused, refused]
    it "stops after five redirects" $
      reading (const (302, "/again")) "https://93.184.216.34/again"
        `shouldReturn` (Left "too many redirects from https://93.184.216.34/again", replicate 6 "/again")
    it "says that a redirect gives no valid address, and reads no other page" $
      reading (const (302, "/%zz")) "https://93.184.216.34/start"
        `shouldReturn` (Left "the redirect from https://93.184.216.34/start gives no valid address", ["/start"])
    it "says of a page that could not be read the reason alone, not the request" $ do
      -- the bot's own reader, which looks the literal address up without a
      -- network, but with no TLS, so the read fails before anything is sent
      manager <- Client.newManager Client.defaultManagerSettings
      http <- newHttp 0
      httpGet http{httpManager = manager} "https://1.1.1.1/docs"
        `shouldReturn` Left "could not read https://1.1.1.1/docs: TlsNotSupported"
  describe "httpGetWith" $ do
    let archive = "https://93.184.216.34/archive"
        sending waits answer address = asking answer (\gh -> httpGetWith (webReader gh) waits address)
    it "sends a read again after each of the waits while its answer is 429, 502, 503 or 504, and gives the last answer" $
      forM_ [429, 502, 503, 504] $ \status -> do
        (page, paths) <- sending [0, 0] (const (status, Null)) archive
        (responseStatus <$> page, paths) `shouldBe` (Right status, replicate 3 "/archive")
    it "sends only the hop that failed again" $ do
      let failing call = if callPath call == "/new" then (503, Null) else moved call
      snd <$> sending [0] failing "https://93.184.216.34/old" `shouldReturn` ["/old", "/new", "/new"]
    it "sends a read once when its answer is 200, 404 or 500, when it is given no waits, and for httpGet" $ do
      forM_ [200, 404, 500] $ \status ->
        snd <$> sending [0, 0] (const (status, Null)) archive `shouldReturn` ["/archive"]
      snd <$> sending [] (const (503, Null)) archive `shouldReturn` ["/archive"]
      snd <$> asking (const (503, Null)) (\gh -> httpGet (webReader gh) archive) `shouldReturn` ["/archive"]
    it "ends a wait when the time for the read is over" $
      asking (const (503, Null)) (\gh -> httpGetWith (webReader gh){httpSeconds = 2} [60] archive)
        `shouldReturn` (Left "could not read https://93.184.216.34/archive within 2 seconds", ["/archive"])
  where
    answered = Client.parseRequest_ "https://team.example/start"
    -- whether an address, given as text, is public
    isPublic = fmap (all isPublicAddress) . literalAddress
    moved call = case callPath call of
      "/old" -> (301, "https://93.184.216.34/new")
      "/away" -> (302, "https://169.254.169.254/latest/meta-data")
      _ -> (200, Null)
