-- | STUB
module Dfreview.Sandbox.Signing (planDigest, signResult, acceptResult, keyIdOf) where

import Data.ByteString (ByteString)
import Data.Text (Text)
import Dfreview.Config (HostKey)
import Dfreview.Types.Sandbox (Plan, SandboxResult, Signed)

planDigest :: Plan -> Text
planDigest = error "stub"

-- | Sign a result with the host's Ed25519 secret key (32 bytes); without a key the result is unsigned.
signResult :: Maybe ByteString -> SandboxResult -> Signed
signResult = error "stub"

-- | The result, when a listed key signed it for this plan. An unsigned one is taken only when allowed.
acceptResult :: [HostKey] -> Bool -> Plan -> Signed -> Either Text SandboxResult
acceptResult = error "stub"

-- | The id of a public key: the first 16 hex characters of the sha256 of its bytes.
keyIdOf :: ByteString -> Text
keyIdOf = error "stub"
