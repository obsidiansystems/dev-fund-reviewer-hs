-- | The rules of the code checks, read from @criteria/dev-fund.json@. Each rule
-- has an id, a severity and a title, and 'check' makes a check of a rule with
-- the severity from that file.
module Dfreview.Config.Rules
  ( Rule (..)
  , Rules
  , loadRules
  , ruleOf
  , check
  ) where

import Data.Aeson (FromJSON (..), genericParseJSON, withObject, (.:))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Dfreview.Config (Root, loadJson)
import Dfreview.Json (recordOptions)
import Dfreview.Types.Check (Check (..), RuleId, Severity (..), Status)
import GHC.Generics (Generic)

-- | A rule of the code checks, from @criteria/dev-fund.json@.
data Rule = Rule
  { ruleId :: RuleId
  , ruleSeverity :: Severity
  , ruleTitle :: Text
  }
  deriving stock (Eq, Show, Generic)

instance FromJSON Rule where parseJSON = genericParseJSON (recordOptions "rule")

type Rules = Map RuleId Rule

newtype RuleFile = RuleFile [Rule]

instance FromJSON RuleFile where
  parseJSON = withObject "rules" $ \o -> RuleFile <$> o .: "rules"

-- | The rules of @criteria/dev-fund.json@, by their ids.
loadRules :: Root -> IO Rules
loadRules root = do
  RuleFile rules <- loadJson root "criteria/dev-fund.json"
  pure (Map.fromList [(ruleId r, r) | r <- rules])

-- | The rule with an id, if there is one.
ruleOf :: Rules -> RuleId -> Maybe Rule
ruleOf rules ident = Map.lookup ident rules

-- | A check of a rule, with the rule's severity: @check rules "MS-FILES"
-- Fail "docs/guide.md" "The path is not in the delivered commit."@
check :: Rules -> RuleId -> Status -> Text -> Text -> Check
check rules rule status subject detail =
  Check
    { checkRule = rule
    , checkStatus = status
    , checkSubject = subject
    , checkDetail = detail
    , checkSeverity = maybe Minor ruleSeverity (ruleOf rules rule)
    , checkUrl = Nothing
    , checkLine = Nothing
    , checkCode = Nothing
    , checkAtGuess = False
    , checkTests = Nothing
    , checkPackage = Nothing
    }
