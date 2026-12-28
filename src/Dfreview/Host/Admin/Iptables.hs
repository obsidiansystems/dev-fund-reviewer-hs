-- | The firewall rules of the test environment, and how to read the rules
-- a host already has. Everything here is pure: it works on the text that
-- @iptables -S@ prints and produces the arguments of @iptables@ commands.
--
-- Session proxies reach the internet through one bridge, the egress bridge.
-- The rules let traffic from that bridge reach DNS at the configured
-- resolvers and TCP port 443 at public addresses, and nothing else.
module Dfreview.Host.Admin.Iptables
  ( Rule
  , splitWords
  , chainRules
  , matchesBridge
  , rulesInPlace
  , egressRules
  , inputDropRule
  , InputDrop (..)
  , inputDrop
  ) where

import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Sandbox.Names (egressBridge)

-- | One rule, as the arguments that follow the chain's name.
type Rule = [Text]

-- | Split a line of @iptables -S@ into its arguments. An argument with a
-- space in it, such as a comment, is printed between double quotes, with a
-- backslash before each quote or backslash inside it.
splitWords :: Text -> [Text]
splitWords = go . T.stripStart
  where
    go text = case T.uncons text of
      Nothing -> []
      Just ('"', rest) ->
        let (word, after) = quoted rest
         in word : go (T.stripStart after)
      Just _ ->
        let (word, after) = T.break (== ' ') text
         in word : go (T.stripStart after)
    quoted text = case T.uncons text of
      Nothing -> ("", "")
      Just ('"', rest) -> ("", rest)
      Just ('\\', rest) -> case T.uncons rest of
        Just (char, more) -> let (word, after) = quoted more in (T.cons char word, after)
        Nothing -> ("", "")
      Just (char, rest) -> let (word, after) = quoted rest in (T.cons char word, after)

-- | The rules of one chain, in order, from the output of @iptables -S@.
chainRules :: Text -> Text -> [Rule]
chainRules chain listing =
  [rule | "-A" : name : rule <- map splitWords (T.lines listing), name == chain]

-- | Whether a rule matches traffic that comes in on the egress bridge.
matchesBridge :: Rule -> Bool
matchesBridge rule = ["-i", egressBridge] `elem` pairs
  where
    pairs = zipWith (\a b -> [a, b]) rule (drop 1 rule)

-- | Whether a chain already starts with exactly the wanted rules and holds
-- no other rule for the egress bridge after them.
rulesInPlace :: [Rule] -> [Rule] -> Bool
rulesInPlace wanted chain = take (length wanted) chain == wanted && filter matchesBridge chain == wanted

-- | The rules for the chain @DOCKER-USER@, in order, given the resolvers a
-- proxy may ask. Docker sends every forwarded packet through this chain
-- before its own rules.
--
-- 1. Replies to connections that are already open pass.
-- 2. DNS to the resolvers passes.
-- 3. Everything else to a private, local or multicast address is dropped,
--    so a proxy cannot reach the host's network or other containers.
-- 4. TCP to port 443 passes.
-- 5. Everything else is dropped.
--
-- A rule with an address gives it before the bridge, as @iptables -S@
-- prints the two, so that 'rulesInPlace' knows the rule again.
egressRules :: [Text] -> [Rule]
egressRules dns =
  concat
    [ [fromBridge ["-m", "conntrack", "--ctstate", "RELATED,ESTABLISHED", "-j", "RETURN"]]
    , concat
        [ [ toAddress (resolver <> "/32") ["-p", "udp", "-m", "udp", "--dport", "53", "-j", "RETURN"]
          , toAddress (resolver <> "/32") ["-p", "tcp", "-m", "tcp", "--dport", "53", "-j", "RETURN"]
          ]
        | resolver <- dns
        ]
    , [toAddress range ["-j", "DROP"] | range <- privateRanges]
    , [fromBridge ["-p", "tcp", "-m", "tcp", "--dport", "443", "-j", "RETURN"]]
    , [fromBridge ["-j", "DROP"]]
    ]
  where
    fromBridge rest = ["-i", egressBridge] <> rest
    toAddress address rest = ["-d", address] <> fromBridge rest

-- | Address ranges that are never a public package source.
privateRanges :: [Text]
privateRanges =
  [ "0.0.0.0/8"
  , "10.0.0.0/8"
  , "100.64.0.0/10"
  , "127.0.0.0/8"
  , "169.254.0.0/16"
  , "172.16.0.0/12"
  , "192.168.0.0/16"
  , "224.0.0.0/3"
  ]

-- | The rule for the chain @INPUT@ that drops what the egress bridge sends
-- to the host itself. With it, a proxy that has been taken over cannot
-- reach a service of the host.
inputDropRule :: Rule
inputDropRule = ["-i", egressBridge, "-j", "DROP"]

-- | Where 'inputDropRule' stands in the host's @INPUT@ chain.
data InputDrop
  = -- | The rule is not in the chain.
    DropAbsent
  | -- | The rule is there, but this many rules before it could accept the
    -- bridge's traffic first.
    DropAfter Int
  | -- | The rule is there, before any rule that could accept the traffic.
    DropFirst
  deriving stock (Eq, Show)

-- | Read the whole filter table, as @iptables -S@ prints it, and say where
-- the drop rule stands.
--
-- A rule of @INPUT@ before the drop rule counts as one that could accept
-- the bridge's traffic when it is not bound to another interface and
--
-- * its target is @ACCEPT@, or @QUEUE@ or @NFQUEUE@, where a program
--   decides; or
-- * it jumps to a chain that holds such a rule, directly or through other
--   chains; or
-- * its target is @RETURN@ or a @-g@ jump, which leave the packet to the
--   chain's policy, and that policy is not @DROP@.
--
-- The reading is deliberately cautious. It splits lines at spaces without
-- regard for quotes, so a word inside a comment can make a rule count but
-- can never hide a rule that accepts. It does not ask whether a rule's
-- other conditions, such as a port, hold for the bridge's traffic.
inputDrop :: Text -> InputDrop
inputDrop table = case break (== inputDropRule) inputRules of
  (_, []) -> DropAbsent
  (before, _) -> case length (filter couldAccept (filter appliesToBridge before)) of
    0 -> DropFirst
    n -> DropAfter n
  where
    parsed = map T.words (T.lines table)
    rules = [(chain, rule) | "-A" : chain : rule <- parsed]
    inputRules = [rule | ("INPUT", rule) <- rules]
    policyDrops = ["-P", "INPUT", "DROP"] `elem` parsed
    accepting = acceptingChains [(chain, rule) | (chain, rule) <- rules, chain /= "INPUT", appliesToBridge rule]
    couldAccept rule =
      any (`elem` acceptTargets) (targets rule)
        || any (`Set.member` accepting) (targets rule)
        || (not policyDrops && ("RETURN" `elem` targets rule || "-g" `elem` rule))

-- | Targets that let a packet through, or hand the decision to a program.
acceptTargets :: [Text]
acceptTargets = ["ACCEPT", "QUEUE", "NFQUEUE"]

-- | The word after every @-j@ and @-g@ of a rule.
targets :: Rule -> [Text]
targets rule = [target | (flag, target) <- zip rule (drop 1 rule), flag `elem` ["-j", "-g"]]

-- | Whether a rule can apply to traffic from the egress bridge. It cannot
-- when it names another incoming interface before its first match or
-- target. A negated interface and a wildcard ending in @+@ are taken to
-- apply.
appliesToBridge :: Rule -> Bool
appliesToBridge rule = not (any otherInterface (zip3 ("" : conditions) conditions (drop 1 rule)))
  where
    conditions = takeWhile (`notElem` ["-m", "-j", "-g"]) rule
    otherInterface (before, flag, name) =
      flag == "-i" && before /= "!" && name /= egressBridge && not (T.isSuffixOf "+" name)

-- | The chains, other than @INPUT@, that could accept a packet: those with
-- an accepting rule, and those that hand on to such a chain through any
-- number of chains in between.
acceptingChains :: [(Text, Rule)] -> Set Text
acceptingChains rules = grow direct
  where
    direct = Set.fromList [chain | (chain, rule) <- rules, any (`elem` acceptTargets) (targets rule)]
    callers = [(chain, target) | (chain, rule) <- rules, target <- targets rule, target /= "RETURN"]
    grow known =
      let more = Set.fromList [chain | (chain, target) <- callers, target `Set.member` known]
          next = Set.union known more
       in if next == known then known else grow next
