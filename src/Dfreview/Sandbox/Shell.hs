-- | What a shell string of a plan may hold, and how a value is written
-- into one. Every repository name, reference, argument and path that
-- reaches a planned command passes 'validRepo', 'validSha', 'validRef' or
-- 'validArg' first, and is written by 'shellQuote'. Anything else is
-- refused before a command is planned.
module Dfreview.Sandbox.Shell
  ( shellQuote
  , validRepo
  , validSha
  , validRef
  , validArg
  , argOk
  ) where

import Data.Char (isAlphaNum, isDigit)
import Data.Text (Text)
import Data.Text qualified as T

-- | Single-quote a value for @sh@: @'@ becomes @'\''@, and the whole text
-- stands between single quotes, so nothing in it is read as the shell's.
shellQuote :: Text -> Text
shellQuote s = "'" <> T.replace "'" "'\\''" s <> "'"

-- | A repository as @owner/name@, with no way to name another path or run
-- a command through it.
validRepo :: Text -> Bool
validRepo full = case T.splitOn "/" full of
  [owner, name] -> ownerOk owner && nameOk name
  _ -> False
  where
    ownerOk o =
      T.length o <= 39
        && not (T.null o)
        && T.all (\c -> isAlphaNum c && not (isDigit c) || c == '-' || isDigit c) o
        && maybe False (isAlphaNum . fst) (T.uncons o)
    nameOk n =
      T.length n <= 100
        && not (T.null n)
        && T.all (\c -> isAlphaNum c || c `elem` ("._-" :: String)) n
        && T.takeEnd 2 n /= ".."

-- | A commit sha: 40 hex characters.
validSha :: Text -> Bool
validSha s = T.length s == 40 && T.all (\c -> isDigit c || (c >= 'a' && c <= 'f')) s

-- | A reference the plan may clone: a sha, or a tag or branch name of safe
-- characters, with no traversal or option.
validRef :: Text -> Bool
validRef ref
  | validSha ref = True
  | otherwise =
      T.length ref <= 128
        && not (T.null ref)
        && maybe False (isAlphaNum . fst) (T.uncons ref)
        && T.all (\c -> isAlphaNum c || c `elem` ("._/+-" :: String)) ref
        && not (T.isInfixOf ".." ref)
        && not (T.isInfixOf "//" ref)
        && not (T.isInfixOf "/." ref)
        && T.takeEnd 5 ref /= ".lock"
        && maybe False ((\c -> c /= '/' && c /= '.') . snd) (T.unsnoc ref)

-- | One argument of a template command: a word of safe characters, which no
-- shell reads as anything but its text.
validArg :: Text -> Bool
validArg a =
  T.length a <= 200
    && not (T.null a)
    && T.all (`elem` allowed) a
  where
    allowed = ['A' .. 'Z'] <> ['a' .. 'z'] <> ['0' .. '9'] <> "_@./:+=,-"

-- | Whether a word of a command is safe to stand on its own in one: it is
-- an argument ('validArg') and does not start anything the shell reads,
-- however it is placed.
argOk :: Text -> Bool
argOk a = validArg a && maybe False ((`notElem` (";&|<>(" :: String)) . fst) (T.uncons a)
