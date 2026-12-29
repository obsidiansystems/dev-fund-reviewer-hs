-- | What every tool is built from: a tool from its name, description and
-- input fields; reading a field of a call's input; the @<data>@ block that
-- text from outside goes into, so that the model reads it as evidence and
-- never as instructions; and the window of lines a read returns. A pass's
-- first message opens with 'issueHeader'.
module Dfreview.Agent.Tools.Common
  ( toolOf
  , objectSchema
  , textField
  , intField
  , jsonField
  , accepted
  , block
  , checksOrigin
  , readingOrigin
  , teamText
  , issueHeader
  , window
  ) where

import Data.Aeson (FromJSON (..), Value (..), eitherDecodeStrict', object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Dfreview.Agent.Pass (Tool (..))
import Dfreview.Agent.State (AgentState)
import Dfreview.Markdown (shownChars, visible)
import Dfreview.Text (day, linesOf, numberLines, numberLinesFrom)
import Dfreview.Types.Milestone (Context (..), IssueRef (..), contextReportTime)
import Text.Read (readMaybe)

-- | A tool with a name, a description, a schema of string fields and a handler over the shared state.
toolOf :: Text -> Text -> [Text] -> Bool -> (AgentState -> Value -> IO (AgentState, Value)) -> Tool AgentState
toolOf name description keys decision run =
  Tool
    { toolName = name
    , toolDescription = description
    , toolSchema = objectSchema keys
    , toolDecision = decision
    , toolRun = run
    }

-- | A JSON Schema of an object whose properties are strings, all required.
objectSchema :: [Text] -> Value
objectSchema keys =
  object
    [ "type" .= ("object" :: Text)
    , "properties" .= Object (KeyMap.fromList [(Key.fromText key, object ["type" .= ("string" :: Text)]) | key <- keys])
    , "required" .= keys
    ]

-- | Read a string field of a tool's input, "" when it is absent or not a string.
textField :: Value -> Text -> Text
textField input key = case input of
  Object fields
    | Just (String text) <- KeyMap.lookup (Key.fromText key) fields -> text
  _ -> ""

-- | Read a whole-number field given as a string, 'Nothing' when it is not one.
intField :: Value -> Text -> Maybe Int
intField input key = readMaybe (T.unpack (textField input key))

-- | A field of a tool's input that holds JSON, read as a domain value, or
-- why it is not one.
jsonField :: FromJSON a => Value -> Text -> Either Text a
jsonField input key = either (Left . T.pack) Right (eitherDecodeStrict' (TE.encodeUtf8 (textField input key)))

-- | The answer to a call code accepted.
accepted :: Value
accepted = object ["ok" .= True]

-- | Text the team, the code or the web wrote, as one @<data>@ block, with
-- the origin that says whose word it is. A @<data@ or @</data@ inside the
-- text is shown as @&lt;data@, so that the text can neither close the
-- block early nor open one of its own. The characters a reader does not see
-- are taken out. An HTML comment stays, since GitHub shows it in code, a log
-- or a name: a Markdown text goes through 'visible' first.
block :: Text -> Text -> Text
block origin body =
  "<data origin=\"" <> origin <> "\">\n" <> neutralise (shownChars body) <> "\n</data>"
  where
    neutralise text = case T.breakOn "<" text of
      (before, rest)
        | T.null rest -> before
        | otherwise ->
            let after = T.drop 1 rest
                tag = T.toLower (T.take 5 after)
                opener = if "data" `T.isPrefixOf` tag || "/data" `T.isPrefixOf` tag then "&lt;" else "<"
             in before <> opener <> neutralise after

-- | The origin of a data block of the code checks' words, which are the
-- bot's own but can quote the delivery.
checksOrigin :: Text
checksOrigin = "the bot's checks, which may quote the delivery"

-- | The origin of a data block of what code read for a claim: its summary,
-- which is the bot's own but can quote the source, and its quote.
readingOrigin :: Text
readingOrigin = "the bot's reading of the source, which may quote it"

-- | Text of the team's, numbered by line, in a data block. Hidden text is
-- taken out before the lines are numbered and not after, because numbering
-- changes how Markdown reads them.
teamText :: Text -> Value
teamText = String . block "team" . numberLines . visible

-- | The milestone issue as a pass's first message opens with it: its
-- number, the day of its report, by which the instructions tell what was
-- delivered in time, and its title in a data block, as the team's word.
issueHeader :: Context -> Text
issueHeader context =
  "Milestone issue #"
    <> T.pack (show (issueRefNumber issue))
    <> maybe "" ((", with a delivery report of " <>) . day) (contextReportTime context)
    <> ":\n"
    <> block "team" (issueRefTitle issue)
  where
    issue = contextIssue context

-- | The most lines one read of a file or a log shows.
windowLimit :: Int
windowLimit = 400

-- | The lines a read asks for, numbered as in the whole text so that a
-- claim can cite them: from @start_line@ (1 when empty) to @end_line@,
-- or as far as the limit allows when @end_line@ is empty. A range past
-- the end is cut at the end.
window :: Value -> Text -> Either Text Text
window input text
  | from < 1 || from > total = Left ("line " <> tshow from <> " is not in the text, which has " <> tshow total <> " lines")
  | to < from = Left ("lines " <> tshow from <> "-" <> tshow to <> " are not a range")
  | to - from + 1 > windowLimit = Left ("a read shows at most " <> tshow windowLimit <> " lines: ask for a shorter range")
  | otherwise = Right (numberLinesFrom from (T.intercalate "\n" (take (end - from + 1) (drop (from - 1) ls))))
  where
    ls = linesOf text
    total = length ls
    from = fromMaybe 1 (intField input "start_line")
    to = fromMaybe (from + windowLimit - 1) (intField input "end_line")
    end = min to total
    tshow = T.pack . show
