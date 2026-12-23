-- | The members of the SIG tables of the Fund's @sig-directory.md@, read
-- through 'Dfreview.Markdown.tables'. A table whose header holds a GitHub
-- column is a SIG roster; each of its rows gives a person with role sig,
-- their name and their organization. A row without a usable login names
-- nobody, so it is left out.
module Dfreview.People.Sig
  ( RosterRow (..)
  , rosterRows
  , loginOf
  ) where

import Control.Applicative ((<|>))
import Data.Char (isAlphaNum)
import Data.Map.Strict qualified as Map
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Markdown (Row (..), Table (..), plain, tables)
import Dfreview.Markdown qualified as Md

-- | One row of a SIG table.
data RosterRow = RosterRow
  { rowLogin :: Text
  , rowName :: Maybe Text
  , rowOrg :: Maybe Text
  , rowLine :: Int
  }
  deriving stock (Eq, Show)

-- | The rows of every SIG table, in the order of their logins. The same
-- login in several rows gives one row that keeps the organization of the
-- last of them that names one.
rosterRows :: Text -> [RosterRow]
rosterRows md = Map.elems (foldl' addRow Map.empty rows)
  where
    rows =
      [ (loginOf cell, name, org, Md.rowLine row)
      | table <- tables md
      , Just githubColumn <- [githubColumnOf (tableHeader table)]
      , row <- tableRows table
      , Just cell <- [atColumn githubColumn row]
      , let name = textColumn "name" table row
      , let org = textColumn "organization" table row
      ]
    addRow byLogin (login, name, org, line) =
      case login of
        Nothing -> byLogin
        Just l ->
          Map.insertWith
            (\new old -> new{rowOrg = rowOrg new <|> rowOrg old})
            l
            RosterRow{rowLogin = l, rowName = name, rowOrg = org, rowLine = line}
            byLogin

-- | The column of a table's header that holds the GitHub login, when it has one.
githubColumnOf :: [Text] -> Maybe Int
githubColumnOf header =
  case [i | (i, cell) <- zip [0 ..] header, isGithubCell cell] of
    (i : _) -> Just i
    [] -> Nothing
  where
    isGithubCell cell = T.takeWhile (/= ' ') (T.toLower cell) == "github"

-- | A named column's cell as text, when the table has that column.
textColumn :: Text -> Table -> Row -> Maybe Text
textColumn name table row = do
  i <- findColumn name (tableHeader table)
  atColumn i row

-- | The position of a header cell, by its first word.
findColumn :: Text -> [Text] -> Maybe Int
findColumn name header =
  case [i | (i, cell) <- zip [0 ..] header, T.takeWhile (/= ' ') (T.toLower cell) == name] of
    (i : _) -> Just i
    [] -> Nothing

-- | A row's cell in one column, as plain text without Markdown.
atColumn :: Int -> Row -> Maybe Text
atColumn i row = cleanCell =<< at i (rowCells row)
  where
    at n xs = if n < 0 || n >= length xs then Nothing else Just (xs !! n)

-- | A cell as the roster reads it: stripped, with a link or an image label
-- left as its text, and nothing when the cell is empty.
cleanCell :: Text -> Maybe Text
cleanCell cell =
  let text = T.strip (plain cell)
   in if T.null text then Nothing else Just text

-- | A cell as a login: from a @github.com/<login>@ address or a bare
-- @login@ or @\@login@, or nothing when the cell is not one.
loginOf :: Text -> Maybe Text
loginOf cell
  | T.null (T.strip cell) = Nothing
  | Just login <- loginFrom (T.strip cell) = Just login
  -- the cell holds Markdown, such as a link to the profile page: its plain
  -- text, or its address, holds the login
  | Just shown <- cleanCell cell = loginFrom shown
  | otherwise = Nothing
  where
    loginFrom text
      | Just login <- T.stripPrefix "@" text = plainLogin login
      | Just login <- githubLoginOf text = plainLogin login
      | otherwise = plainLogin text
    plainLogin text = if isLogin text then Just text else Nothing

-- | A login from a @github.com/<login>@ address, when the cell holds one.
githubLoginOf :: Text -> Maybe Text
githubLoginOf text = case T.breakOn "github.com/" text of
  (_, rest) | T.null rest -> Nothing
  _ -> Just (T.takeWhile isLoginChar (T.drop (T.length "github.com/") (snd (T.breakOn "github.com/" text))))

-- | Whether a text is a GitHub login: letters, digits and hyphens.
isLogin :: Text -> Bool
isLogin text = not (T.null text) && T.all isLoginChar text

isLoginChar :: Char -> Bool
isLoginChar c = isAlphaNum c || c == '-'
