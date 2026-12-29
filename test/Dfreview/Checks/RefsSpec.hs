-- | Tests of reading the names of a repository's branches and tags, and of
-- finding the branch that the links of a report name.
module Dfreview.Checks.RefsSpec (spec) where

import Data.Aeson (Value (..), object, toJSON, (.=))
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Checks.Refs (linkedBranch, mostNamed, refNames)
import Dfreview.GitHub (GhError (..))
import Dfreview.StandIn (Call (..), asking)
import Test.Hspec (Spec, describe, it, shouldBe, shouldReturn)

spec :: Spec
spec = do
  describe "refNames" $
    it "gives the branches and the tags that start with a text, and the error when one of the two lists cannot be read" $ do
      fst <$> asking (listing [("heads", ["m4", "m4-old"]), ("tags", ["m4.1"])]) (\gh -> refNames gh "acme/widget" "m4") `shouldReturn` Right ["m4", "m4-old", "m4.1"]
      fst <$> asking (listing [("heads", ["m4"])]) (\gh -> refNames gh "acme/widget" "m4") `shouldReturn` Left GhNotFound

  describe "linkedBranch" $ do
    it "takes the branch that most links into the repository's files and folders name, also one whose name holds a slash" $ do
      let named = branchOf ["m4", "main", "feature/clock"]
      named ["tree/main", "tree/m4/examples/demo", "blob/m4/README.md#running"] `shouldReturn` Just "m4"
      named ["blob/feature/clock/src/Clock.daml"] `shouldReturn` Just "feature/clock"
    it "counts each link once when the name of one branch starts with that of another" $
      branchOf ["m1", "m10"] ["tree/m1/a", "tree/m1/b", "tree/m1/c", "tree/m10/a", "tree/m10/b"] `shouldReturn` Just "m1"
    it "takes none from links at a commit or a tag, to another page or into another repository, nor when the branches cannot be read" $ do
      branchOf ["m4"] ["tree/v1.2.0", "blob/0123456789abcdef0123456789abcdef01234567/README.md", "releases/tag/m4", "m4"] `shouldReturn` Nothing
      fst <$> asking (heads ["m4"]) (\gh -> linkedBranch gh "acme/widget" ["https://github.com/acme/other/tree/m4"]) `shouldReturn` Nothing
      fst <$> asking (const (500, Null)) (\gh -> linkedBranch gh "acme/widget" ["https://github.com/acme/widget/tree/m4"]) `shouldReturn` Nothing

  describe "mostNamed" $
    it "gives the name that stands most often, the first of those that stand as often, and none for no name" $
      map mostNamed [["a", "b", "b"], ["b", "a", "a", "b"], []] `shouldBe` [Just "b", Just "b", Nothing]
  where
    -- the branch that links at these addresses in acme/widget name, when it has these branches
    branchOf branches paths =
      fst <$> asking (heads branches) (\gh -> linkedBranch gh "acme/widget" (map ("https://github.com/acme/widget/" <>) paths))
    heads branches = listing [("heads", branches), ("tags", [])]

-- | GitHub's answers for a repository with these names under @heads@ and
-- @tags@. A list that is not given is not found.
listing :: [(Text, [Text])] -> Call -> (Int, Value)
listing spaces call = case T.splitOn "/git/matching-refs/" (callPath call) of
  [_, asked]
    | (space, start) <- T.breakOn "/" asked
    , Just names <- lookup space spaces ->
        (200, toJSON [object ["ref" .= ("refs/" <> space <> "/" <> name)] | name <- names, T.drop 1 start `T.isPrefixOf` name])
  _ -> (404, Null)
