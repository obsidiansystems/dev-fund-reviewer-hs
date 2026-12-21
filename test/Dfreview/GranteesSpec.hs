-- | Who wrote the commits of a proposal PR, as GitHub lists them.
module Dfreview.GranteesSpec (spec) where

import Data.Aeson (eitherDecode)
import Data.Maybe (mapMaybe)
import Dfreview.Grantees (CommitAuthor (..))
import Test.Hspec

spec :: Spec
spec = describe "CommitAuthor" $ do
  it "reads who wrote each commit of a pull request, leaving out bots and commits whose e-mail address matches no account" $
    fmap (mapMaybe commitAuthorLogin) (eitherDecode commits) `shouldBe` Right ["alice-dev", "bob-dev"]

  it "reads the person who wrote a commit, not the account that committed it" $
    fmap (mapMaybe commitAuthorLogin) (eitherDecode webEdit) `shouldBe` Right ["alice-dev"]
  where
    -- A page of GitHub's list of a pull request's commits, each commit cut to
    -- its sha and the account GitHub links to its author.
    commits =
      "[{\"sha\": \"d02f00f100d2edd4c5a5c43564233baa17c3485d\", \"author\": {\"login\": \"alice-dev\", \"type\": \"User\"}},\
      \ {\"sha\": \"f32af56b1cc66cbf5c64c91eaa8d6a1a194e4874\", \"author\": {\"login\": \"bob-dev\", \"type\": \"User\"}},\
      \ {\"sha\": \"b83e8fc18ca85d904cc366b163fcc379fe7395f6\", \"author\": {\"login\": \"github-actions[bot]\", \"type\": \"Bot\"}},\
      \ {\"sha\": \"781d1f124e38162e4c0f857ecce7d3bd83a8b5a9\", \"author\": null}]"
    -- An edit made on GitHub's website, which GitHub's own account commits.
    webEdit =
      "[{\"sha\": \"8f78793ea2762c8caa7945262b63ff63e5c5cc91\", \"author\": {\"login\": \"alice-dev\", \"type\": \"User\"}, \"committer\": {\"login\": \"web-flow\", \"type\": \"User\"}}]"
