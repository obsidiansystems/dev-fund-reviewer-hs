-- | The words that say the delivery is live, and those for opening code
-- and for the places a package or code is taken from.
module Dfreview.Evidence.Signals.Live
  ( saysLive
  , openCode
  , registries
  , takenFrom
  , article
  ) where

import Data.Text (Text)
import Dfreview.Evidence.Kinds (docsWords, goesLive, publicOnNetwork, sharedNetworks)
import Dfreview.Regex (Regex, matches, regexI)

-- | A clause of a criterion says the delivery is live. One about docs, a
-- video, a repository or another publication says so only where it names
-- a service too ("the dashboard and its docs are live").
saysLive :: Text -> Bool
saysLive clause =
  matches livePattern clause
    && (matches servicePattern clause || not (matches publicationPattern clause))

-- | The words for a service or an app that is deployed, not those before
-- the name of a publication, as in "API docs" and "demo video".
servicePattern :: Regex
servicePattern =
  regexI
    ( "\\b(?:d?apps?|applications?|services?|products?|facilitators?|dashboards?|explorers?|portals?|web ?sites?|front-?ends?|apis?|servers?"
        <> "|nodes?|bots?|bridges?|demos?|endpoints?|instances?|public deployment|"
        <> publicOnNetwork
        <> ")\\b(?!\\s+"
        <> publications
        <> ")"
    )

-- | What is published, not deployed.
publicationPattern :: Regex
publicationPattern = regexI ("\\b" <> publications)

-- | The words for a publication: docs, videos and courses, code and its
-- releases.
publications :: Text
publications = "(?:" <> docsWords <> "|videos?|recordings?|webinars?|workshops?|courses?|repos?|repositor(?:y|ies)|images?|charts?|matrix|releases?)\\b"

-- | The delivery is live, on a host, in the criteria's words; deployed
-- to or hosted on LocalNet alone, a local cluster, a sandbox, Docker, a
-- participant or validator, a registry or a code host is not, with an
-- adjective before it or none ("on a public GitHub repository"), and
-- neither is code publicly available there or as a package ("a publicly
-- available npm package"). Neither is code that is used in production or
-- ready for it, nor a test in production-like conditions.
livePattern :: Regex
livePattern =
  regexI
    ( goesLive
        <> "|(?<!\\buse )(?<!\\bused )\\bin production\\b(?!-|\\s+(?:scenarios?|conditions?|code)\\b)"
        <> "|\\b(?:running|available|deployed) on "
        <> sharedNetworks
        <> "\\b"
        <> "|\\b(?:public (?:url|endpoint|instance|deployment)|"
        <> publicOnNetwork
        <> ")\\b"
        <> "|\\b(?:deployed (?:to|on|at)|hosted (?:at|on))\\b(?! "
        <> noHost
        <> ")|\\bpublic(?:ly)? (?:available|accessible)\\b(?! "
        <> takenFrom
        <> noHost
        <> "| (?:"
        <> takenFrom
        <> "|as )?"
        <> package
        <> "|"
        <> openCode
        <> ")"
    )
  where
    noHost =
      article
        <> "(?:"
        <> localNetAlone
        <> "|local\\b(?! net\\b)|(?:(?:canton|daml|dpm) )?sandbox|docker|(?:[\\w-]+ )?(?:participants?|validators?)\\b|"
        <> codeHost
        <> ")"
    -- not "LocalNet and DevNet" or "LocalNet/DevNet"
    localNetAlone = "(?:canton )?local ?net(?![\\s,/&]+(?:(?:and|then|to|on)\\s+){0,2}(?:canton )?" <> sharedNetworks <> ")"
    -- a registry, a code host or a package, which may also follow
    -- "publicly available" with no word between
    package = article <> "(?:" <> codeHost <> "|(?:packages?|crates?|librar(?:y|ies)|source code)\\b)"
    codeHost = registries <> "|crates|github|gitlab|registr(?:y|ies)|repos?\\b|repositor(?:y|ies)"

-- | The words for opening code: "under the MIT licence", "as open source".
openCode :: Text
openCode = " under\\b| as open[- ]source"

-- | The registries a package or an image is published on.
registries :: Text
registries = "npm|crates?\\.io|pypi|maven|nuget|(?:package|oci|container|docker|helm) registr(?:y|ies)"

-- | The words before the place a package or code is taken from: "on npm",
-- "from crates.io".
takenFrom :: Text
takenFrom = "(?:on|via|from|through|in|at) "

-- | An article or "its", adjectives, both or neither: "a public GitHub
-- repository", "its own GitHub repository".
article :: Text
article = "(?:an? |the |our |its |their )?(?:(?:public|private|open(?:[- ]source)?|official|shared|own) )*"
