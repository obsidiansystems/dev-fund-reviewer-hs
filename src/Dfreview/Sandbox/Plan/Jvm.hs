-- | The planner for JVM builds: Maven, Gradle and sbt.
--
-- These tools find out what a build needs only by running it. Phase 1
-- therefore runs the build up to its tests with no test selected, which
-- fills the tool's caches under @\/w@. Phase 2 runs the tests offline.
--
-- None of the three reads the @HTTPS_PROXY@ variable, so phase 1 tells
-- each of them about the session's proxy in the way that tool understands.
module Dfreview.Sandbox.Plan.Jvm
  ( mavenPlan
  , gradlePlan
  , sbtPlan
  , jdkFor
  , jdks
  ) where

import Data.Char (digitToInt, isDigit)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, allCaptures, captures, regex)
import Dfreview.Sandbox.Plan.Common
import Dfreview.Sandbox.Project (ProjectFiles, filesOf)
import Text.Read (readMaybe)

-- | The JDKs of the run image, each at @/opt/toolchains/jdk<major>@.
jdks :: [Int]
jdks = [17, 21, 25]

-- | The JDK a build runs on: the image's oldest that has the newest Java
-- version the build names, at most @newest@; else the image's default, 21.
jdkFor :: Maybe Int -> Int -> Int
jdkFor declared newest = case declared of
  Nothing -> 21
  Just version
    | version >= 6 && version <= 40 -> min newest (firstAtLeast version)
    | otherwise -> 21
  where
    firstAtLeast v = case filter (>= v) jdks of
      (j : _) -> j
      [] -> newest

-- | The newest Java version a build file names, by the spellings its tool
-- writes, each group of the pattern one spelling.
newestJava :: Regex -> Text -> Maybe Int
newestJava pattern text =
  case mapMaybe firstGroup (allCaptures pattern text) of
    [] -> Nothing
    found -> Just (maximum found)
  where
    firstGroup groups = case [g | g <- groups, not (T.null g)] of
      (g : _) -> readInt g
      [] -> Nothing
    readInt t = if T.all isDigit t && not (T.null t) then Just (T.foldl' step 0 t) else Nothing
      where
        step total digit = total * 10 + digitToInt digit

-- | Where a @pom.xml@ names its Java version: the compiler's properties,
-- its plugin's release, Spring Boot's @java.version@, and the version the
-- enforcer plugin requires.
pomJava :: Regex
pomJava =
  regex
    "(?:<maven\\.compiler\\.(?:release|source|target)>[ \\t]*(?:1\\.)?(\\d{1,2})[ \\t]*<\
    \|<java\\.version>[ \\t]*(?:1\\.)?(\\d{1,2})[ \\t]*<\
    \|<release>[ \\t]*(\\d{1,2})[ \\t]*</release\
    \|<requireJavaVersion>\\s*<version>[ \\t]*[\\[(]?(?:1\\.)?(\\d{1,2}))"

-- | And a Gradle build: the toolchain, Kotlin's, the source and target
-- compatibility, and the compiler's release.
gradleJava :: Regex
gradleJava =
  regex
    "(?:JavaLanguageVersion\\.of\\([ \\t]*(\\d{1,2})[ \\t]*\\)\
    \|\\bjvmToolchain\\([ \\t]*(\\d{1,2})[ \\t]*\\)\
    \|\\bJavaVersion\\.VERSION_(?:1_)?(\\d{1,2})\\b\
    \|\\b(?:source|target)Compatibility[ \\t]*=[ \\t]*['\"]?(?:1\\.)?(\\d{1,2})\\b)"

-- | The major version of Gradle that a wrapper's properties file names in
-- the address of its distribution, such as 8 for @gradle-8.10.2-bin.zip@.
wrapperGradleMajor :: Text -> Maybe Int
wrapperGradleMajor properties = do
  [major] <- captures (regex "distributionUrl.*gradle-(\\d+)\\.") properties
  readMaybe (T.unpack major)

-- | Shell commands that read the proxy's host and port out of
-- @HTTPS_PROXY@ into the variables @proxy_host@ and @proxy_port@.
readProxy :: [Text]
readProxy = ["p=${HTTPS_PROXY#http://}", "proxy_host=${p%:*}", "proxy_port=${p##*:}"]

-- | A command that tells every JVM started after it to use the proxy.
-- Gradle and sbt take their proxy from these system properties.
proxyForJvm :: Text
proxyForJvm =
  "export JAVA_TOOL_OPTIONS=\"-Dhttps.proxyHost=$proxy_host -Dhttps.proxyPort=$proxy_port -Dhttp.proxyHost=$proxy_host -Dhttp.proxyPort=$proxy_port\""

-- | The plan for a Maven build. Maven takes its proxy only from its
-- settings file, so phase 1 writes one. The test phase then runs with a
-- filter that matches no test, which downloads every plugin and
-- dependency the tests need.
mavenPlan :: ProjectFiles -> LangPlan
mavenPlan files =
  emptyPlan
    { langEnv = javaToolchain (jdkFor (filesOf "pom.xml" files >>= newestJava pomJava) 25)
    , langSources = ["maven"]
    , langFetch =
        readProxy
          <> [ "mkdir -p /w/home/.m2"
             , "printf '%s\\n' \"<settings><proxies><proxy><id>dfreview</id><active>true</active><protocol>http</protocol><host>$proxy_host</host><port>$proxy_port</port></proxy></proxies></settings>\" > /w/home/.m2/settings.xml"
             , "mvn -B -ntp test dependency:resolve-plugins -Dtest='*#dfreviewFetchOnly' -Dsurefire.failIfNoSpecifiedTests=false -Dmaven.test.failure.ignore=true"
             ]
    , langTest = ["mvn -B -ntp -o test"]
    , langCommand = "mvn test"
    }

-- | The plan for a Gradle build.
--
-- The image has Gradle 8 and 9. A wrapper that asks for a version before 9
-- gets Gradle 8, which runs on Java 21 at most; anything else gets 9.
--
-- Phase 1 writes two files into Gradle's home under @\/w@. The properties
-- file makes the image's JDKs the only toolchains and forbids Gradle to
-- download another. The init script lets a test task succeed when its
-- filter matches no test, which is how phase 1 runs the build without
-- running the tests, and makes phase 2 print a failed test's exception in
-- full: its message and causes say what the test lacked, and by default
-- Gradle prints only its class and place.
gradlePlan :: ProjectFiles -> LangPlan
gradlePlan files =
  emptyPlan
    { langEnv =
        [ ("JAVA_HOME", "/opt/toolchains/jdk" <> T.pack (show jdk))
        , ("PATH", "/opt/toolchains/gradle" <> T.pack (show gradle) <> "/bin:/opt/toolchains/jdk" <> T.pack (show jdk) <> "/bin:$PATH")
        , ("GRADLE_USER_HOME", "/w/gradle")
        ]
    , langSources = ["gradle"]
    , langFetch =
        readProxy
          <> [ proxyForJvm
             , "mkdir -p /w/gradle/init.d"
             , "printf '%s\\n' 'org.gradle.java.installations.paths=/opt/toolchains/jdk17,/opt/toolchains/jdk21,/opt/toolchains/jdk25' 'org.gradle.java.installations.auto-download=false' > /w/gradle/gradle.properties"
             , "printf '%s\\n' 'allprojects { tasks.withType(Test).configureEach { filter.failOnNoMatchingTests = false; testLogging.exceptionFormat = \"full\" } }' > /w/gradle/init.d/dfreview.gradle"
             , "gradle --no-daemon --console=plain test --tests dfreview.FetchOnly"
             ]
    , langTest = ["gradle --offline --no-daemon --console=plain test"]
    , langCommand = "gradle test"
    }
  where
    gradle = case filesOf "gradle/wrapper/gradle-wrapper.properties" files >>= wrapperGradleMajor of
      Just major | major < 9 -> 8 :: Int
      _ -> 9
    declaredJava = filesOf "build.gradle" files <> filesOf "build.gradle.kts" files >>= newestJava gradleJava
    jdk = jdkFor declaredJava (if gradle == 8 then 21 else 25)

-- | The plan for an sbt build. The image's sbt runs on the image's default
-- JDK, 21, whatever @JAVA_HOME@ names. It compiles and tests in one process,
-- whose heap is 1 GB, or a quarter of the container's memory when the project
-- names another memory option, and a large build runs out of both. So it gets
-- three quarters here, with the stack that sbt sets beside its own 1 GB. sbt
-- reads @JAVA_OPTS@ first, so what the project's own files name still wins.
sbtPlan :: LangPlan
sbtPlan =
  emptyPlan
    { langEnv = [("JAVA_OPTS", "'-XX:MaxRAMPercentage=75 -Xss4M'")]
    , langSources = ["sbt", "maven"]
    , langFetch = readProxy <> [proxyForJvm, "sbt -batch -no-colors Test/compile"]
    , langTest = ["sbt -batch -no-colors test"]
    , langCommand = "sbt test"
    }
