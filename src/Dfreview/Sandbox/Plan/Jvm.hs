-- | The planner of JVM builds. Maven, Gradle and sbt learn what a build
-- needs only by running it, so phase 1 runs the build through its tests
-- with no test selected, which fills the caches under @/w@, and phase 2
-- runs the tests offline.
module Dfreview.Sandbox.Plan.Jvm
  ( mavenPlan
  , gradlePlan
  , sbtPlan
  , jdkFor
  ) where

import Data.Char (digitToInt, isDigit)
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Dfreview.Regex (Regex, allCaptures, regex)
import Dfreview.Sandbox.Plan.Common (LangPlan (..))
import Dfreview.Sandbox.Project (ProjectFiles, filesOf)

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

-- | @export JAVA_HOME=... PATH=...@ for one JDK.
javaHome :: Int -> Text
javaHome j =
  "export JAVA_HOME=/opt/toolchains/jdk"
    <> shown
    <> " PATH=/opt/toolchains/jdk"
    <> shown
    <> "/bin:$PATH && "
  where
    shown = T.pack (show j)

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
    "(?:<maven\\.compiler\\.(?:release|source|target)>[ \\t]*(?:1\\.)?(\\d{1,2})[ \\t]*<|<java\\.version>[ \\t]*(?:1\\.)?(\\d{1,2})[ \\t]*<|<release>[ \\t]*(\\d{1,2})[ \\t]*</release)"

-- | And a Gradle build: the toolchain, Kotlin's, the source and target
-- compatibility, and the compiler's release.
gradleJava :: Regex
gradleJava =
  regex
    "(?:JavaLanguageVersion\\.of\\([ \\t]*(\\d{1,2})[ \\t]*\\)\
    \|\\bjvmToolchain\\([ \\t]*(\\d{1,2})[ \\t]*\\)\
    \|\\bJavaVersion\\.VERSION_(?:1_)?(\\d{1,2})\\b\
    \|\\b(?:source|target)Compatibility[ \\t]*=[ \\t]*['\"]?(?:1\\.)?(\\d{1,2})\\b)"

-- | The Gradle version a wrapper's properties name in the distribution's
-- address, @8.10.2@ for one.
wrapperGradle :: Text -> Maybe Text
wrapperGradle properties = case filter (T.isInfixOf "distributionUrl") (T.lines properties) of
  (line : _) ->
    let after = fst (T.breakOn "gradle-" line)
        name = snd (T.breakOnEnd "gradle-" (T.drop (T.length after) line))
        version = T.takeWhile (\c -> isDigit c || c == '.') name
     in if T.null version then Nothing else Just version
  [] -> Nothing

gradleMajor :: Text -> Int
gradleMajor version = case T.splitOn "." version of
  (first : _) -> readInt (T.unpack first)
  [] -> 0
  where
    readInt s = case reads s of [(n, "")] -> n :: Int; _ -> 0

-- | The plan of a Maven build. Phase 1 runs its test phase with a method
-- filter no test has, which fills the caches, and writes the proxy's
-- settings, which Maven reads from there alone; phase 2 runs the tests
-- offline.
mavenPlan :: ProjectFiles -> LangPlan
mavenPlan files =
  LangPlan
    { langFetch =
        javaHome j
          <> "p=${HTTPS_PROXY#http://} && mkdir -p /w/home/.m2 && printf '%s\\n' '<settings><proxies><proxy><id>dfreview</id><active>true</active><protocol>http</protocol><host>'\"${p%:*}\"'</host><port>'\"${p##*:}\"'</port></proxy></proxies></settings>' > /w/home/.m2/settings.xml && mvn -B -ntp test dependency:resolve-plugins -Dtest='*#dfreviewFetchOnly' -Dsurefire.failIfNoSpecifiedTests=false -Dmaven.test.failure.ignore=true"
    , langTest = Just (javaHome j <> "mvn -B -ntp -o test")
    , langWords =
        "the Maven build through its test phase with no test run, then mvn test offline, on JDK "
          <> T.pack (show j)
    }
  where
    j = jdkFor (filesOf "pom.xml" files >>= newestJava pomJava) 25

-- | The plan of a Gradle build. Phase 1 writes the properties that make the
-- image's JDKs the build's toolchains, runs the test task with no test
-- selected, and phase 2 runs @gradle test@ offline.
gradlePlan :: ProjectFiles -> LangPlan
gradlePlan files =
  LangPlan
    { langFetch =
        tc
          <> "mkdir -p /w/gradle/init.d && printf '%s\\n' 'org.gradle.java.installations.paths=/opt/toolchains/jdk17,/opt/toolchains/jdk21,/opt/toolchains/jdk25' 'org.gradle.java.installations.auto-download=false' > /w/gradle/gradle.properties && gradle --no-daemon --console=plain test --tests dfreview.FetchOnly"
    , langTest = Just (tc <> "gradle --offline --no-daemon --console=plain test")
    , langWords =
        "the Gradle build of its tests with no test run, then gradle test offline, with Gradle "
          <> T.pack (show g)
          <> ", on JDK "
          <> T.pack (show j)
    }
  where
    -- The image has Gradle 8 and 9: a wrapper's 9 or later runs with 9, an
    -- older one with 8, which runs on Java 21 at most.
    wanted = filesOf "gradle/wrapper/gradle-wrapper.properties" files >>= wrapperGradle
    g = case fmap gradleMajor wanted of
      Just version | version < 9 -> 8 :: Int
      _ -> 9
    j = jdkFor (javaOf (filesOf "build.gradle" files <> filesOf "build.gradle.kts" files)) (if g == 8 then 21 else 25)
    tc =
      "export JAVA_HOME=/opt/toolchains/jdk"
        <> T.pack (show j)
        <> " PATH=/opt/toolchains/gradle"
        <> T.pack (show g)
        <> "/bin:$PATH && "
    javaOf (Just build) = newestJava gradleJava build
    javaOf Nothing = Nothing

-- | The plan of an sbt build, on JDK 17, which compiles every Scala release
-- since mid-2021.
sbtPlan :: LangPlan
sbtPlan =
  LangPlan
    { langFetch = javaHome 17 <> "sbt -java-home /opt/toolchains/jdk17 -batch -no-colors Test/compile"
    , langTest = Just (javaHome 17 <> "sbt -java-home /opt/toolchains/jdk17 -batch -no-colors test")
    , langWords = "sbt Test/compile, then sbt test offline, on JDK 17"
    }
