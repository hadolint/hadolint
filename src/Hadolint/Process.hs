module Hadolint.Process (run, ruleInfos, formatRuleList) where

import Hadolint.Config.Configuration (Configuration (..))
import Hadolint.Rule (CheckFailure (..), Failures, Rule, RuleCode, RuleInfo (..), formatRuleInfo)
import Language.Docker.Syntax
import qualified Control.Foldl as Foldl
import qualified Data.IntMap.Strict as SMap
import qualified Data.Sequence as Seq
import qualified Data.Set as Set
import qualified Data.Text as Text
import qualified Hadolint.Pragma
import qualified Hadolint.Rule.DL1001
import qualified Hadolint.Rule.DL3000
import qualified Hadolint.Rule.DL3001
import qualified Hadolint.Rule.DL3002
import qualified Hadolint.Rule.DL3003
import qualified Hadolint.Rule.DL3004
import qualified Hadolint.Rule.DL3006
import qualified Hadolint.Rule.DL3007
import qualified Hadolint.Rule.DL3008
import qualified Hadolint.Rule.DL3009
import qualified Hadolint.Rule.DL3010
import qualified Hadolint.Rule.DL3011
import qualified Hadolint.Rule.DL3012
import qualified Hadolint.Rule.DL3013
import qualified Hadolint.Rule.DL3014
import qualified Hadolint.Rule.DL3015
import qualified Hadolint.Rule.DL3016
import qualified Hadolint.Rule.DL3018
import qualified Hadolint.Rule.DL3019
import qualified Hadolint.Rule.DL3020
import qualified Hadolint.Rule.DL3021
import qualified Hadolint.Rule.DL3022
import qualified Hadolint.Rule.DL3023
import qualified Hadolint.Rule.DL3024
import qualified Hadolint.Rule.DL3025
import qualified Hadolint.Rule.DL3026
import qualified Hadolint.Rule.DL3027
import qualified Hadolint.Rule.DL3028
import qualified Hadolint.Rule.DL3029
import qualified Hadolint.Rule.DL3030
import qualified Hadolint.Rule.DL3032
import qualified Hadolint.Rule.DL3033
import qualified Hadolint.Rule.DL3034
import qualified Hadolint.Rule.DL3035
import qualified Hadolint.Rule.DL3036
import qualified Hadolint.Rule.DL3037
import qualified Hadolint.Rule.DL3038
import qualified Hadolint.Rule.DL3040
import qualified Hadolint.Rule.DL3041
import qualified Hadolint.Rule.DL3042
import qualified Hadolint.Rule.DL3043
import qualified Hadolint.Rule.DL3044
import qualified Hadolint.Rule.DL3045
import qualified Hadolint.Rule.DL3046
import qualified Hadolint.Rule.DL3047
import qualified Hadolint.Rule.DL3048
import qualified Hadolint.Rule.DL3049
import qualified Hadolint.Rule.DL3050
import qualified Hadolint.Rule.DL3051
import qualified Hadolint.Rule.DL3052
import qualified Hadolint.Rule.DL3053
import qualified Hadolint.Rule.DL3054
import qualified Hadolint.Rule.DL3055
import qualified Hadolint.Rule.DL3056
import qualified Hadolint.Rule.DL3057
import qualified Hadolint.Rule.DL3058
import qualified Hadolint.Rule.DL3059
import qualified Hadolint.Rule.DL3060
import qualified Hadolint.Rule.DL3061
import qualified Hadolint.Rule.DL3062
import qualified Hadolint.Rule.DL3063
import qualified Hadolint.Rule.DL3064
import qualified Hadolint.Rule.DL3065
import qualified Hadolint.Rule.DL3066
import qualified Hadolint.Rule.DL3067
import qualified Hadolint.Rule.DL3068
import qualified Hadolint.Rule.DL3069
import qualified Hadolint.Rule.DL4000
import qualified Hadolint.Rule.DL4001
import qualified Hadolint.Rule.DL4003
import qualified Hadolint.Rule.DL4004
import qualified Hadolint.Rule.DL4005
import qualified Hadolint.Rule.DL4006
import qualified Hadolint.Rule.Shellcheck
import qualified Hadolint.Shell as Shell


data AnalisisResult = AnalisisResult
  { -- | The set of ignored rules per line
    ignored :: SMap.IntMap (Set.Set RuleCode),
    -- | The set of ignored rules per build stage
    stageIgnored :: SMap.IntMap (Set.Set RuleCode),
    -- | The set of globally ignored rules
    globalIgnored :: Set.Set RuleCode,
    -- | A set of failures collected for reach rule
    failed :: Failures
  }

run :: Configuration -> [InstructionPos Text.Text] -> Failures
run config dockerfile = Seq.filter shouldKeep failed
  where
    AnalisisResult {..} = Foldl.fold (analyze config) dockerfile

    shouldKeep CheckFailure {line, code}
      | disableIgnorePragma config = True
      | otherwise = not $
          code `Set.member` Set.unions [ ignores line, stageIgnores line, globalIgnores ]

    ignores :: Int -> Set.Set RuleCode
    ignores line =
      case SMap.lookup line ignored of
        Just set -> set
        _ -> Set.empty

    stageIgnores :: Int -> Set.Set RuleCode
    stageIgnores line = do
      let ls = 0:[x | x <- SMap.keys stageIgnored, x < line]
      case SMap.lookup (last ls) stageIgnored of
        Just set -> set
        _ -> Set.empty

    globalIgnores :: Set.Set RuleCode
    globalIgnores = globalIgnored

analyze ::
  Configuration ->
  Foldl.Fold (InstructionPos Text.Text) AnalisisResult
analyze config =
  AnalisisResult
    <$> Hadolint.Pragma.ignored
    <*> Hadolint.Pragma.stageIgnored
    <*> Hadolint.Pragma.globalIgnored
    <*> Foldl.premap parseShell (failures config)

parseShell :: InstructionPos Text.Text -> InstructionPos Shell.ParsedShell
parseShell = fmap Shell.parseShell

failures :: Configuration -> Rule Shell.ParsedShell
failures Configuration {allowedRegistries, labelSchema, strictLabels} =
  Hadolint.Rule.DL1001.rule
    <> Hadolint.Rule.DL3000.rule
    <> Hadolint.Rule.DL3001.rule
    <> Hadolint.Rule.DL3002.rule
    <> Hadolint.Rule.DL3003.rule
    <> Hadolint.Rule.DL3004.rule
    <> Hadolint.Rule.DL3006.rule
    <> Hadolint.Rule.DL3007.rule
    <> Hadolint.Rule.DL3008.rule
    <> Hadolint.Rule.DL3009.rule
    <> Hadolint.Rule.DL3010.rule
    <> Hadolint.Rule.DL3011.rule
    <> Hadolint.Rule.DL3012.rule
    <> Hadolint.Rule.DL3013.rule
    <> Hadolint.Rule.DL3014.rule
    <> Hadolint.Rule.DL3015.rule
    <> Hadolint.Rule.DL3016.rule
    <> Hadolint.Rule.DL3018.rule
    <> Hadolint.Rule.DL3019.rule
    <> Hadolint.Rule.DL3020.rule
    <> Hadolint.Rule.DL3021.rule
    <> Hadolint.Rule.DL3022.rule
    <> Hadolint.Rule.DL3023.rule
    <> Hadolint.Rule.DL3024.rule
    <> Hadolint.Rule.DL3025.rule
    <> Hadolint.Rule.DL3026.rule allowedRegistries
    <> Hadolint.Rule.DL3027.rule
    <> Hadolint.Rule.DL3028.rule
    <> Hadolint.Rule.DL3029.rule
    <> Hadolint.Rule.DL3030.rule
    <> Hadolint.Rule.DL3032.rule
    <> Hadolint.Rule.DL3033.rule
    <> Hadolint.Rule.DL3034.rule
    <> Hadolint.Rule.DL3035.rule
    <> Hadolint.Rule.DL3036.rule
    <> Hadolint.Rule.DL3037.rule
    <> Hadolint.Rule.DL3038.rule
    <> Hadolint.Rule.DL3040.rule
    <> Hadolint.Rule.DL3041.rule
    <> Hadolint.Rule.DL3042.rule
    <> Hadolint.Rule.DL3043.rule
    <> Hadolint.Rule.DL3044.rule
    <> Hadolint.Rule.DL3045.rule
    <> Hadolint.Rule.DL3046.rule
    <> Hadolint.Rule.DL3047.rule
    <> Hadolint.Rule.DL3048.rule
    <> Hadolint.Rule.DL3049.rule labelSchema
    <> Hadolint.Rule.DL3050.rule labelSchema strictLabels
    <> Hadolint.Rule.DL3051.rule labelSchema
    <> Hadolint.Rule.DL3052.rule labelSchema
    <> Hadolint.Rule.DL3053.rule labelSchema
    <> Hadolint.Rule.DL3054.rule labelSchema
    <> Hadolint.Rule.DL3055.rule labelSchema
    <> Hadolint.Rule.DL3056.rule labelSchema
    <> Hadolint.Rule.DL3057.rule
    <> Hadolint.Rule.DL3058.rule labelSchema
    <> Hadolint.Rule.DL3059.rule
    <> Hadolint.Rule.DL3060.rule
    <> Hadolint.Rule.DL3061.rule
    <> Hadolint.Rule.DL3062.rule
    <> Hadolint.Rule.DL3063.rule
    <> Hadolint.Rule.DL3064.rule
    <> Hadolint.Rule.DL3065.rule
    <> Hadolint.Rule.DL3066.rule
    <> Hadolint.Rule.DL3067.rule
    <> Hadolint.Rule.DL3068.rule
    <> Hadolint.Rule.DL3069.rule
    <> Hadolint.Rule.DL4000.rule
    <> Hadolint.Rule.DL4001.rule
    <> Hadolint.Rule.DL4003.rule
    <> Hadolint.Rule.DL4004.rule
    <> Hadolint.Rule.DL4005.rule
    <> Hadolint.Rule.DL4006.rule
    <> Hadolint.Rule.Shellcheck.rule

ruleInfos :: [RuleInfo]
ruleInfos =
  [ RuleInfo "DL1001" "Please refrain from using inline ignore pragmas `# hadolint ignore=DLxxxx`.",
    RuleInfo "DL3000" "Use absolute WORKDIR",
    RuleInfo "DL3001" "For some bash commands it makes no sense running them in a Docker container like `ssh`, `vim`, `shutdown`, `service`, `ps`, `free`, `top`, `kill`, `mount`, `ifconfig`",
    RuleInfo "DL3002" "Last USER should not be root",
    RuleInfo "DL3003" "Use WORKDIR to switch to a directory",
    RuleInfo "DL3004" "Do not use sudo as it leads to unpredictable behavior. Use a tool like gosu to enforce root",
    RuleInfo "DL3006" "Always tag the version of an image explicitly",
    RuleInfo "DL3007" "Using latest is prone to errors if the image will ever update. Pin the version explicitly to a release tag",
    RuleInfo "DL3008" "Pin versions in apt get install. Instead of `apt-get install <package>` use `apt-get install <package>=<version>`",
    RuleInfo "DL3009" "Delete the apt lists (/var/lib/apt/lists) after installing something",
    RuleInfo "DL3010" "Use `ADD` for extracting archives into an image",
    RuleInfo "DL3011" "Valid UNIX ports range from 0 to 65535",
    RuleInfo "DL3012" "Multiple `HEALTHCHECK` instructions",
    RuleInfo "DL3013" "Pin versions in pip. Instead of `pip install <package>` use `pip install <package>==<version>` or `pip install --requirement <requirements file>`",
    RuleInfo "DL3014" "Use the `-y` switch to avoid manual input `apt-get -y install <package>`",
    RuleInfo "DL3015" "Avoid additional packages by specifying `--no-install-recommends`",
    RuleInfo "DL3016" "Pin versions in npm. Instead of `npm install <package>` use `npm install <package>@<version>`",
    RuleInfo "DL3018" "Pin versions in apk add. Instead of `apk add <package>` use `apk add <package>=<version>`",
    RuleInfo "DL3019" "Use the `--no-cache` switch to avoid the need to use `--update` and remove `/var/cache/apk/*` when done installing packages",
    RuleInfo "DL3020" "Use COPY instead of ADD for files and folders",
    RuleInfo "DL3021" "COPY with more than 2 arguments requires the last argument to end with /",
    RuleInfo "DL3022" "`COPY --from` should reference a previously defined `FROM` alias",
    RuleInfo "DL3023" "`COPY --from` cannot reference its own `FROM` alias",
    RuleInfo "DL3024" "FROM aliases (stage names) must be unique",
    RuleInfo "DL3025" "Use arguments JSON notation for CMD and ENTRYPOINT arguments",
    RuleInfo "DL3026" "Use only an allowed registry in the FROM image",
    RuleInfo "DL3027" "Do not use apt as it is meant to be an end-user tool, use apt-get or apt-cache instead",
    RuleInfo "DL3028" "Pin versions in gem install. Instead of `gem install <gem>` use `gem install <gem>:<version>`",
    RuleInfo "DL3029" "Do not use --platform flag with FROM",
    RuleInfo "DL3030" "Use the -y switch to avoid manual input `yum install -y <package>`",
    RuleInfo "DL3032" "`yum clean all` missing after yum command.",
    RuleInfo "DL3033" "Specify version with `yum install -y <package>-<version>`.",
    RuleInfo "DL3034" "Non-interactive switch missing from `zypper` command: `zypper install -y`",
    RuleInfo "DL3035" "Do not use `zypper dist-upgrade`.",
    RuleInfo "DL3036" "`zypper clean` missing after zypper use.",
    RuleInfo "DL3037" "Specify version with `zypper install -y <package>=<version>`.",
    RuleInfo "DL3038" "Use the -y switch to avoid manual input `dnf install -y <package>`",
    RuleInfo "DL3040" "`dnf clean all` missing after dnf command.",
    RuleInfo "DL3041" "Specify version with `dnf install -y <package>-<version>`.",
    RuleInfo "DL3042" "Avoid use of cache directory with pip. Use `pip install --no-cache-dir <package>`",
    RuleInfo "DL3043" "`ONBUILD`, `FROM` or `MAINTAINER` triggered from within `ONBUILD` instruction.",
    RuleInfo "DL3044" "Do not refer to an environment variable within the same `ENV` statement where it is defined.",
    RuleInfo "DL3045" "`COPY` to a relative destination without `WORKDIR` set.",
    RuleInfo "DL3046" "`useradd` without flag `-l` and high UID will result in excessively large Image.",
    RuleInfo "DL3047" "Avoid use of wget without progress bar. Use `wget --progress=dot:giga <url>`. Or consider using `-q` or `-nv` (shorthands for `--quiet` or `--no-verbose`).",
    RuleInfo "DL3048" "Invalid label key.",
    RuleInfo "DL3049" "Label `<label>` is missing.",
    RuleInfo "DL3050" "Superfluous label(s) present.",
    RuleInfo "DL3051" "label `<label>` is empty.",
    RuleInfo "DL3052" "Label `<label>` is not a valid URL.",
    RuleInfo "DL3053" "Label `<label>` is not a valid time format - must conform to RFC3339.",
    RuleInfo "DL3054" "Label `<label>` is not a valid SPDX identifier.",
    RuleInfo "DL3055" "Label `<label>` is not a valid git hash.",
    RuleInfo "DL3056" "Label `<label>` does not conform to semantic versioning.",
    RuleInfo "DL3057" "`HEALTHCHECK` instruction missing.",
    RuleInfo "DL3058" "Label `<label>` is not a valid email format - must conform to RFC5322.",
    RuleInfo "DL3059" "Multiple consecutive `RUN` instructions. Consider consolidation.",
    RuleInfo "DL3060" "`yarn cache clean` missing after `yarn install` was run.",
    RuleInfo "DL3061" "Invalid instruction order. Dockerfile must begin with `FROM`, `ARG` or comment.",
    RuleInfo "DL3062" "Pin versions in go. Instead of `go install <package>` use `go install <package>@<version>`",
    RuleInfo "DL3063" "stage name should not be a reserved word",
    RuleInfo "DL3064" "Potentially sensitive data should not be used in the `ARG` or `ENV` commands",
    RuleInfo "DL3065" "Setting `FROM --platform` to predefined `$TARGETPLATFORM` in is redundant as this is the default behavior",
    RuleInfo "DL3066" "Non-numeric user-id may not be resolvable by host system",
    RuleInfo "DL3067" "Do not copy an entire filesystem from another stage",
    RuleInfo "DL3068" "Pin versions in pecl. Instead of `pecl install <package>` use `pecl install <package>-<version>`",
    RuleInfo "DL3069" "Pin versions in composer. Instead of `composer require <vendor>/<package>` use `composer require <vendor>/<package>:<version>`",
    RuleInfo "DL4000" "MAINTAINER is deprecated",
    RuleInfo "DL4001" "Either use Wget or Curl but not both",
    RuleInfo "DL4003" "Multiple `CMD` instructions found. If you list more than one `CMD` then only the last `CMD` will take effect",
    RuleInfo "DL4004" "Multiple `ENTRYPOINT` instructions found. If you list more than one `ENTRYPOINT` then only the last `ENTRYPOINT` will take effect",
    RuleInfo "DL4005" "Use SHELL to change the default shell",
    RuleInfo "DL4006" "Set the SHELL option -o pipefail before RUN with a pipe in it. If you are using /bin/sh in an alpine image or if your shell is symlinked to busybox then consider explicitly setting your SHELL to /bin/ash, or disable this check"
  ]

formatRuleList :: Text.Text
formatRuleList = Text.unlines (map formatRuleInfo ruleInfos)
