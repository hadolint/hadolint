module Hadolint.Process (run) where

import Control.Foldl qualified as Foldl
import Data.IntMap.Strict qualified as SMap
import Data.Sequence qualified as Seq
import Data.Set qualified as Set
import Data.Text qualified as Text
import Hadolint.Config.Configuration (Configuration (..))
import Hadolint.Pragma qualified
import Hadolint.Rule (CheckFailure (..), Failures, Rule, RuleCode)
import Hadolint.Rule.DL1001 qualified
import Hadolint.Rule.DL3000 qualified
import Hadolint.Rule.DL3001 qualified
import Hadolint.Rule.DL3002 qualified
import Hadolint.Rule.DL3003 qualified
import Hadolint.Rule.DL3004 qualified
import Hadolint.Rule.DL3006 qualified
import Hadolint.Rule.DL3007 qualified
import Hadolint.Rule.DL3008 qualified
import Hadolint.Rule.DL3009 qualified
import Hadolint.Rule.DL3010 qualified
import Hadolint.Rule.DL3011 qualified
import Hadolint.Rule.DL3012 qualified
import Hadolint.Rule.DL3013 qualified
import Hadolint.Rule.DL3014 qualified
import Hadolint.Rule.DL3015 qualified
import Hadolint.Rule.DL3016 qualified
import Hadolint.Rule.DL3018 qualified
import Hadolint.Rule.DL3019 qualified
import Hadolint.Rule.DL3020 qualified
import Hadolint.Rule.DL3021 qualified
import Hadolint.Rule.DL3022 qualified
import Hadolint.Rule.DL3023 qualified
import Hadolint.Rule.DL3024 qualified
import Hadolint.Rule.DL3025 qualified
import Hadolint.Rule.DL3026 qualified
import Hadolint.Rule.DL3027 qualified
import Hadolint.Rule.DL3028 qualified
import Hadolint.Rule.DL3029 qualified
import Hadolint.Rule.DL3030 qualified
import Hadolint.Rule.DL3032 qualified
import Hadolint.Rule.DL3033 qualified
import Hadolint.Rule.DL3034 qualified
import Hadolint.Rule.DL3035 qualified
import Hadolint.Rule.DL3036 qualified
import Hadolint.Rule.DL3037 qualified
import Hadolint.Rule.DL3038 qualified
import Hadolint.Rule.DL3040 qualified
import Hadolint.Rule.DL3041 qualified
import Hadolint.Rule.DL3042 qualified
import Hadolint.Rule.DL3043 qualified
import Hadolint.Rule.DL3044 qualified
import Hadolint.Rule.DL3045 qualified
import Hadolint.Rule.DL3046 qualified
import Hadolint.Rule.DL3047 qualified
import Hadolint.Rule.DL3048 qualified
import Hadolint.Rule.DL3049 qualified
import Hadolint.Rule.DL3050 qualified
import Hadolint.Rule.DL3051 qualified
import Hadolint.Rule.DL3052 qualified
import Hadolint.Rule.DL3053 qualified
import Hadolint.Rule.DL3054 qualified
import Hadolint.Rule.DL3055 qualified
import Hadolint.Rule.DL3056 qualified
import Hadolint.Rule.DL3057 qualified
import Hadolint.Rule.DL3058 qualified
import Hadolint.Rule.DL3059 qualified
import Hadolint.Rule.DL3060 qualified
import Hadolint.Rule.DL3061 qualified
import Hadolint.Rule.DL3062 qualified
import Hadolint.Rule.DL3063 qualified
import Hadolint.Rule.DL3064 qualified
import Hadolint.Rule.DL3065 qualified
import Hadolint.Rule.DL3066 qualified
import Hadolint.Rule.DL3067 qualified
import Hadolint.Rule.DL3068 qualified
import Hadolint.Rule.DL3069 qualified
import Hadolint.Rule.DL3070 qualified
import Hadolint.Rule.DL4000 qualified
import Hadolint.Rule.DL4001 qualified
import Hadolint.Rule.DL4003 qualified
import Hadolint.Rule.DL4004 qualified
import Hadolint.Rule.DL4005 qualified
import Hadolint.Rule.DL4006 qualified
import Hadolint.Rule.Shellcheck qualified
import Hadolint.Shell qualified as Shell
import Hadolint.StageNames qualified
import Hadolint.Variables qualified
import Language.Docker.Syntax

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
      | otherwise =
          not $
            code `Set.member` Set.unions [ignores line, stageIgnores line, globalIgnores]

    ignores :: Int -> Set.Set RuleCode
    ignores line =
      case SMap.lookup line ignored of
        Just set -> set
        _ -> Set.empty

    stageIgnores :: Int -> Set.Set RuleCode
    stageIgnores line = do
      let ls = 0 : [x | x <- SMap.keys stageIgnored, x < line]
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
    <*> premapAccum expandAndParse Hadolint.Variables.initial (failures config)

-- | Like 'Foldl.premap', for a function that keeps a state between the elements.
premapAccum :: (s -> a -> (s, b)) -> s -> Foldl.Fold b r -> Foldl.Fold a r
premapAccum f initial (Foldl.Fold step begin done) =
  Foldl.Fold step' (StrictPair initial begin) (\(StrictPair _ x) -> done x)
  where
    step' (StrictPair s x) a =
      let (s', b) = f s a
       in StrictPair s' (step x b)

data StrictPair a b = StrictPair !a !b

expandAndParse ::
  Hadolint.Variables.Scopes ->
  InstructionPos Text.Text ->
  (Hadolint.Variables.Scopes, InstructionPos Shell.ParsedShell)
expandAndParse scopes pos =
  let (scopes', (vars, expanded)) = Hadolint.Variables.step scopes pos
      parse = case instruction expanded of
        Run (RunArgs (ArgumentsText _) _) -> Shell.parseShellWith vars
        _ -> Shell.parseShell -- it is not run by a shell in this build
      normalized = expanded {instruction = Hadolint.StageNames.ignoreCase (instruction expanded)}
   in (scopes', parse <$> normalized)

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
    <> Hadolint.Rule.DL3070.rule
    <> Hadolint.Rule.DL4000.rule
    <> Hadolint.Rule.DL4001.rule
    <> Hadolint.Rule.DL4003.rule
    <> Hadolint.Rule.DL4004.rule
    <> Hadolint.Rule.DL4005.rule
    <> Hadolint.Rule.DL4006.rule
    <> Hadolint.Rule.Shellcheck.rule
