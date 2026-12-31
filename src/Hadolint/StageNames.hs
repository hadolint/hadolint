module Hadolint.StageNames (ignoreCase) where

import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Language.Docker.Syntax

-- | Docker ignores the case of stage names. This gives the names, and the
-- references that may be to a stage, in lower case, so rules can compare them.
--
-- An image name must be in lower case anyway, so a reference to an image does
-- not change its meaning.
ignoreCase :: Instruction args -> Instruction args
ignoreCase instr =
  case instr of
    From base -> From (lowerBaseImage base)
    Copy args flags@CopyFlags {sourceFlag = CopySource source} ->
      Copy args flags {sourceFlag = CopySource (lowerReference source)}
    Run (RunArgs args flags) ->
      Run (RunArgs args flags {mount = Set.map lowerMount (mount flags)})
    OnBuild inner -> OnBuild (ignoreCase inner)
    _ -> instr

lowerBaseImage :: BaseImage -> BaseImage
lowerBaseImage base@BaseImage {image, tag, digest, alias} =
  base {image = lowerImage image, alias = ImageAlias . Text.toLower . unImageAlias <$> alias}
  where
    lowerImage (Image Nothing name)
      | Nothing <- tag, Nothing <- digest = Image Nothing (lowerReference name)
    lowerImage other = other

lowerMount :: RunMount -> RunMount
lowerMount (BindMount opts) = BindMount opts {bFromImage = lowerReference <$> bFromImage opts}
lowerMount (CacheMount opts) = CacheMount opts {cFromImage = lowerReference <$> cFromImage opts}
lowerMount other = other

-- | The names of variables are case sensitive, so they stay as they are. A
-- reference with a path, a tag or a digest is not to a stage.
lowerReference :: Text -> Text
lowerReference name
  | Text.any (`elem` ['$', '/', ':', '@']) name = name
  | otherwise = Text.toLower name
