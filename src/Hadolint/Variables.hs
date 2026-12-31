-- | Partial evaluation of the variables in a Dockerfile.
--
-- The result is what a build without any @--build-arg@ would see. References
-- whose value can't be known from the Dockerfile are left as they are, so rules
-- can still recognise them by their @$@.
module Hadolint.Variables
  ( Value (..),
    Variables,
    Scopes,
    initial,
    step,
    expand,
    beforeColon,
    isNameChar,
  )
where

import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.IntSet qualified as IntSet
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hadolint.Rule (dropQuotes)
import Language.Docker (parseText)
import Language.Docker.Syntax

data Value
  = Known Text
  | -- | Declared with @ARG@, without a default
    Unset
  deriving (Eq, Show)

-- | A variable that is not in the map may still have a value, e.g. from the
-- base image.
type Variables = Map.Map Text Value

-- | The variables at some point in the Dockerfile.
data Scopes = Scopes
  { escapeChar :: Char,
    globals :: Variables,
    current :: Maybe (Maybe Text, Variables),
    finished :: Map.Map Text Variables
  }

initial :: Scopes
initial = Scopes defaultEsc Map.empty Nothing Map.empty

-- | Expands the variables of an instruction as Docker does. It comes with the
-- variables that are visible to it, for the shell in @RUN@.
--
-- @ONBUILD@ is left as it is, because it runs with the variables of another
-- build. So are @ENV@ and @ARG@, which have rules about how they are written.
step :: Scopes -> InstructionPos Text -> (Scopes, (Variables, InstructionPos Text))
step scopes pos =
  let (scopes', vars, instr) = stepInstruction scopes (instruction pos)
   in (scopes', (vars, pos {instruction = instr}))

stepInstruction :: Scopes -> Instruction Text -> (Scopes, Variables, Instruction Text)
stepInstruction scopes@Scopes {..} instr =
  case (instr, current) of
    (Pragma (Escape (EscapeChar c)), _) -> (scopes {escapeChar = c}, globals, instr)
    (From image, _) ->
      let image' = expandImage escapeChar globals image
          done = finish scopes
          parent = Map.lookup (Text.toLower (dropQuotes (imageText image'))) done
          vars = fromMaybe Map.empty parent
          name = Text.toLower . unImageAlias <$> alias image'
       in (scopes {current = Just (name, vars), finished = done}, globals, From image')
    (Arg name def, Nothing) ->
      (scopes {globals = declare (argValue globals) Map.empty name def globals}, globals, instr)
    -- The last ARG or ENV of a name wins. Docker's documentation says that ENV
    -- always does, but BuildKit keeps both in the same environment.
    (Arg name def, Just (stage, vars)) ->
      (scopes {current = Just (stage, declare (argValue vars) globals name def vars)}, vars, instr)
    (Env pairs, Just (stage, vars)) ->
      let new = Map.fromList [(k, Known (envValue vars v)) | (k, v) <- pairs]
       in (scopes {current = Just (stage, Map.union new vars)}, vars, instr)
    (_, Just (_, vars)) -> (scopes, vars, expandInstruction escapeChar vars instr)
    (_, Nothing) -> (scopes, globals, instr)
  where
    -- The parser only keeps the quotes of an ARG.
    argValue vars = dropQuotes . expand escapeChar vars
    envValue vars = Text.stripEnd . expandUnquoted escapeChar vars

finish :: Scopes -> Map.Map Text Variables
finish Scopes {current = Just (Just name, vars), finished} = Map.insert name vars finished
finish Scopes {finished} = finished

-- | Without a default, an @ARG@ takes the value of the global one.
declare :: (Text -> Text) -> Variables -> Text -> Maybe Text -> Variables -> Variables
declare value _ name (Just def) = Map.insert name (Known (value def))
declare _ inherited name Nothing
  | name `Set.member` predefined = Map.delete name
  | Just value@(Known _) <- Map.lookup name inherited = Map.insert name value
  | otherwise = Map.insertWith (\_ old -> old) name Unset

-- | Set by the builder, so there is no default to know.
predefined :: Set.Set Text
predefined =
  Set.fromList $
    [side <> part | side <- ["BUILD", "TARGET"], part <- ["PLATFORM", "OS", "OSVERSION", "ARCH", "VARIANT"]]
      <> concat [[p, Text.toLower p] | p <- ["HTTP_PROXY", "HTTPS_PROXY", "FTP_PROXY", "NO_PROXY", "ALL_PROXY"]]
      <> ["TARGETSTAGE", "SOURCE_DATE_EPOCH"]

expandInstruction :: Char -> Variables -> Instruction Text -> Instruction Text
expandInstruction esc vars instr =
  case instr of
    Add (AddArgs srcs dest) flags -> Add (AddArgs (sources srcs) (target dest)) flags
    Copy (CopyArgs srcs dest) flags -> Copy (CopyArgs (sources srcs) (target dest)) flags
    Run (RunArgs args flags) -> Run (RunArgs args flags {mount = Set.map runMount (mount flags)})
    User user -> User (go user)
    Workdir dir -> Workdir (go dir)
    Volume vol -> Volume (go vol)
    Stopsignal sig -> Stopsignal (go sig)
    Expose (Ports ports) -> Expose (Ports (concatMap (expandPort go) ports))
    Label pairs -> Label [(k, expandUnquoted esc vars v) | (k, v) <- pairs]
    _ -> instr
  where
    -- An empty default asks for a --build-arg, and says nothing about the value.
    go txt =
      let new = expand esc vars txt
       in if Text.null (dropQuotes new) then txt else new
    sources = NonEmpty.map (\(SourcePath p) -> SourcePath (go p))
    target (TargetPath p) = TargetPath (go p)
    runMount (BindMount opts) = BindMount opts {bTarget = target (bTarget opts)}
    runMount (CacheMount opts) = CacheMount opts {cTarget = target (cTarget opts)}
    runMount (TmpfsMount opts) = TmpfsMount opts {tTarget = target (tTarget opts)}
    runMount other = other

-- | A variable can hold several ports.
expandPort :: (Text -> Text) -> PortSpec -> [PortSpec]
expandPort go spec =
  case spec of
    PortSpec (PortStr txt)
      | new <- go txt,
        new /= txt,
        Right [InstructionPos {instruction = Expose (Ports ports)}] <- parseText ("EXPOSE " <> new) ->
          ports
    PortRangeSpec (PortRange start end) -> [PortRangeSpec (PortRange (limit start) (limit end))]
    _ -> [spec]
  where
    limit (PortStr txt)
      | [PortSpec port@(Port _ _)] <- expandPort go (PortSpec (PortStr txt)) = port
    limit port = port

imageText :: BaseImage -> Text
imageText BaseImage {image = Image registry name, tag, digest} =
  foldMap ((<> "/") . unRegistry) registry
    <> name
    <> foldMap ((":" <>) . unTag) tag
    <> foldMap (("@" <>) . unDigest) digest

-- | A variable can hold any part of the reference, so parse the result again.
expandImage :: Char -> Variables -> BaseImage -> BaseImage
expandImage esc vars base
  | new == old = base
  | otherwise =
      case parseText ("FROM " <> dropQuotes new) of
        Right [InstructionPos {instruction = From parsed}] ->
          base {image = image parsed, tag = tag parsed, digest = digest parsed}
        _ -> base
  where
    old = imageText base
    new = expand esc vars old

data Quote = None | Single | Double
  deriving (Eq)

-- | Expands the references with a known value. Single quotes and the escape
-- character prevent it, as in Docker.
expand :: Char -> Variables -> Text -> Text
expand = expandFrom (Just None)

-- | The same for a text from which the parser has already removed the quotes, so
-- that any left are part of the text. It has escaped each @$@ that was in single
-- quotes.
expandUnquoted :: Char -> Variables -> Text -> Text
expandUnquoted = expandFrom Nothing

-- | A text that would grow by more than this is left as it is. Otherwise a few
-- lines like @ARG A=$A$A@ could take all the memory.
maxGrowth :: Int
maxGrowth = 4096

-- | The time to find a pattern grows with the square of the length of the text,
-- so it is only done for texts up to this length.
maxMatched :: Int
maxMatched = 1024

-- | Only looks at as many of the texts as fit.
concatUpTo :: Int -> [Text] -> Maybe Text
concatUpTo limit texts
  | any (> limit) (scanl (+) 0 (map Text.length texts)) = Nothing
  | otherwise = Just (Text.concat texts)

expandFrom :: Maybe Quote -> Char -> Variables -> Text -> Text
expandFrom start esc vars input
  | Map.null vars || not ("$" `Text.isInfixOf` input) = input
  | otherwise = fromMaybe input (concatUpTo (Text.length input + maxGrowth) (go start input))
  where
    go quote txt =
      let (plain, rest) = Text.break (`elem` [esc, '\'', '"', '$']) txt
       in plain : special quote rest

    special quote txt =
      case Text.uncons txt of
        Nothing -> []
        Just (c, rest)
          | c == esc, quote /= Just Single -> Text.take 2 txt : go quote (Text.drop 2 txt)
          | c == '$',
            quote /= Just Single,
            Just (raw, value, after) <- reference (expandFrom start esc vars) esc vars txt ->
              fromMaybe raw value : go quote after
          | otherwise -> Text.singleton c : go (toggle c <$> quote) rest

    toggle '\'' None = Single
    toggle '\'' Single = None
    toggle '"' None = Double
    toggle '"' Double = None
    toggle _ quote = quote

-- | The reference at the start of the text, its value if it is known, and the
-- text after it.
reference :: (Text -> Text) -> Char -> Variables -> Text -> Maybe (Text, Maybe Text, Text)
reference go esc vars txt
  | Just body <- Text.stripPrefix "${" txt = do
      (inner, rest) <- closingBrace esc body
      let (name, modifier) = takeName inner
      if Text.null name
        then Nothing
        else Just ("${" <> inner <> "}", braced name modifier, rest)
  | otherwise =
      let (name, rest) = takeName (Text.drop 1 txt)
       in if Text.null name then Nothing else Just ("$" <> name, plain name, rest)
  where
    plain name =
      case Map.lookup name vars of
        Just (Known v) -> Just v
        _ -> Nothing

    braced name modifier
      | Text.null modifier = plain name
      | Just word <- strip ":-" = conditional (/= "") Just (go' word)
      | Just word <- strip "-" = conditional (const True) Just (go' word)
      | Just word <- strip ":+" = conditional (/= "") (const (Just (go' word))) ""
      | Just word <- strip "+" = conditional (const True) (const (Just (go' word))) ""
      | Just _ <- strip ":?" = plain name
      | Just _ <- strip "?" = plain name
      | Just word <- strip "##" = edit word (\p -> Just . removePrefix IntSet.findMax p)
      | Just word <- strip "#" = edit word (\p -> Just . removePrefix IntSet.findMin p)
      | Just word <- strip "%%" = edit word (\p -> Just . removeSuffix IntSet.findMax p)
      | Just word <- strip "%" = edit word (\p -> Just . removeSuffix IntSet.findMin p)
      | Just word <- strip "//" = replace True word
      | Just word <- strip "/" = replace False word
      | otherwise = Nothing
      where
        strip prefix = Text.stripPrefix prefix modifier
        go' = dropQuotes . go

        conditional isSet whenSet whenNot =
          case Map.lookup name vars of
            Just (Known v)
              | unresolved v -> Nothing -- it may turn out to be empty
              | isSet v -> whenSet v
            Just _ -> Just whenNot
            Nothing -> Nothing

        edit word f = do
          v <- plain name
          globs <- parsePattern (go word)
          if unresolved v || Text.length v > maxMatched then Nothing else f globs v

        -- In Bash, a # or % at the start ties the pattern to that end.
        replace everywhere word
          | Text.take 1 word `elem` ["#", "%"] = Nothing
          | otherwise =
              let (before, after) = Text.breakOn "/" word
               in edit before (replaceMatches everywhere (go' (Text.drop 1 after)))

    unresolved = Text.isInfixOf "$"

-- | The name of a variable. The @$@ in @$@ and the digits in @$1@ are names too.
takeName :: Text -> (Text, Text)
takeName txt =
  case Text.uncons txt of
    Just (c, _)
      | isDigit c -> Text.span isDigit txt
      | c `elem` ['$', '@', '*', '#', '?', '-', '!'] -> Text.splitAt 1 txt
    _ -> Text.span isNameChar txt

-- | Skip colons inside unresolved references, e.g. ${USER:-${UID}}:staff.
-- Keep the rest intact if quotes or escapes make the closing brace ambiguous.
beforeColon :: Text -> Text
beforeColon = Text.concat . go
  where
    go txt
      | ":" `Text.isInfixOf` prefix = [Text.takeWhile (/= ':') prefix]
      | Just body <- Text.stripPrefix "${" ref,
        Just (inner, rest) <- closingBrace defaultEsc body,
        not (Text.any (`elem` [defaultEsc, '`', '\'', '"']) inner) =
          prefix : "${" : inner : "}" : go rest
      | otherwise = [txt]
      where
        (prefix, ref) = Text.breakOn "${" txt

closingBrace :: Char -> Text -> Maybe (Text, Text)
closingBrace esc txt = go (0 :: Int) 0
  where
    go depth n =
      let (skipped, rest) = Text.break (`elem` [esc, '{', '}']) (Text.drop n txt)
          at = n + Text.length skipped
       in case Text.uncons rest of
            Nothing -> Nothing
            Just ('{', _) -> go (depth + 1) (at + 1)
            Just (c, _)
              | c == esc -> go depth (at + 2)
              | depth == 0 -> Just (Text.take at txt, Text.drop (at + 1) txt)
              | otherwise -> go (depth - 1) (at + 1)

isNameChar :: Char -> Bool
isNameChar c = c == '_' || isAsciiLower c || isAsciiUpper c || isDigit c

data Glob
  = Exactly Char
  | AnyChar
  | AnyText

-- | Docker only knows @*@ and @?@. A shell knows more, so other special
-- characters are not supported here.
parsePattern :: Text -> Maybe [Glob]
parsePattern = traverse glob . Text.unpack
  where
    glob '*' = Just AnyText
    glob '?' = Just AnyChar
    glob c
      | c `elem` ['[', '\\', '`', '$', '"', '\''] = Nothing
      | otherwise = Just (Exactly c)

-- | The positions at which a match that begins at the given one can end.
matchEnds :: [Glob] -> Text -> Int -> IntSet.IntSet
matchEnds globs txt = \begin -> foldl' next (IntSet.singleton begin) globs
  where
    size = Text.length txt
    positions = Map.fromListWith IntSet.union (zip (Text.unpack txt) (map IntSet.singleton [0 ..]))
    after = IntSet.mapMonotonic (+ 1)
    next ends glob =
      case glob of
        AnyText
          | IntSet.null ends -> ends
          | otherwise -> IntSet.fromDistinctAscList [IntSet.findMin ends .. size]
        AnyChar -> after (IntSet.delete size ends)
        Exactly c -> after (IntSet.intersection ends (Map.findWithDefault IntSet.empty c positions))

removePrefix :: (IntSet.IntSet -> Int) -> [Glob] -> Text -> Text
removePrefix choose globs txt
  | IntSet.null ends = txt
  | otherwise = Text.drop (choose ends) txt
  where
    ends = matchEnds globs txt 0

removeSuffix :: (IntSet.IntSet -> Int) -> [Glob] -> Text -> Text
removeSuffix choose globs = Text.reverse . removePrefix choose (reverse globs) . Text.reverse

replaceMatches :: Bool -> Text -> [Glob] -> Text -> Maybe Text
replaceMatches everywhere new globs txt = concatUpTo (size + maxGrowth) (go 0)
  where
    size = Text.length txt
    endsFrom = matchEnds globs txt
    go at
      | at >= size = []
      | IntSet.null ends || IntSet.findMax ends == at = Text.take 1 (Text.drop at txt) : go (at + 1)
      | everywhere = new : go (IntSet.findMax ends)
      | otherwise = [new, Text.drop (IntSet.findMax ends) txt]
      where
        ends = endsFrom at
