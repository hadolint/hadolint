module Hadolint.Shell where

import Control.Monad.Writer (Writer, execWriter, tell)
import Data.Functor.Identity (runIdentity)
import Data.List (find, findIndex, isInfixOf)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, isNothing, listToMaybe, mapMaybe)
import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Hadolint.Variables (Variables, expand, isNameChar)
import ShellCheck.AST
  ( Id (..),
    Token (..),
    pattern TA_Expansion,
    pattern TA_Sequence,
    pattern T_Annotation,
    pattern T_Assignment,
    pattern T_Backticked,
    pattern T_DollarArithmetic,
    pattern T_DollarBraced,
    pattern T_DollarExpansion,
    pattern T_DollarSingleQuoted,
    pattern T_DoubleQuoted,
    pattern T_ForIn,
    pattern T_Glob,
    pattern T_Literal,
    pattern T_NormalWord,
    pattern T_ParamSubSpecialChar,
    pattern T_Pipe,
    pattern T_Pipeline,
    pattern T_Redirecting,
    pattern T_SimpleCommand,
    pattern T_SingleQuoted,
  )
import ShellCheck.AST qualified
import ShellCheck.ASTLib qualified
import ShellCheck.Checker (checkScript)
import ShellCheck.Interface
import ShellCheck.Parser qualified

data CmdPart = CmdPart
  { arg :: Text,
    partId :: Int
  }
  deriving (Eq, Show)

data Command = Command
  { name :: Text.Text,
    arguments :: [CmdPart],
    flags :: [CmdPart]
  }
  deriving (Eq, Show)

data ParsedShell = ParsedShell
  { original :: Text.Text,
    parsed :: ParseResult,
    presentCommands :: [Command]
  }

instance Show ParsedShell where
  show p = show (presentCommands p)

data ShellOpts = ShellOpts
  { shellName :: Text.Text,
    envVars :: Set.Set Text.Text
  }

defaultShellOpts :: ShellOpts
defaultShellOpts = ShellOpts "/bin/sh -c" defaultVars
  where
    defaultVars =
      Set.fromList
        [ "HTTP_PROXY",
          "http_proxy",
          "HTTPS_PROXY",
          "https_proxy",
          "FTP_PROXY",
          "ftp_proxy",
          "NO_PROXY",
          "no_proxy"
        ]

addVars :: [Text.Text] -> ShellOpts -> ShellOpts
addVars vars (ShellOpts n v) = ShellOpts n (v <> Set.fromList vars)

setShell :: Text.Text -> ShellOpts -> ShellOpts
setShell s (ShellOpts _ v) = ShellOpts s v

shellcheck :: ShellOpts -> ParsedShell -> [PositionedComment]
shellcheck (ShellOpts sh env) (ParsedShell txt _ _) =
  if any (`Text.isInfixOf` shell) nonPosixShells || hasUnsupportedShebang txt
    then [] -- Do no run for non-posix shells i.e. powershell, cmd.exe
    else runShellCheck
  where
    -- A heredoc RUN fed to a shell (e.g. `RUN <<EOF bash`) runs its body
    -- under that shell, not under the image SHELL, so check the body with
    -- that shell's dialect. Otherwise `set -o pipefail` in a bash heredoc
    -- is wrongly flagged SC3040 ("In POSIX sh, set option pipefail is
    -- undefined").
    shell = fromMaybe sh (heredocShellName txt)
    runShellCheck = crComments $ runIdentity $ checkScript si spec
    si = mockedSystemInterface [("", "")]
    spec =
      emptyCheckSpec
        { csFilename = "", -- filename can be omitted because we only want the parse results back
          csScript = script,
          csCheckSourced = False,
          csExcludedWarnings = exclusions,
          csShellTypeOverride = Nothing,
          csMinSeverity = StyleC
        }
    script = Text.unpack $ "#!" <> extractShell shell <> "\n" <> printVars <> txt
    exclusions =
      [ 2187, -- exclude the warning about the ash shell not being supported
        1090, -- requires a directive (shell comment) that can't be expressed in a Dockerfile
        1091 -- requires a directive (shell comment) that can't be expressed in a Dockerfile
      ]

    -- The shell may be started by another program, e.g. `conda run -n env
    -- /bin/bash -c`. Then the script is for the first shell in the arguments.
    extractShell s =
      case Text.words s of
        [] -> ""
        command : args
          | isShell command -> command
          | otherwise -> fromMaybe command (find isShell args)
    isShell command = shellBasename command `elem` ["bash", "sh", "dash", "ash", "ksh"]
    -- Docker accepts names that a shell does not, e.g. `ENV ARCH_${TARGETARCH}=x`.
    -- Exporting those would make ShellCheck complain about this generated line.
    printVars = Text.unlines . Set.toList $ Set.map (\v -> "export " <> v <> "=1") shellVars
    shellVars = Set.filter (ShellCheck.ASTLib.isVariableName . Text.unpack) env

nonPosixShells :: [Text.Text]
nonPosixShells = ["pwsh", "powershell", "cmd"]

-- | Shells that a RUN heredoc may be fed to, by the name that may follow
-- the heredoc marker (e.g. @RUN <<EOF bash@). language-docker represents
-- such a RUN as the arguments text @"bash\n<body>"@: the first line names
-- the interpreter the heredoc is fed to, and the rest is the script it
-- runs.
heredocShells :: [Text.Text]
heredocShells = ["bash", "sh", "dash", "ash", "zsh", "ksh"]

-- | If a RUN's arguments text is a heredoc fed to a shell, return that
-- shell's basename and the script body it runs. The first line must be
-- exactly a shell name (optionally as an absolute path); a first line
-- carrying arguments (e.g. @bash -e setup.sh@ as the first line of a plain
-- heredoc body) is a command in the body, not an interpreter line, and is
-- left alone. A heredoc that starts with a shebang (e.g. @#!/bin/bash@ or
-- @#!/usr/bin/env bash@) is run by the shell in the shebang.
heredocShell :: Text.Text -> Maybe (Text.Text, Text.Text)
heredocShell txt =
  case Text.lines txt of
    (first : rest)
      | not (null rest),
        shell `elem` heredocShells ->
          Just (shell, Text.unlines rest)
      where
        shell = fromMaybe (shellBasename (Text.strip first)) (shebangProgram first)
    _ -> Nothing

-- | The program that a shebang line starts, without its path. For @env@, it is
-- the one that @env@ starts: options such as @-S@ and variables are skipped.
shebangProgram :: Text.Text -> Maybe Text.Text
shebangProgram line = do
  command <- Text.stripPrefix "#!" line
  shellBasename <$> find isProgram (Text.words command)
  where
    isProgram word =
      shellBasename word /= "env"
        && not ("-" `Text.isPrefixOf` word)
        && not ("=" `Text.isInfixOf` word)

-- | The shell ShellCheck should check a heredoc body as, given the
-- interpreter the heredoc is fed to. @zsh@ is deliberately excluded:
-- ShellCheck cannot check zsh scripts (it reports SC1071), so a zsh
-- heredoc keeps the image shell instead of erroring on every line.
-- @sh@, @dash@ and @ash@ map to the shells ShellCheck already treats as
-- POSIX sh; @bash@ and @ksh@ keep their own dialect, in which
-- @set -o pipefail@ is defined.
heredocShellName :: Text.Text -> Maybe Text.Text
heredocShellName txt =
  case heredocShell txt of
    Just ("bash", _) -> Just "/bin/bash"
    Just ("ksh", _) -> Just "/bin/ksh"
    Just ("ash", _) -> Just "/bin/ash"
    Just ("sh", _) -> Just "/bin/sh"
    Just ("dash", _) -> Just "/bin/dash"
    _ -> Nothing

-- | Shells in which @set -o pipefail@ is defined, so a heredoc body that
-- enables it before its first pipe makes DL4006's warning unnecessary.
-- This mirrors the shells DL4006 already recognises on SHELL
-- instructions, plus @ksh@, which also supports the option.
pipefailShells :: [Text.Text]
pipefailShells = ["bash", "zsh", "ash", "ksh"]

-- | Whether a RUN fed to a shell as a heredoc enables @pipefail@ in its own
-- body before the first pipe (e.g. @RUN <<EOF bash@ with
-- @set -euxo pipefail@ at the top of the body). Only the shell the heredoc
-- runs under can provide @pipefail@: an @sh@ heredoc, or a heredoc without
-- an interpreter (which runs under the image shell), does not count, so
-- @set -o pipefail@ there still warns.
heredocSetsPipefail :: ParsedShell -> Bool
heredocSetsPipefail (ParsedShell txt _ _) =
  case heredocShell txt of
    Just (shell, body)
      | shell `elem` pipefailShells -> setsPipefailBeforePipe body
    _ -> False

-- | Whether a RUN in the exec form has a pipe in a shell that it starts
-- without @pipefail@, e.g. @RUN ["/bin/bash", "-c", "a | b"]@. Docker does not
-- run the exec form with the image SHELL, so only that shell can provide
-- @pipefail@, with its own option or with @set@ before the first pipe.
-- Without a shell, a @|@ is plain text, e.g. in @RUN ["grep", "-E", "a|b"]@.
-- language-docker joins the arguments, so the script follows the options.
execFormNeedsPipefail :: ParsedShell -> Bool
execFormNeedsPipefail script =
  case startedShell of
    Just shell | hasPipes script -> shell `notElem` pipefailShells || noCommands setsPipefail script
    _ -> False
  where
    startedShell = listToMaybe (presentCommands script) >>= \cmd -> findShell (name cmd : getArgs cmd)
    -- The shell may be started by another program, e.g. @conda run@.
    findShell (word : rest@(option : _))
      | shellBasename word `elem` heredocShells, "-" `Text.isPrefixOf` option = Just (shellBasename word)
      | otherwise = findShell rest
    findShell _ = Nothing
    setsPipefail cmd = hasFlag "o" cmd && or [i < firstPipe | CmdPart "pipefail" i <- arguments cmd]
    firstPipe = minimum [i * 10000 | Id i <- map ShellCheck.AST.getId (findPipes script)]

-- | Whether a script enables @pipefail@ with @set@ before its first
-- pipeline. The @set@ must come first: a @set -o pipefail@ after a pipe
-- cannot protect that pipe.
setsPipefailBeforePipe :: Text.Text -> Bool
setsPipefailBeforePipe body =
  case (setLine, pipeLine) of
    (Just s, Just p) -> s < p
    _ -> False
  where
    ls = Text.lines body
    setLine = findIndex enablesPipefail ls
    pipeLine = findIndex hasPipeline ls

-- | Whether a line is a @set@ command that enables @pipefail@, e.g.
-- @set -o pipefail@ or @set -euxo pipefail@.
enablesPipefail :: Text.Text -> Bool
enablesPipefail line =
  case Text.words (Text.stripStart line) of
    ("set" : args) -> enables args
    _ -> False
  where
    enables [] = False
    enables ("--" : _) = False
    enables (flag : rest)
      -- @-o@ takes its option name as the next argument.
      | flag == "-o" = case rest of
          ("pipefail" : _) -> True
          (_ : rest') -> enables rest'
          [] -> False
      -- A combined short-flag token: if it contains @o@, the option name
      -- is the rest of the token (@-opipefail@) or, when @o@ is the last
      -- letter (@-euxo@), the next argument.
      | Just optName <- oOption flag =
          if Text.null optName
            then case rest of
              ("pipefail" : _) -> True
              (_ : rest') -> enables rest'
              [] -> False
            else optName == "pipefail" || enables rest
      -- Any other @-...@ token is a flag without an attached option name.
      | "-" `Text.isPrefixOf` flag = enables rest
      -- A bare word ends the flags: @set@ from here on only sets
      -- positional parameters, so @pipefail@ cannot follow as an option.
      | otherwise = False
    -- The option name a combined flag token passes to @-o@, if any:
    -- @-euxo@ -> @""@ (the name is the next argument);
    -- @-opipefail@ -> @"pipefail"@.
    oOption f
      | "-" `Text.isPrefixOf` f,
        not ("--" `Text.isPrefixOf` f),
        Text.length f > 2,
        Text.any (== 'o') (Text.drop 1 f) =
          Just (Text.drop 1 (Text.dropWhile (/= 'o') f))
      | otherwise = Nothing

data Quote = None | Single | Double

-- | Whether a line contains a pipeline operator: a @|@ outside quotes that
-- is not part of @||@. A @#@ outside quotes starts a comment, so a @|@
-- after one does not count.
hasPipeline :: Text.Text -> Bool
hasPipeline line = scan None True (Text.unpack line)
  where
    -- quote state and whether the previous character was a word boundary (line start or blank).
    scan :: Quote -> Bool -> String -> Bool
    scan _ _ [] = False
    scan Single _ ('\'' : cs) = scan None False cs
    scan Single _ (_ : cs) = scan Single False cs
    scan Double _ ('\"' : cs) = scan None False cs
    scan Double _ (_ : cs) = scan Double False cs
    scan None _ ('\'' : cs) = scan Single False cs
    scan None _ ('\"' : cs) = scan Double False cs
    scan None True ('#' : _) = False
    scan None _ ('|' : '|' : cs) = scan None False cs
    scan None _ ('|' : _) = True
    scan None _ (c : cs) = scan None (c == ' ' || c == '\t') cs

-- | Returns the last path segment of a shell command name, so that
-- "/usr/bin/bash" and "/bin/bash" both resolve to "bash" just like a bare
-- "bash" would. This lets shell-name matching (e.g. detecting bash/zsh/ash
-- for the "-o pipefail" check) work regardless of which absolute path a
-- shell happens to be installed under.
shellBasename :: Text.Text -> Text.Text
shellBasename = last . Text.splitOn "/"

-- | Whether a script has a shebang for a program that ShellCheck can't check.
hasUnsupportedShebang :: Text.Text -> Bool
hasUnsupportedShebang script =
  "#!" `Text.isPrefixOf` script && isNothing (heredocShellName script)

parseShell :: Text.Text -> ParsedShell
parseShell = parseShellWith Map.empty

-- | The arguments of the commands are given with the known variables expanded.
-- ShellCheck still gets the script as it was written.
parseShellWith :: Variables -> Text.Text -> ParsedShell
parseShellWith vars txt = ParsedShell {original = txt, parsed = parsedResult, presentCommands = commands}
  where
    parsedResult =
      runIdentity $
        ShellCheck.Parser.parseScript
          (mockedSystemInterface [("", "")])
          newParseSpec
            { psFilename = "", -- There is no filename
              psScript = Text.unpack $ "#!/bin/bash\n" <> txt,
              psCheckSourced = False
            }

    commands = mapMaybe extractNames (findCommandsInResult parsedResult)
    shellVars
      | not ("$" `Text.isInfixOf` txt) = Map.empty
      | otherwise = withoutChanged parsedResult vars
    extractNames token =
      case ShellCheck.ASTLib.getCommandName token of
        Just n -> Just $ command (Text.pack n) (extractAllArgs shellVars token)
        -- The name can be in a variable, e.g. @$SUDO apt-get install@
        Nothing
          | T_SimpleCommand _ _ tokens <- token,
            CmdPart n _ : args <- concatMap (expandedParts shellVars) tokens,
            not ("$" `Text.isInfixOf` n) ->
              Just $ command n args
          | otherwise -> Nothing
    command n args = Command n args (getAllFlags args)

findCommandsInResult :: ParseResult -> [Token]
findCommandsInResult = extractTokensWith commandsExtractor
  where
    commandsExtractor = ShellCheck.ASTLib.getCommand

extractTokensWith :: forall a. (Token -> Maybe a) -> ParseResult -> [a]
extractTokensWith extractor ast =
  maybe [] (tokensWithin extractor) (prRoot ast)

tokensWithin :: forall a. (Token -> Maybe a) -> Token -> [a]
tokensWithin extractor = execWriter . ShellCheck.AST.doAnalysis extract
  where
    extract :: Token -> Writer [a] ()
    extract token =
      case extractor token of
        Nothing -> return ()
        Just t -> tell [t]

findPipes :: ParsedShell -> [Token]
findPipes (ParsedShell _ ast _) = extractTokensWith pipesExtractor ast
  where
    pipesExtractor pipe@T_Pipe {} = Just pipe
    pipesExtractor _ = Nothing

hasPipes :: ParsedShell -> Bool
hasPipes = not . null . findPipes

allCommands :: (Command -> Bool) -> ParsedShell -> Bool
allCommands check script = all check (presentCommands script)

noCommands :: (Command -> Bool) -> ParsedShell -> Bool
noCommands check = allCommands (not . check)

anyCommands :: (Command -> Bool) -> ParsedShell -> Bool
anyCommands check script = any check (presentCommands script)

findCommandIndex :: (Command -> Bool) -> ParsedShell -> Maybe Int
findCommandIndex check script = findIndex check (presentCommands script)

findCommandNames :: ParsedShell -> [Text]
findCommandNames script = map name (presentCommands script)

cmdHasArgs :: Text.Text -> [Text.Text] -> Command -> Bool
cmdHasArgs expectedName = cmdsHaveArgs [expectedName]

cmdsHaveArgs :: [Text.Text] -> [Text.Text] -> Command -> Bool
cmdsHaveArgs expectedNames expectedArgs (Command n args _)
  | n `notElem` expectedNames = False
  | otherwise = not $ null [arg | CmdPart arg _ <- args, arg `elem` expectedArgs]

cmdHasAllArgs :: Text.Text -> [Text.Text] -> Command -> Bool
cmdHasAllArgs expectedName = cmdsHaveAllArgs [expectedName]

cmdsHaveAllArgs :: [Text.Text] -> [Text.Text] -> Command -> Bool
cmdsHaveAllArgs expectedNames expectedArgs (Command n args _)
  | n `notElem` expectedNames = False
  | otherwise = all (`elem` [arg | CmdPart arg _ <- args]) expectedArgs

-- | Whether the command is an @rm@ that recursively removes one of the given
-- paths, however the flags are written (@-rf@, @-fr@, @-r -f@, @--recursive@).
isRecursiveRemoval :: [Text.Text] -> Command -> Bool
isRecursiveRemoval paths cmd@(Command n _ _) =
  n == "rm"
    && hasAnyFlag ["r", "R", "recursive"] cmd
    && any (`elem` paths) (getArgsNoFlags cmd)

cmdHasPrefixArg :: Text.Text -> Text.Text -> Command -> Bool
cmdHasPrefixArg expectedName expectedArg (Command n args _)
  | expectedName /= n = False
  | otherwise = not $ null [arg | CmdPart arg _ <- args, expectedArg `Text.isPrefixOf` arg]

extractAllArgs :: Variables -> Token -> [CmdPart]
extractAllArgs vars (T_SimpleCommand _ _ (_ : allArgs)) = concatMap (expandedParts vars) allArgs
extractAllArgs _ _ = []

-- | One token can become several arguments, which need ids in their order.
expandedParts :: Variables -> Token -> [CmdPart]
expandedParts vars token = zipWith CmdPart (expandedWords vars token) [i * 10000 ..]
  where
    Id i = ShellCheck.AST.getId token

-- | The arguments that a word becomes. As in the shell, the value of a variable
-- is split at blanks unless the variable is quoted.
expandedWords :: Variables -> Token -> [Text]
expandedWords vars token
  | Map.null vars = [asWritten]
  | T_NormalWord _ parts <- token,
    pieces <- concatMap (piece False) parts,
    or [True | (_, True, _) <- pieces] =
      join [(split, txt) | (split, _, txt) <- pieces]
  | otherwise = [asWritten]
  where
    asWritten = Text.concat . fmap Text.pack $ simplify token

    -- whether to split it, whether it was expanded, and the text
    piece quoted part =
      case part of
        T_DoubleQuoted _ inner -> (False, False, "") : concatMap (piece True) inner
        T_DollarBraced {}
          | null (tokensWithin isLiteral part),
            new /= written ->
              [(not quoted && (new == value || null (tokensWithin isDoubleQuoted part)), True, new)]
          | otherwise -> [(False, False, written)]
        _ -> [(False, False, written)]
      where
        -- Its text has lost the quotes, so it can't tell that a $ is literal.
        isLiteral (T_SingleQuoted _ _) = Just ()
        isLiteral (T_DollarSingleQuoted _ _) = Just ()
        isLiteral (T_Literal _ txt) | '$' `elem` txt = Just ()
        isLiteral _ = Nothing
        isDoubleQuoted token'@(T_DoubleQuoted _ _) = Just token'
        isDoubleQuoted _ = Nothing
        written = Text.pack (concat (simplify part))
        new = expand '\\' vars written
        -- If the result is not the value of the variable, it comes from the
        -- text after it, which has its own quotes.
        value = expand '\\' vars ("${" <> Text.takeWhile isNameChar (Text.drop 2 written) <> "}")

    join pieces = map Text.concat (finish (foldl' add ([], Nothing) pieces))
    finish (done, current) = reverse (maybe done ((: done) . reverse) current)
    add (done, current) (False, txt) = (done, Just (txt : concat current))
    add acc (True, txt) = foldl' add' acc (Text.groupBy (\a b -> isBlank a == isBlank b) txt)
    add' (done, current) txt
      | Text.all isBlank txt = (maybe done ((: done) . reverse) current, Nothing)
      | otherwise = (done, Just (txt : concat current))
    isBlank c = c `elem` [' ', '\t', '\n']

-- | The variables that the script itself does not change.
withoutChanged :: ParseResult -> Variables -> Variables
withoutChanged script vars
  | any (`elem` map fst commands) ["eval", "source", "."] = Map.empty
  | otherwise = Map.withoutKeys vars (Set.fromList (assigned <> readNames))
  where
    assigned = map Text.pack (extractTokensWith assignment script)
    assignment (T_Assignment _ _ name _ _) = Just name
    assignment (T_ForIn _ name _ _) = Just name
    assignment token@T_DollarBraced {}
      -- \${name:=word} and ${name=word}
      | (name, modifier) <- span isNameChar (drop 2 (concat (simplify token))),
        take 1 modifier == "=" || take 2 modifier == ":=" =
          Just name
    assignment _ = Nothing
    readNames = concat [args | (name, args) <- commands, name `elem` ["read", "mapfile", "readarray", "getopts", "unset", "printf"]]
    commands =
      [ (name, map arg (extractAllArgs Map.empty token))
      | token <- findCommandsInResult script,
        Just name <- [ShellCheck.ASTLib.getCommandName token]
      ]

-- Modified version of ShellCheck.ASTLib.oversimplify
-- This version keeps variable names
simplify :: Token -> [String]
simplify token =
  case token of
    (T_NormalWord _ l) -> [concat (concatMap simplify l)]
    (T_DoubleQuoted _ l) -> [concat (concatMap simplify l)]
    (T_SingleQuoted _ s) -> [s]
    (T_DollarBraced _ _ t) -> ["${" ++ concat (simplify t) ++ "}"]
    (T_DollarArithmetic _ _) -> ["${VAR}"]
    (T_DollarExpansion _ t) -> ["${" ++ concat (concatMap simplify t) ++ "}"]
    (T_Backticked _ _) -> ["${VAR}"]
    (T_Glob _ s) -> [s]
    (T_Pipeline _ _ [x]) -> simplify x
    (T_Literal _ x) -> [x]
    (T_ParamSubSpecialChar _ x) -> [x]
    (T_SimpleCommand _ _ wds) -> concatMap simplify wds
    (T_Redirecting _ _ foo) -> simplify foo
    (T_DollarSingleQuoted _ s) -> [s]
    (T_Annotation _ _ s) -> simplify s
    (TA_Sequence _ [TA_Expansion _ v]) -> concatMap simplify v
    _ -> []

getArgs :: Command -> [Text.Text]
getArgs cmd = map arg (arguments cmd)

getAllFlags :: [CmdPart] -> [CmdPart]
getAllFlags = concatMap flag
  where
    flag (CmdPart arg pId)
      | arg == "--" || arg == "-" = []
      | "--" `Text.isPrefixOf` arg = [CmdPart (Text.drop 2 . Text.takeWhile (/= '=') $ arg) pId]
      | "-" `Text.isPrefixOf` arg = map (`CmdPart` pId) (Text.chunksOf 1 (Text.tail arg))
      | otherwise = []

getArgsNoFlags :: Command -> [Text.Text]
getArgsNoFlags args = map arg $ filter (notAFlagId . partId) (arguments args)
  where
    notAFlagId pId = pId `notElem` map partId (flags args)

hasFlag :: Text.Text -> Command -> Bool
hasFlag flag cmd = countFlag flag cmd > 0

countFlag :: Text.Text -> Command -> Int
countFlag flag Command {flags} = length [f | CmdPart f _ <- flags, f == flag]

hasAnyFlag :: [Text.Text] -> Command -> Bool
hasAnyFlag fs Command {flags} = not $ null [f | CmdPart f _ <- flags, f `elem` fs]

hasArg :: Text.Text -> Command -> Bool
hasArg arg Command {arguments} = not $ null [a | CmdPart a _ <- arguments, a == arg]

dropFlagArg :: [Text.Text] -> Command -> Command
dropFlagArg flagsToDrop Command {name, arguments, flags} = Command name filteredArgs flags
  where
    idsToDrop =
      Set.fromList
        [getValueId fId arguments | CmdPart f fId <- flags, f `elem` flagsToDrop, not (hasInlineValue fId)]
    hasInlineValue fId = or [isInline a | CmdPart a aId <- arguments, aId == fId]
    isInline a = "=" `Text.isInfixOf` a || (not ("--" `Text.isPrefixOf` a) && isAttached a)
    -- Short flags can be joined, and the first one that takes a value ends them:
    -- the value of `-yt` is the next argument, the value of `-ytfoo` is `foo`.
    isAttached a = Text.length (Text.dropWhile isOtherFlag (Text.drop 1 a)) > 1
    isOtherFlag c = Text.singleton c `notElem` flagsToDrop
    filteredArgs = [arg | arg@(CmdPart _ aId) <- arguments, not (aId `Set.member` idsToDrop)]

-- | given a flag and a command, return list of arguments for that particular
-- flag. E.g., if the command is `useradd -u 12345 luser` and this function is
-- called for the flag `u`, it returns ["12345"].
getFlagArg :: Text.Text -> Command -> [Text.Text]
getFlagArg flag Command {arguments, flags} = extractArgs
  where
    idsToGet = Set.fromList [getValueId fId arguments | CmdPart f fId <- flags, f == flag]
    extractArgs = [arg | (CmdPart arg aId) <- arguments, aId `Set.member` idsToGet]

getValueId :: Int -> [CmdPart] -> Int
getValueId fId flags = foldl min (maxBound :: Int) $ filter (> fId) $ map partId flags

-- | Check if a command contains a program call in the Run instruction
usingProgram :: Text.Text -> ParsedShell -> Bool
usingProgram prog args = not $ null [cmd | cmd <- findCommandNames args, cmd == prog]

isPipInstall :: Command -> Bool
isPipInstall cmd@(Command name _ _) = isStdPipInstall || isPythonPipInstall
  where
    isStdPipInstall =
      "pip" `Text.isPrefixOf` name
        && not ("pipenv" `Text.isPrefixOf` name)
        && ["install"] `isInfixOf` getArgs cmd
    isPythonPipInstall =
      "python" `Text.isPrefixOf` name
        && ["-m", "pip", "install"] `isInfixOf` getArgs cmd
