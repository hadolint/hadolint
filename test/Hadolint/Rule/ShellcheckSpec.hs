module Hadolint.Rule.ShellcheckSpec (spec) where

import Data.Default
import Data.Foldable (forM_)
import Data.Text as Text
import Hadolint.Rule (RuleCode)
import Helpers
import Test.Hspec

spec :: SpecWith ()
spec = do
  let ?config = def

  describe "Shellcheck" $ do
    it "runs shellcheck on RUN instructions" $ do
      assertChecks "RUN echo $MISSING_QUOTES" failsShellcheck
      assertOnBuildChecks "RUN echo $MISSING_QUOTES" failsShellcheck

    it "reports every distinct finding of a RUN instruction once" $
      let dockerFile = "RUN echo $FOO; echo $BAR; cd /x; echo `date`"
          reportsAll checks =
            mapM_
              (\code -> failsWith 1 code checks)
              (["SC2086", "SC2164", "SC2006", "SC2046"] :: [RuleCode])
       in do
            assertChecks dockerFile reportsAll
            assertOnBuildChecks dockerFile reportsAll

    it "not warns on valid scripts" $ do
      assertChecks "RUN echo foo" passesShellcheck
      assertOnBuildChecks "RUN echo foo" passesShellcheck

    it "no warnings on exec notations" $ do
      assertChecks "RUN [\"foobar\", \"$f\"]" passesShellcheck
      assertOnBuildChecks "RUN [\"foobar\", \"$f\"]" passesShellcheck

    it "Does not complain on default env vars" $
      let dockerFile =
            Text.unlines
              [ "RUN echo \"$HTTP_PROXY\"",
                "RUN echo \"$http_proxy\"",
                "RUN echo \"$HTTPS_PROXY\"",
                "RUN echo \"$https_proxy\"",
                "RUN echo \"$FTP_PROXY\"",
                "RUN echo \"$ftp_proxy\"",
                "RUN echo \"$NO_PROXY\"",
                "RUN echo \"$no_proxy\""
              ]
       in do
            assertChecks dockerFile passesShellcheck
            assertOnBuildChecks dockerFile passesShellcheck

    it "Complain on missing env vars" $
      let dockerFile =
            Text.unlines
              [ "RUN echo \"$RTTP_PROXY\""
              ]
       in do
            assertChecks dockerFile failsShellcheck
            assertOnBuildChecks dockerFile failsShellcheck

    it "Is aware of ARGS and ENV" $
      let dockerFile =
            Text.unlines
              [ "ARG foo=bar",
                "ARG another_foo",
                "ENV bar=10 baz=20",
                "RUN echo \"$foo\"",
                "RUN echo \"$another_foo\"",
                "RUN echo \"$bar\"",
                "RUN echo \"$baz\""
              ]
       in do
            assertChecks dockerFile passesShellcheck
            assertOnBuildChecks dockerFile failsShellcheck

    it "Complains on an unquoted ARG without a default" $ do
      ruleCatches "SC2086" "FROM debian\nARG foo\nRUN echo $foo"
      ruleCatches "SC2086" "FROM debian AS base\nARG foo\nFROM base\nRUN echo $foo"

    it "Does not complain on a quoted ARG without a default" $
      assertChecks "FROM debian\nARG foo\nRUN echo \"$foo\"" passesShellcheck

    it "Does not complain on an unquoted variable with a value" $ do
      assertChecks "FROM debian\nARG foo=bar\nRUN echo $foo" passesShellcheck
      assertChecks "FROM debian\nENV foo=bar\nARG foo\nRUN echo $foo" passesShellcheck
      assertChecks "FROM debian\nARG foo\nENV foo=bar\nRUN echo $foo" passesShellcheck
      assertChecks "FROM debian\nARG foo\nRUN foo=bar && echo $foo" passesShellcheck

    it "Does not complain on an unquoted ARG with a global default" $
      assertChecks "ARG foo=bar\nFROM debian\nARG foo\nRUN echo $foo" passesShellcheck

    it "Does not complain on an unquoted ARG that the builder sets" $
      assertChecks "FROM debian\nARG TARGETARCH\nRUN echo $TARGETARCH" passesShellcheck

    it "Does not complain on ENV names containing a variable" $
      let dockerFile =
            Text.unlines
              [ "ARG TARGETARCH",
                "ENV ARCH_${TARGETARCH}=\"aarch64\" foo=bar",
                "RUN echo \"$foo\""
              ]
       in assertChecks dockerFile passesShellcheck

    it "Still checks RUN after an ENV name that is not a shell identifier" $
      let dockerFile =
            Text.unlines
              [ "ENV ProgramFiles(x86)=/opt",
                "RUN echo $MISSING_QUOTES"
              ]
       in ruleCatches "SC2086" dockerFile

    it "Resets env vars after a FROM" $
      let dockerFile =
            Text.unlines
              [ "ARG foo=bar",
                "ARG another_foo",
                "ENV bar=10 baz=20",
                "FROM debian",
                "RUN echo \"$foo\""
              ]
       in do
            assertChecks dockerFile failsShellcheck
            assertOnBuildChecks dockerFile failsShellcheck

    it "Defaults the shell to sh" $
      let dockerFile =
            Text.unlines
              [ "RUN echo $RANDOM"
              ]
       in do
            assertChecks dockerFile failsShellcheck
            assertOnBuildChecks dockerFile failsShellcheck

    it "Can change the shell check to bash" $
      let dockerFile =
            Text.unlines
              [ "SHELL [\"/bin/bash\", \"-eo\", \"pipefail\", \"-c\"]",
                "RUN echo $RANDOM"
              ]
       in do
            assertChecks dockerFile passesShellcheck
            -- This is debatable, as it should actually pass, but detecting it correctly
            -- is quite difficult
            assertOnBuildChecks dockerFile failsShellcheck
    it "ARG after SHELL does not reset the shell" $
      let dockerFile =
            Text.unlines
              [ "SHELL [\"/bin/bash\", \"-c\"]",
                "ARG FOO=bar",
                "RUN arr=(a b c) && echo \"${arr[1]}\""
              ]
       in assertChecks dockerFile passesShellcheck

    it "ENV after SHELL does not reset the shell" $
      let dockerFile =
            Text.unlines
              [ "SHELL [\"/bin/bash\", \"-euo\", \"pipefail\", \"-c\"]",
                "ENV FOO=bar",
                "RUN if [[ -n \"$FOO\" ]]; then echo \"$FOO\"; fi",
                "RUN set -o pipefail && echo foo | cat"
              ]
       in assertChecks dockerFile passesShellcheck

    it "ARG and ENV after a shell pragma do not reset the shell" $
      let dockerFile =
            Text.unlines
              [ "# hadolint shell=/bin/bash",
                "ARG FOO=bar",
                "ENV BAR=baz",
                "RUN echo $RANDOM"
              ]
       in assertChecks dockerFile passesShellcheck

    it "Resets the SHELL to sh after a FROM" $
      let dockerFile =
            Text.unlines
              [ "SHELL [\"/bin/bash\", \"-eo\", \"pipefail\", \"-c\"]",
                "FROM debian",
                "RUN echo $RANDOM"
              ]
       in do
            assertChecks dockerFile failsShellcheck
            assertOnBuildChecks dockerFile failsShellcheck

    it "Does not complain on ash shell" $
      let dockerFile =
            Text.unlines
              [ "SHELL [\"/bin/ash\", \"-o\", \"pipefail\", \"-c\"]",
                "RUN echo hello"
              ]
       in do
            assertChecks dockerFile passesShellcheck
            assertOnBuildChecks dockerFile passesShellcheck

    it "Does not complain on non-posix shells: pwsh" $
      let dockerFile =
            Text.unlines
              [ "SHELL [\"pwsh\", \"-c\"]",
                "RUN Get-Variable PSVersionTable | Select-Object -ExpandProperty Value"
              ]
       in do
            assertChecks dockerFile passesShellcheck
            assertOnBuildChecks dockerFile passesShellcheck
    it "Does not complain on non-posix shells: cmd.exe" $
      let dockerFile =
            Text.unlines
              [ "SHELL [\"cmd.exe\", \"/c\"]",
                "RUN Get-Variable PSVersionTable | Select-Object -ExpandProperty Value"
              ]
       in do
            assertChecks dockerFile passesShellcheck
            assertOnBuildChecks dockerFile passesShellcheck

    it "Does not complain on non-posix shells, powershell - absolute path" $
      let dockerFile =
            Text.unlines
              [ "SHELL [\"C:\\\\Windows\\\\System32\\\\WindowsPowerShell\\\\\
                \v1.0\\\\powershell.exe\", \"-noprofile\", \"-noninteractive\"\
                \, \"-command\"]",
                "RUN Get-Variable PSVersionTable | Select-Object \
                \-ExpandProperty Value"
              ]
       in do
            assertChecks dockerFile passesShellcheck
            assertOnBuildChecks dockerFile passesShellcheck

    it "Finds the shell that another program starts" $ do
      let conda sh = "SHELL [\"/opt/conda/condabin/conda\", \"run\", \"-n\", \"tuna\", \"" <> sh <> "\", \"-c\"]"
          dockerFile sh = Text.unlines ["FROM continuumio/miniconda3:4.12.0", conda sh, "RUN [[ -n \"$HOME\" ]] && echo yes"]
      assertChecks (dockerFile "/bin/bash") passesShellcheck
      assertChecks (dockerFile "/bin/sh") $ failsWith 1 "SC3010"
      assertChecks (dockerFile "/bin/sh") $ failsWith 0 "SC1008"

    it "Respects shell pragma" $
      let dockerFile =
            Text.unlines
              [ "FROM mcr.microsoft.com/foo/bar/windows:10",
                "# hadolint shell = powershell.exe",
                "RUN Get-Variable PSVersionTable | Select-Object \
                \-ExpandProperty Value"
              ]
       in do
            assertChecks dockerFile passesShellcheck
            assertOnBuildChecks dockerFile passesShellcheck
    it "Respects global shell pragma" $
      let dockerFile =
            Text.unlines
              [ "# hadolint shell=powershell.exe",
                "FROM mcr.microsoft.com/foo/bar/windows:10",
                "RUN Get-Variable PSVersionTable | Select-Object \
                \-ExpandProperty Value",
                "FROM mcr.microsoft.com/foo/bar/windows:10",
                "RUN Get-Variable PSVersionTable | Select-Object \
                \-ExpandProperty Value"
              ]
       in do
            assertChecks dockerFile passesShellcheck
            assertOnBuildChecks dockerFile passesShellcheck

    it "SHELL instructions are propagated in multi-stage builds 1" $
      let dockerfile =
            Text.unlines
              [ "FROM ubuntu:24.04 AS base",
                "SHELL [\"/bin/bash\", \"-e\", \"-o\", \"pipefail\", \"-c\"]",
                "",
                "FROM base",
                "RUN source /etc/os-release"
              ]
       in do
            assertChecks dockerfile passesShellcheck

    it "SHELL instructions are propagated only propagated if referencing earlier stage" $
      let dockerfile =
            Text.unlines
              [ "FROM ubuntu:24.04 AS base",
                "SHELL [\"/bin/bash\", \"-e\", \"-o\", \"pipefail\", \"-c\"]",
                "",
                "FROM ubuntu:24.04",
                "RUN source /etc/os-release"
              ]
       in do
            assertChecks dockerfile failsShellcheck

    it "SHELL instructions are propagated in multi-stage builds 2" $
      let dockerfile =
            Text.unlines
              [ "FROM something AS nothing",
                "FROM ubuntu:24.04 AS base",
                "SHELL [\"/bin/bash\", \"-e\", \"-o\", \"pipefail\", \"-c\"]",
                "FROM nothing",
                "FROM base",
                "RUN source /etc/os-release"
              ]
       in do
            assertChecks dockerfile passesShellcheck

    it "SHELL instructions are propagated in multi-stage builds 3" $
      let dockerfile =
            Text.unlines
              [ "FROM ubuntu:24.04 AS base",
                "SHELL [\"/bin/bash\", \"-e\", \"-o\", \"pipefail\", \"-c\"]",
                "FROM base AS next",
                "RUN foobar && barfoo | tee logfile",
                "FROM next",
                "RUN source /etc/os-release"
              ]
       in do
            assertChecks dockerfile passesShellcheck

    -- Regression tests for #1137: a RUN heredoc fed to a shell
    -- (`RUN <<EOF bash`) runs its body under that shell, so ShellCheck
    -- must check the body with that shell's dialect.
    it "Checks a bash heredoc body as bash" $
      let dockerFile =
            Text.unlines
              [ "FROM scratch",
                "RUN <<EOF bash",
                "    set -euxo pipefail",
                "    [[ -n \"$HOME\" ]] && echo 123 | cat",
                "EOF"
              ]
       in do
            assertChecks dockerFile passesShellcheck
            assertChecks dockerFile (failsWith 0 "SC3040")
            assertChecks dockerFile (failsWith 0 "SC3010")
    it "Still checks an sh heredoc body as sh" $
      let dockerFile =
            Text.unlines
              [ "FROM scratch",
                "RUN <<EOF sh",
                "    [[ -n \"$HOME\" ]] && echo 123 | cat",
                "EOF"
              ]
       in assertChecks dockerFile (failsWithSome "SC3010")
    -- A heredoc is run by the shell in its shebang (#806).
    it "Checks a heredoc with a bash shebang as bash" $
      let dockerFile =
            Text.unlines
              [ "FROM scratch",
                "RUN <<EOF",
                "#!/bin/bash",
                "[[ -n \"$HOME\" ]] && echo 123 | cat",
                "EOF"
              ]
       in assertChecks dockerFile passesShellcheck
    it "Checks a heredoc with an env bash shebang as bash" $
      let dockerFile =
            Text.unlines
              [ "FROM scratch",
                "RUN <<EOF",
                "#!/usr/bin/env bash",
                "[[ -n \"$HOME\" ]] && echo 123 | cat",
                "EOF"
              ]
       in assertChecks dockerFile passesShellcheck
    it "Checks a heredoc with an sh shebang as sh" $
      let dockerFile =
            Text.unlines
              [ "FROM scratch",
                "SHELL [\"/bin/bash\", \"-c\"]",
                "RUN <<EOF",
                "#!/bin/sh",
                "[[ -n \"$HOME\" ]] && echo 123 | cat",
                "EOF"
              ]
       in assertChecks dockerFile (failsWithSome "SC3010")
    it "Checks a heredoc with any spelling of a shell in the shebang" $
      let dockerFile shebang =
            Text.unlines ["FROM scratch", "RUN <<EOF", shebang, "echo $HOME", "EOF"]
       in forM_
            ( [ "#!/bin/bash -e",
                "#! /bin/bash",
                "#!/usr/bin/bash",
                "#!/bin/dash",
                "#!/usr/bin/env -S bash -e"
              ] ::
                [Text]
            )
            (\shebang -> assertChecks (dockerFile shebang) (failsWithSome "SC2086"))
    it "Doesn't check a heredoc with a shebang for another program" $
      let dockerFile shebang =
            Text.unlines ["FROM scratch", "RUN <<EOF", shebang, "echo $HOME", "EOF"]
       in forM_
            (["#!/usr/bin/env python3", "#!/bin/zsh"] :: [Text])
            (\shebang -> assertChecks (dockerFile shebang) passesShellcheck)
    it "Still checks a heredoc without an interpreter as sh" $
      let dockerFile =
            Text.unlines
              [ "FROM scratch",
                "RUN <<EOF",
                "    [[ -n \"$HOME\" ]] && echo 123 | cat",
                "EOF"
              ]
       in assertChecks dockerFile (failsWithSome "SC3010")
