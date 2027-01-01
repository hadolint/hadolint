module Hadolint.Rule.DL4006Spec (spec) where

import Data.Default
import Data.Text as Text
import Helpers
import Test.Hspec

spec :: SpecWith ()
spec = do
  let ?config = def

  describe "DL4006 - Set the `SHELL` option `-o pipefail` before RUN with a pipe in it" $ do
    it "warn on missing pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN wget -O - https://some.site | wc -l > /number"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "don't warn on commands with no pipes" $
      let dockerFile =
            [ "FROM scratch as build",
              "RUN wget -O - https://some.site && wc -l file > /number"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on commands with pipes and the pipefail option" $
      let dockerFile =
            [ "FROM scratch as build",
              "SHELL [\"/bin/bash\", \"-eo\", \"pipefail\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on commands with pipes and the pipefail option 2" $
      let dockerFile =
            [ "FROM scratch as build",
              "SHELL [\"/bin/bash\", \"-e\", \"-o\", \"pipefail\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on commands with pipes and the pipefail option 3" $
      let dockerFile =
            [ "FROM scratch as build",
              "SHELL [\"/bin/bash\", \"-o\", \"errexit\", \"-o\", \"pipefail\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on commands with pipes and the pipefail zsh" $
      let dockerFile =
            [ "FROM scratch as build",
              "SHELL [\"/bin/zsh\", \"-o\", \"pipefail\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    -- Regression test for #977: bash (and zsh/ash) should be recognized by
    -- their basename, regardless of the absolute path they're found under
    -- (e.g. systems where /bin is a symlink to /usr/bin).
    it "don't warn when bash is invoked via a non-standard absolute path" $
      let dockerFile =
            [ "FROM scratch as build",
              "SHELL [\"/usr/bin/bash\", \"-o\", \"pipefail\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn when zsh is invoked via a non-standard absolute path" $
      let dockerFile =
            [ "FROM scratch as build",
              "SHELL [\"/usr/local/bin/zsh\", \"-o\", \"pipefail\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on powershell" $
      let dockerFile =
            [ "FROM scratch as build",
              "SHELL [\"pwsh\", \"-c\"]",
              "RUN Get-Variable PSVersionTable | Select-Object -ExpandProperty Value"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "warns when using plain sh" $
      let dockerFile =
            [ "FROM scratch as build",
              "SHELL [\"/bin/sh\", \"-o\", \"pipefail\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn on missing pipefail in the next image" $
      let dockerFile =
            [ "FROM scratch as build",
              "SHELL [\"/bin/bash\", \"-o\", \"pipefail\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number",
              "FROM scratch as build2",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "don't warn when the parent stage sets pipefail" $
      let dockerFile =
            [ "FROM scratch AS base",
              "SHELL [\"/bin/bash\", \"-o\", \"pipefail\", \"-c\"]",
              "FROM base AS intermediate",
              "FROM intermediate",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "warn when the child stage resets the parent SHELL" $
      let dockerFile =
            [ "FROM scratch AS base",
              "SHELL [\"/bin/bash\", \"-o\", \"pipefail\", \"-c\"]",
              "FROM base",
              "SHELL [\"/bin/sh\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn when the stage name matches an image from a registry" $
      let dockerFile =
            [ "FROM scratch AS base",
              "SHELL [\"/bin/bash\", \"-o\", \"pipefail\", \"-c\"]",
              "FROM registry.example.com/base",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn on missing pipefail if next SHELL is not using it" $
      let dockerFile =
            [ "FROM scratch as build",
              "SHELL [\"/bin/bash\", \"-o\", \"pipefail\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number",
              "SHELL [\"/bin/sh\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "ignore non posix shells: pwsh" $
      let dockerFile =
            [ "FROM mcr.microsoft.com/powershell:ubuntu-16.04",
              "SHELL [ \"pwsh\", \"-c\" ]",
              "RUN Get-Variable PSVersionTable | Select-Object -ExpandProperty Value"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "ignore non posix shells: powershell" $
      let dockerFile =
            [ "FROM mcr.microsoft.com/powershell:ubuntu-16.04",
              "SHELL [ \"powershell.exe\" ]",
              "RUN Get-Variable PSVersionTable | Select-Object -ExpandProperty Value"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "ignore non posix shells: cmd.exe" $
      let dockerFile =
            [ "FROM mcr.microsoft.com/powershell:ubuntu-16.04",
              "SHELL [ \"cmd.exe\", \"/c\" ]",
              "RUN Get-Variable PSVersionTable | Select-Object -ExpandProperty Value"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn when the shell pragma names a non posix shell" $
      let dockerFile =
            [ "FROM mcr.microsoft.com/windows/servercore:ltsc2022",
              "# hadolint shell=powershell",
              "RUN Get-Variable PSVersionTable | Select-Object -ExpandProperty Value"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn in any stage when the shell pragma is before the first FROM" $
      let dockerFile =
            [ "# escape=`",
              "# hadolint shell=powershell",
              "FROM mcr.microsoft.com/windows/servercore:ltsc2022",
              "RUN Get-Variable PSVersionTable | Select-Object -ExpandProperty Value",
              "FROM mcr.microsoft.com/windows/servercore:ltsc2025",
              "RUN `",
              "    echo 'hi' | echo"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn when the parent stage has a non posix shell pragma" $
      let dockerFile =
            [ "FROM mcr.microsoft.com/windows/servercore:ltsc2022 AS base",
              "# hadolint shell=powershell",
              "FROM base",
              "RUN Get-Variable PSVersionTable | Select-Object -ExpandProperty Value"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn when a posix shell pragma follows a SHELL with pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "SHELL [\"/bin/bash\", \"-o\", \"pipefail\", \"-c\"]",
              "# hadolint shell=bash",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "warn when the shell pragma names a posix shell" $
      let dockerFile =
            [ "FROM scratch",
              "# hadolint shell=bash",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn when a stage overrides the non posix shell pragma" $
      let dockerFile =
            [ "# hadolint shell=powershell",
              "FROM scratch",
              "# hadolint shell=bash",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn when SHELL overrides the non posix shell pragma" $
      let dockerFile =
            [ "# hadolint shell=powershell",
              "FROM scratch",
              "SHELL [\"/bin/sh\", \"-c\"]",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn in the next image when the shell pragma is in another stage" $
      let dockerFile =
            [ "FROM mcr.microsoft.com/windows/servercore:ltsc2022",
              "# hadolint shell=powershell",
              "FROM scratch",
              "RUN wget -O - https://some.site | wc -l file > /number"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    -- Regression tests for #1137: a RUN heredoc fed to a shell
    -- (`RUN <<EOF bash`) runs its body under that shell, so a
    -- `set -o pipefail` at the top of the body protects its pipes.
    it "don't warn on a bash heredoc that sets pipefail in its body" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF bash",
              "    set -euxo pipefail",
              "    echo 123 | cat",
              "EOF"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on a bash heredoc with a separate -o pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF bash",
              "    set -o pipefail",
              "    echo 123 | cat",
              "EOF"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on a bash heredoc given as an absolute path" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF /bin/bash",
              "    set -euxo pipefail",
              "    echo 123 | cat",
              "EOF"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "warn on a bash heredoc that does not set pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF bash",
              "    echo 123 | cat",
              "EOF"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn on a bash heredoc that sets pipefail after the pipe" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF bash",
              "    echo 123 | cat",
              "    set -euxo pipefail",
              "EOF"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn on an sh heredoc that sets pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF sh",
              "    set -euxo pipefail",
              "    echo 123 | cat",
              "EOF"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    -- A heredoc is run by the shell in its shebang (#806).
    it "don't warn on a heredoc with shell options in the shebang that sets pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF",
              "#!/bin/bash -e",
              "set -euxo pipefail",
              "echo 123 | cat",
              "EOF"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on a heredoc with an env bash shebang that sets pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF",
              "#!/usr/bin/env bash",
              "set -euxo pipefail",
              "echo 123 | cat",
              "EOF"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on a heredoc with env options in the shebang that sets pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF",
              "#!/usr/bin/env -S bash -e",
              "set -euxo pipefail",
              "echo 123 | cat",
              "EOF"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on a heredoc with env variables in the shebang that sets pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF",
              "#!/usr/bin/env -S BASH_ENV=/dev/null bash",
              "set -euxo pipefail",
              "echo 123 | cat",
              "EOF"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "warn on a heredoc with a bash shebang that does not set pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF",
              "#!/bin/bash",
              "echo 123 | cat",
              "EOF"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn on a heredoc with an sh shebang that sets pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF",
              "#!/bin/sh",
              "set -euxo pipefail",
              "echo 123 | cat",
              "EOF"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn on a heredoc without an interpreter that sets pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN <<EOF",
              "    set -euxo pipefail",
              "    echo 123 | cat",
              "EOF"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    -- The SHELL does not run the exec form. This is the command that the Docker
    -- documentation recommends for images in which /bin/sh has no pipefail.
    it "don't warn on an exec form that sets pipefail in its script" $
      let dockerFile =
            [ "FROM scratch",
              "RUN [\"/bin/bash\", \"-c\", \"set -o pipefail && wget -O - https://some.site | wc -l > /number\"]"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on an exec form that starts a shell with pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN [\"/bin/bash\", \"-eo\", \"pipefail\", \"-c\", \"wget -O - https://some.site | wc -l > /number\"]"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on an exec form in which another program starts the shell" $
      let dockerFile =
            [ "FROM scratch",
              "RUN [\"conda\", \"run\", \"-n\", \"env\", \"/bin/bash\", \"-c\", \"cd /tmp && set -euo pipefail; wget -O - https://some.site | wc -l > /number\"]"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on an exec form without a shell" $
      let dockerFile =
            [ "FROM scratch",
              "RUN [\"grep\", \"-E\", \"bash|zsh\", \"/etc/shells\"]"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "don't warn on an exec form that starts a non posix shell" $
      let dockerFile =
            [ "FROM mcr.microsoft.com/windows/servercore:ltsc2022",
              "RUN [\"powershell\", \"-Command\", \"Get-Item x | Remove-Item\"]"
            ]
       in ruleCatchesNot "DL4006" $ Text.unlines dockerFile
    it "warn on an exec form that does not set pipefail" $
      let dockerFile =
            [ "FROM scratch",
              "RUN [\"/bin/bash\", \"-c\", \"wget -O - https://some.site | wc -l > /number\"]"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn on an exec form that sets pipefail after the pipe" $
      let dockerFile =
            [ "FROM scratch",
              "RUN [\"/bin/bash\", \"-c\", \"wget -O - https://some.site | wc -l > /number; set -o pipefail\"]"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn on an exec form that sets pipefail in plain sh" $
      let dockerFile =
            [ "FROM scratch",
              "RUN [\"/bin/sh\", \"-c\", \"set -o pipefail && wget -O - https://some.site | wc -l > /number\"]"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
    it "warn on an exec form without pipefail when only the SHELL sets it" $
      let dockerFile =
            [ "FROM scratch",
              "SHELL [\"/bin/bash\", \"-o\", \"pipefail\", \"-c\"]",
              "RUN [\"/bin/bash\", \"-c\", \"wget -O - https://some.site | wc -l > /number\"]"
            ]
       in ruleCatches "DL4006" $ Text.unlines dockerFile
