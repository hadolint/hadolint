# Hadolint Integrations

## Table of Contents

- [Hadolint Integrations](#hadolint-integrations)
  - [Table of Contents](#table-of-contents)
  - [Code Review](#code-review)
    - [Codacy](#codacy)
    - [Codeship Pro](#codeship-pro)
    - [Mega-Linter](#mega-linter)
    - [Super-Linter](#super-linter)
  - [Continuous Integration](#continuous-integration)
    - [Azure Devops Pipelines](#azure-devops-pipelines)
    - [Bitbucket Pipelines](#bitbucket-pipelines)
    - [Buddy.Works](#buddyworks)
    - [CircleCI](#circleci)
    - [Depot](#depot)
    - [Drone CI](#drone-ci)
    - [GitHub Actions](#github-actions)
    - [GitLab CI](#gitlab-ci)
    - [Jenkins declarative pipeline](#jenkins-declarative-pipeline)
    - [Jenkins K8S plugin](#jenkins-k8s-plugin)
    - [Travis CI](#travis-ci)
  - [Editors](#editors)
    - [Atom](#atom)
    - [Emacs](#emacs)
    - [Geany](#geany)
    - [Sublime Text 3](#sublime-text-3)
    - [Vim and NeoVim](#vim-and-neovim)
    - [VS Code](#vs-code)
  - [Version Control](#version-control)
    - [pre-commit](#pre-commit)
  - [Other](#other)


## Code Review

### Codacy

[Codacy](https://www.codacy.com/) automates hadolint code reviews on every
commit and pull request, reporting code style and error prone issues.

### Codeship Pro

Add the hadolint docker container on codeship-services.yml with a docker volume
with the repository attached to it:

```yaml
hadolint:
  image: hadolint/hadolint:latest-debian
  # image: ghcr.io/hadolint/hadolint:latest-debian
  volumes:
    - ./:/test
```

Then add the CI step on codeship-steps.yml with the path of the dockerfile

```yaml
- type: parallel
  # optional: set branches
  tag: '^(master|develop/.*)$'
  steps:
    - service: hadolint
      command: hadolint /test/Dockerfile
```

### Mega-Linter

[Mega-Linter](https://megalinter.io/) aggregates 70 linters, including [hadolint](
https://megalinter.io/latest/descriptors/dockerfile_hadolint/) out of the box.

### Super-Linter

[Super-Linter](https://github.com/github/super-linter) combines multiple linters, including
hadolint out of the box.

## Continuous Integration

### Azure Devops Pipelines

You can add an hadolint container to your pipeline:

``` yaml
resources:
  containers:
  - container: hadolint
    image: hadolint/hadolint:latest-debian
```

Then go with the linter step:

``` yaml
steps:
  - script: hadolint Dockerfile
    target:
      container: hadolint
```

### Bitbucket Pipelines

Create a `bitbucket-pipelines.yml` configuration file:

```yaml
pipelines:
  default:
    - step:
        image: hadolint/hadolint:latest-debian
        # image: ghcr.io/hadolint/hadolint:latest-debian
        script:
          - hadolint Dockerfile
```

### Buddy.Works

Create a `buddy.yml` configuration file:

```yaml
- pipeline: lint-dockerfile
  events:
  - type: PUSH
    refs:
    - refs/heads/main
  actions:
  - action: Lint Dockerfile
    type: BUILD
    docker_image_name: hadolint/hadolint
    docker_image_tag: latest-debian
    commands: hadolint Dockerfile
```

### CircleCI

For CircleCI integration use the [docker orb](https://circleci.com/orbs/registry/orb/circleci/docker).
Update your project's `.circleci/config.yml` pipeline (workflows version 2.1),
adding the docker orb and you can call the job docker/hadolint:

```yaml
orbs:
  docker: circleci/docker@x.y.z
version: 2.1
workflows:
  lint:
    jobs:
      - docker/hadolint:
          dockerfiles: 'path/to/Dockerfile:path/to/another/Dockerfile'
          ignore-rules: 'DL4005,DL3008'
          trusted-registries: 'docker.io,my-company.com:5000'
```

### Depot

[Depot](https://depot.dev) builds container images on remote machines. Add
`--lint` to `depot build` to run `hadolint` on the Dockerfile before the build:

```bash
depot build --lint -t my-org/my-image:latest .
```

By default, the build fails on `error` findings. Use `--lint-fail-on` to change
that to `info`, `warn` or `none`.

In GitHub Actions, set the same options on `depot/build-push-action`:

```yaml
- uses: depot/setup-action@v1
- uses: depot/build-push-action@v1
  with:
    project: <your-depot-project-id>
    lint: true
    lint-fail-on: warn
```

The same option also runs Semgrep's Dockerfile rules.

### Drone CI

For Drone CI, a basic shell is similarly required.

Add the following job to your project's `.drone.yml` pipeline (drone version 0.8 or earlier):

```yaml
  hadolint:
    group: validate
    image: hadolint/hadolint:latest-debian
    # image: ghcr.io/hadolint/hadolint:latest-debian
    commands:
      - hadolint --version
      - hadolint Dockerfile
```

Add the following job to your project's `.drone.yml` pipeline (drone version 1.0 or later):

```yaml
  - name: hadolint
    image: hadolint/hadolint:latest-debian
    # image: ghcr.io/hadolint/hadolint:latest-debian
    commands:
      - hadolint --version
      - hadolint  Dockerfile
```

### GitHub Actions

For GitHub Actions you can use the [Hadolint Action in the GitHub Marketplace](https://github.com/marketplace/actions/hadolint-action).

```yaml
name: Lint Dockerfile

on: push

jobs:
  linter:
    runs-on: ubuntu-latest
    steps:

      - uses: actions/checkout@v2

      - name: Lint Dockerfile
        uses: hadolint/hadolint-action@master
        with:
          dockerfile: "Dockerfile"

```

### GitLab CI

For GitLab CI you need a basic shell in your docker image so you have to use
the debian based images of hadolint.

Add the following job to your project's `.gitlab-ci.yml`:

```yaml
lint_dockerfile:
  image: hadolint/hadolint:latest-debian
  # image: ghcr.io/hadolint/hadolint:latest-debian
  script:
    - hadolint Dockerfile
```
<!--lint disable remark-lint-maximum-line-length-->
Moreover, you can publish a [gitlab compatible codeclimate report](https://docs.gitlab.com/ci/testing/code_quality_codeclimate_scanning/)
as follows (note: GitLab has deprecated this feature as of GitLab 17.3, with removal planned for GitLab 19.0):
```yaml
docker-hadolint:
  image: hadolint/hadolint:latest-debian
  script:
    - mkdir -p reports
    - hadolint -f gitlab_codeclimate Dockerfile > reports/hadolint-$(md5sum Dockerfile | cut -d" " -f1).json
  artifacts:
    name: "$CI_JOB_NAME artifacts from $CI_PROJECT_NAME on $CI_COMMIT_REF_SLUG"
    expire_in: 1 day
    when: always
    reports:
      codequality:
        - "reports/*"
    paths:
      - "reports/*"
```

This way, a widget will be integrated to your merge requests alerting potential changes.

### Jenkins declarative pipeline

You can add a step during your CI process to lint and archive the output of hadolint

```groovy
stage ("lint dockerfile") {
    agent {
        docker {
            image 'hadolint/hadolint:latest-debian'
            //image 'ghcr.io/hadolint/hadolint:latest-debian'
        }
    }
    steps {
        sh 'hadolint dockerfiles/* | tee -a hadolint_lint.txt'
    }
    post {
        always {
            archiveArtifacts 'hadolint_lint.txt'
        }
    }
}
```

### Jenkins K8S plugin

You can add an hadolint container to pod definition:

```yaml
- name: hadolint
  image: hadolint/hadolint:latest-debian
  # image: ghcr.io/hadolint/hadolint:latest-debian
  imagePullPolicy: Always
  command:
    - cat
  tty: true
```

Then go with the linter stage:

```groovy
stage('lint dockerfile') {
    steps {
        container('hadolint') {
            sh 'hadolint dockerfiles/* | tee -a hadolint_lint.txt'
        }
    }
    post {
        always {
            archiveArtifacts 'hadolint_lint.txt'
        }
    }
}
```

### Travis CI

Integration with Travis CI requires minimal changes and adding less than
two seconds to your build time.

```yaml
# Use container-based infrastructure for quicker build start-up
sudo: false
# Use generic image to cut start-up time
language: generic
env:
  # Path to 'hadolint' binary
  HADOLINT: "${HOME}/hadolint"
install:
  # Download hadolint binary and set it as executable
  - curl -sL -o ${HADOLINT} "https://github.com/hadolint/hadolint/releases/download/v1.17.6/hadolint-$(uname -s)-$(uname -m)"
    && chmod 700 ${HADOLINT}
script:
  # List files which name starts with 'Dockerfile'
  # eg. Dockerfile, Dockerfile.build, etc.
  - git ls-files --exclude='Dockerfile*' --ignored | xargs --max-lines=1 ${HADOLINT}
```

## Editors

Using hadolint in your terminal is not always the most convinient way, but it
can be integrated into your editor to give you a feedback as you write your
Dockerfile.

### Atom

> Atom is a text editor that's modern, approachable, yet hackable to the core—a
> tool you can customize to do anything but also use productively without ever
> touching a config file.

Thanks to [lucasdf][], there is an integration [linter-hadolint][] with
[Atom][].

![linter-hadolint-img][]

### Emacs
> Emacs is an extensible, customizable, free/libre text editor.

- [flycheck][] - a modern on-the-fly syntax checking extension for GNU Emacs.

### Geany

> Geany is a powerful, stable and lightweight programmer's text editor
> that provides tons of useful features without bogging down your workflow.
> It runs on Linux, Windows and MacOS is translated into over 40 languages,
> and has built-in support for more than 50 programming languages.

The following can be used as a
[build action](https://www.geany.org/manual/current/index.html#build-menu-commands-dialog)
to
[lint](https://www.geany.org/manual/current/index.html#lint) Dockerfiles.

```sh
if docker run --rm -i hadolint/hadolint < "%d/%f"
| sed -re 's|^/dev/stdin:([0-9]*)|%d/%f:\1:WARNING:|'
| grep -EC100 ':WARNING:' ; then exit 1 ; else exit 0 ; fi
```

or

```sh
if docker run --rm -i ghcr.io/hadolint/hadolint < "%d/%f"
| sed -re 's|^/dev/stdin:([0-9]*)|%d/%f:\1:WARNING:|'
| grep -EC100 ':WARNING:' ; then exit 1 ; else exit 0 ; fi
```

### Sublime Text 3

> A sophisticated text editor for code, markup and prose.

Thanks to [niksite][], there is an integration
[SublimeLinter-contrib-hadolint][] with [Sublime Text][].

### Vim and NeoVim

Hadolint is used in two plugins:

-   [Syntastic][] - syntax checking plugin for Vim created by Martin Grenfell.

-   [ALE][] (Asynchronous Lint Engine) - plugin for providing linting in NeoVim
    and Vim 8 while you edit your text files.

### VS Code

> Visual Studio Code is a lightweight but powerful source code editor which
> runs on your desktop and is available for Windows, macOS and Linux.

There is an integration [vscode-hadolint][] with [VS Code][], built by [michaellzc][].

![vscode-hadolint-gif][]


## Version Control

### pre-commit

[pre-commit](https://pre-commit.com) is a framework for managing and maintaining multi-language Git
pre-commit hooks.

Hadolint is available as a pre-commit hook.

If you have the `hadolint` binary installed locally, add this to your `.pre-commit-config.yaml` in
your repository:
```yaml
---
repos:
  - repo: https://github.com/hadolint/hadolint
    rev: v2.12.0
    hooks:
      - id: hadolint
```
or alternatively use this to run Hadolint with Docker:
```yaml
---
repos:
  - repo: https://github.com/hadolint/hadolint
    rev: v2.12.0
    hooks:
      - id: hadolint-docker
```

If you have neither, pre-commit can download the binary from Github. If you hit Github API rate limits. You may set `GITHUB_TOKEN` in your environment for higher limits.

Note: This install method does not yet support Windows.

```yaml
---
repos:
  - repo: https://github.com/hadolint/hadolint
    rev: v2.12.0
    hooks:
      - id: hadolint-docker
```
## Other

Following section contains different angles on `hadolint` usage 
that go outside of [code review](#code-review) or [editors' integration](#editors). 

- [hadolint-shim](https://github.com/kornicameister/hadolint-shim) - use `hadolint` 
  as normal executable on systems where static binaries are not available

[linter-hadolint]: https://atom.io/packages/linter-hadolint
[linter-hadolint-img]: https://user-images.githubusercontent.com/18702153/33764234-7abc1f24-dc0b-11e7-96b6-4f08207b6950.png
[lucasdf]: https://github.com/lucasdf
[atom]: https://atom.io/
[sublimelinter-contrib-hadolint]: https://github.com/niksite/SublimeLinter-contrib-hadolint
[sublime text]: http://www.sublimetext.com/
[niksite]: https://github.com/niksite
[syntastic]: https://github.com/vim-syntastic/syntastic
[ale]: https://github.com/w0rp/ale
[flycheck]: https://www.flycheck.org/en/latest/languages.html#dockerfile
[vscode-hadolint]: https://marketplace.visualstudio.com/items?itemName=exiasr.hadolint
[vscode-hadolint-gif]: https://i.gyazo.com/a701460ccdda13a1a449b2c3e8da40bc.gif
[vs code]: https://code.visualstudio.com/
[michaellzc]: https://github.com/michaellzc
