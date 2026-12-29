# Contributing to Metacheck

We welcome contributions to Metacheck. Every pull request must be validated as described under [Validation](#validation).

## Contributorship model

We will acknowledge substantial contributions to code (e.g., contribution of a new module) as contributors ("ctb" role) in the DESCRIPTION. An authorship ("aut" role) may be earned by sustained major contributions of code or intellectual input to the project. 

## Issues

We greatly appreciate it if you raise a bug that is not yet known to us as an [issue](https://github.com/scienceverse/metacheck/issues), especially if you also add code to the issue that proposes a fix. We also appreciate it if you propose enhancements.

The team will resolve all [open issues](https://github.com/scienceverse/metacheck/issues) that are labelled `bug`, and most of the issues that are labelled `enhancement` as well. If you would like to take over an enhancement, ask so in the issue before you start. This prevents double work, as we might otherwise already have started on it.

## Creating modules

Anyone is free to create their own Metacheck modules. You can create and host modules yourself, for example on GitHub, and you do not need a pull request or our permission to build, use or share them. Independent modules are exactly in line with [our values](https://scienceverse.github.io/metacheck_book/chapters/intro.html#our-values): we want Metacheck to reflect the needs of a diverse range of research communities, and each community knows best which checks are relevant to its own field.

The chapter [Creating Modules](https://scienceverse.github.io/metacheck_book/chapters/creating-modules.html) in the Metacheck Manual explains how to build a module by yourself.

If you would like your module to eventually become one of the modules that are built into Metacheck, consult the team first at [metacheck@scienceverse.org](mailto:metacheck@scienceverse.org), preferably before you invest much time in it. We will then discuss with you what is needed for the module to be included.

## Validation

Internally, we validate all new code on at least 50,000 papers before it becomes part of Metacheck. As an absolute minimum, you must validate your code on all of the more than 15,000 open access papers that we have made available in the public repository [scienceverse/papers](https://github.com/scienceverse/papers). `papers_available()` lists these collections and `papers_load()` loads them.

Every pull request must include the validation information: which collections and how many papers the code was run on, and how often its results were correct and incorrect (see the Validation section of the chapter [Creating Modules](https://scienceverse.github.io/metacheck_book/chapters/creating-modules.html#validation)). Pull requests that were not validated on all of these papers will be ignored.
