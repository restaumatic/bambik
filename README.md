
# Profunctor User Interfaces

This is a research project exploring the idea of *profunctor user interfaces*: web UIs written in [PureScript](https://www.purescript.org/), built over any design system (Material Design 2 and 3, Shoelace, Fluent, Bootstrap, or plain HTML).

See it working: [the demos](http://erykciepiela.xyz/bambik/demo/).

This README has two parts: [Using the library](#using-the-library), for
building an app with bambik, and
[Contributing to the library](#contributing-to-the-library), for changing
bambik itself.

# Using the library

Your app depends on bambik as a spago git package pinned to a release tag;
spago fetches it when you build, so you don't clone the repository or copy its
source. Each release ships the authoring skill,
[`developing-bambik-apps`](/.claude/skills/developing-bambik-apps/SKILL.md).

To use the skill, download its archive from the release and unpack it into
your app:

```bash
mkdir -p .claude/skills
tar xzf developing-bambik-apps-*.tar.gz -C .claude/skills
```

SKILL.md is also the user documentation in its own right. If you don't use
Claude, read it directly and follow the documents it links to.

# Contributing to the library

Start with [`CLAUDE.md`](/CLAUDE.md), the contributor documentation in its own
right: it gives the order to read the library in and the rules every change
must keep.
