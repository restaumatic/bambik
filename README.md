
# Profunctor User Interfaces

This is a research project exploring the idea of *profunctor user interfaces*: web UIs written in [PureScript](https://www.purescript.org/), built over a design system (Material Design 2 and 3, Shoelace, Fluent, Bootstrap, or plain HTML).

See it working: [the demos](http://erykciepiela.xyz/bambik/demo/).

# Using the library

Start with the
[`developing-bambik-apps`](/.claude/skills/developing-bambik-apps/SKILL.md)
skill: it is the documentation for agents and humans alike. An agent loads it
as a skill; a human reads SKILL.md and the documents it links to.

Each release ships the skill as an archive. To give it to your agent, unpack
it into your app:

```bash
mkdir -p .claude/skills
tar xzf developing-bambik-apps-*.tar.gz -C .claude/skills
```

# Contributing to the library

Start with [`CLAUDE.md`](/CLAUDE.md), the contributor documentation in its own
right: it gives the order to read the library in and the rules every change
must keep.
