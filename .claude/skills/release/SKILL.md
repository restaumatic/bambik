---
name: release
description: Cut a bambik release - update the pins, run the full check, tag, and publish the GitHub release with the authoring skill's archive attached.
disable-model-invocation: true
---

# Cutting a release

1. Before tagging, update the tag in the dependency table of `.claude/skills/developing-bambik-apps/bootstrap.md`, so the tagged tree names its own tag. The same file names the variant fork's tag twice (the table and the `packages.dhall` template); both must equal the one in this repo's `packages.dhall`. Nothing else in the scaffold carries a version.
2. Run the full L15 check (CLAUDE.md, *Verification*), tag the verified commit (`git tag -a vX.Y.Z`), and push the tag and the branch.
3. Build the skill archive from the tagged tree, so it matches the tag exactly, and create the release with it attached. The skill folder holds `SKILL.md` and the three procedure documents it links to (`bootstrap.md`, `writing.md`, `building.md`), so the archive is the folder as tagged. `gh` is logged in through `gh auth login`, its token in the system keyring; `GITHUB_TOKEN` must not be set, since `gh` prefers it to the keyring. By decision, the body contains only the skill-usage prompt with this tag's asset URL, in `body.md`:

```sh
mkdir -p /tmp/skillpack && cd /tmp/skillpack
git -C <repo> archive vX.Y.Z .claude/skills/developing-bambik-apps | tar x --strip-components=2
tar czf developing-bambik-apps-vX.Y.Z.tar.gz developing-bambik-apps
gh release create vX.Y.Z developing-bambik-apps-vX.Y.Z.tar.gz --repo restaumatic/bambik \
  --verify-tag --title "bambik vX.Y.Z" --notes-file body.md
```

4. To verify, `gh release view vX.Y.Z --repo restaumatic/bambik --json isDraft,assets` must show the asset's `state` as `uploaded` and `isDraft` false. Then download the new asset and unpack it with README's install command into a throwaway directory.
