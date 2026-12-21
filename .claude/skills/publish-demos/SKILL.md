---
name: publish-demos
description: Bundle the bambik demos and publish them, with Diner on its own, to the web host, then check that they are served.
disable-model-invocation: true
---

# Publishing the demos

1. `npm run deploy-demos` bundles the demos (scripts/bundle.mjs) from what `spago build` last compiled, then copies the demo tree to SSH host `woods` (user `eryk`, see `~/.ssh/config`) at `/var/www/html/bambik/demo/`. It deletes nothing, so a removed or renamed directory stays on the host until you remove it by hand. It also publishes Diner on its own at `/var/www/html/diner/`.
2. Check that `http://erykciepiela.xyz/bambik/demo/<d>/` and `http://erykciepiela.xyz/diner/` return 200 over plain HTTP; the domain points at `woods`.
