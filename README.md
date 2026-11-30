# elm-gears-challenge

GitHub Actions builds this Elm 0.18 demo and deploys it with Alchemy.
Pushes to `main` deploy the existing `elm-gears-challenge` Worker at
https://elm-gears-challenge.pfp.workers.dev.

Pull requests from this repository deploy `elm-gears-challenge-pr-<number>`.
Closing a pull request removes its preview. The production Worker is retained.

The `Alchemy` workflow keeps deployment state in the Cloudflare account's state
store and uses `CLOUDFLARE_API_TOKEN` and `CLOUDFLARE_ACCOUNT_ID`.
The app itself has no backend or stored data.

For an existing production Worker, run the workflow on `main` with `adopt=true`
and `plan_only=true` first. Review the plan, then run with `adopt=true` and
`plan_only=false`. Later pushes deploy without adoption. The production plan
rejects resource creation, deletion, replacement, or orphaning.

The build keeps Elm `0.18.0-exp5` and the existing `graceful-fs` override.
GitHub Actions uses Linux x64 and Node 24 for both `npm run build` and Alchemy.
No migration of the Elm application is required.
