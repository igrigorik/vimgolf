# VimGolf Heroku → GCP (`Cloud Run` + `Cloud SQL PG 17`) Cutover Runbook

## Prerequisites

1. **Link billing on `vimgolf-prod`**:
   The GCP project `vimgolf-prod` is already created, but linking `billingAccounts/01206F-24B20B-5AC5FE` returned `Cloud billing quota exceeded`. Either:
   - Unlink an unused project from `Personal Billing Account` in GCP Console, or
   - Request a quota increase at <https://support.google.com/code/contact/billing_quota_increase>, or
   - Point `PROJECT_ID` in `script/gcp_provision.sh` to an existing billed project.
2. **Revoke the temporary Heroku audit token** once migration is complete (`heroku authorizations:revoke e7fe70ec-ed18-45b2-86ec-2594b00ac264`).
3. **Verify Cloudflare rules before switching DNS**:
   - `https://www.vimgolf.com` **MUST** respond directly with `200` (never redirect `www` → apex!). The installed `vimgolf` Ruby CLI (`Net::HTTP`) does not follow redirects.
   - Add a Cloudflare Redirect Rule for apex `vimgolf.com/*` → `301 https://www.vimgolf.com/$1`.
   - Add a Cloudflare WAF Skip rule for `/challenges/*.json` and `/entry*` so `User-Agent: Ruby` is never challenged by Bot Fight Mode.
   - Rate-limit / challenge abusive crawlers on `GET /challenges/*/user/*`.

## Step 1: Provision GCP Infrastructure

```bash
export PROJECT_ID=vimgolf-prod
export REGION=us-east1
export SECRET_KEY_BASE="<Heroku SECRET_TOKEN>"
export DB_PASSWORD="<strong-random-password>"
export GITHUB_OAUTH_ID="<from heroku>"
export GITHUB_OAUTH_SECRET="<from heroku>"
export TWITTER_OAUTH_ID="<from heroku>"
export TWITTER_OAUTH_SECRET="<from heroku>"

./script/gcp_provision.sh
```

Recommended monthly budget alert (\$20/mo):

```bash
gcloud billing budgets create \
  --billing-account=01206F-24B20B-5AC5FE \
  --display-name="VimGolf Prod" \
  --budget-amount=20USD \
  --filter-projects="projects/${PROJECT_ID}" \
  --threshold-rule=percent=0.50 \
  --threshold-rule=percent=0.90 \
  --threshold-rule=percent=1.00,basis=forecasted-spend \
  --quiet
```

## Step 2: Rehearse Full Data Migration (~60s on 108 MB DB)

1. Start `cloud-sql-proxy` against `${PROJECT_ID}:${REGION}:vimgolf-pg17`.
2. Export `HEROKU_DATABASE_URL` and `CLOUD_SQL_ADMIN_URL`.
3. Run:

   ```bash
   ./script/cutover_heroku_to_gcp.sh
   ```

   This captures checksum snapshots before/after, runs `pg_dump -Fc` → `pg_restore --exit-on-error`, resets all 4 PK sequences, runs Rails 8.1 migrations + `ANALYZE`, and asserts zero mismatches or ranking/counter invariant violations via `./bin/cutover_verify`.

## Step 3: Production Cutover Window (~90 seconds)

1. Deploy this branch (or enable `READ_ONLY_MODE=1`) on Heroku so all write endpoints return `503 {"status":"maintenance"}` JSON instead of HTML (keeping live `vimgolf` CLI players inside the `[w]/[x]` retry menu with their solved keylog intact).
2. Re-run `./script/cutover_heroku_to_gcp.sh` against a clean target Cloud SQL database.
3. Map `www.vimgolf.com` to the Cloud Run service (or update Cloudflare origin to Cloud Run).
4. Smoke test live endpoints through Cloudflare:
   - `curl -fsS https://www.vimgolf.com/up`
   - `curl -fsS -A Ruby https://www.vimgolf.com/challenges/<urlkey>.json`
   - `curl -sS -o /dev/null -w "%{http_code}\n" -X POST https://www.vimgolf.com/entry.json` (expect `400`)
5. Scale Heroku `web=0` so traffic hitting `vimgolf.herokuapp.com` directly can never touch the retired DB.
6. Retain a final `heroku pg:backups:capture` + local `.dump` file for 14 days before decommissioning Heroku add-ons.
