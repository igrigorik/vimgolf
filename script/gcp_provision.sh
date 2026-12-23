#!/usr/bin/env bash
# Idempotent GCP provisioning script for VimGolf (Cloud Run + Cloud SQL PG 17 + Secret Manager).
# Review and run once a billing account is linked to PROJECT_ID.
#
# Required env vars:
#   PROJECT_ID             (default: vimgolf-prod)
#   REGION                 (default: us-east1)
#   SQL_INSTANCE           (default: vimgolf-pg17)
#   SECRET_KEY_BASE        (copy SECRET_TOKEN from Heroku to keep cookies valid)
#   GITHUB_OAUTH_ID        (copy from Heroku)
#   GITHUB_OAUTH_SECRET    (copy from Heroku)
#   TWITTER_OAUTH_ID       (copy from Heroku)
#   TWITTER_OAUTH_SECRET   (copy from Heroku)
#   DB_PASSWORD            (password for Cloud SQL app user `vimgolf`)

set -euo pipefail

PROJECT_ID="${PROJECT_ID:-vimgolf-prod}"
REGION="${REGION:-us-east1}"
SQL_INSTANCE="${SQL_INSTANCE:-vimgolf-pg17}"
DB_NAME="${DB_NAME:-vimgolf_production}"
DB_USER="${DB_USER:-vimgolf}"
SERVICE_NAME="${SERVICE_NAME:-vimgolf}"
SA_NAME="${SA_NAME:-vimgolf-web}"
SA_EMAIL="${SA_NAME}@${PROJECT_ID}.iam.gserviceaccount.com"

: "${SECRET_KEY_BASE:?Set SECRET_KEY_BASE (copy Heroku SECRET_TOKEN)}"
: "${GITHUB_OAUTH_ID:?Set GITHUB_OAUTH_ID}"
: "${GITHUB_OAUTH_SECRET:?Set GITHUB_OAUTH_SECRET}"
: "${TWITTER_OAUTH_ID:?Set TWITTER_OAUTH_ID}"
: "${TWITTER_OAUTH_SECRET:?Set TWITTER_OAUTH_SECRET}"
: "${DB_PASSWORD:?Set DB_PASSWORD}"

echo "==> 1. Enabling required APIs on ${PROJECT_ID}"
gcloud services enable \
  run.googleapis.com \
  cloudbuild.googleapis.com \
  artifactregistry.googleapis.com \
  sqladmin.googleapis.com \
  secretmanager.googleapis.com \
  --project="${PROJECT_ID}" --quiet

echo "==> 2. Creating dedicated runtime service account ${SA_EMAIL}"
if ! gcloud iam service-accounts describe "${SA_EMAIL}" --project="${PROJECT_ID}" --quiet >/dev/null 2>&1; then
  gcloud iam service-accounts create "${SA_NAME}" \
    --display-name="VimGolf Cloud Run Runtime" \
    --project="${PROJECT_ID}" --quiet
fi

gcloud projects add-iam-policy-binding "${PROJECT_ID}" \
  --member="serviceAccount:${SA_EMAIL}" \
  --role="roles/cloudsql.client" \
  --quiet >/dev/null

echo "==> 3. Creating Cloud SQL PostgreSQL 17 instance ${SQL_INSTANCE} (db-f1-micro)"
if ! gcloud sql instances describe "${SQL_INSTANCE}" --project="${PROJECT_ID}" --quiet >/dev/null 2>&1; then
  gcloud sql instances create "${SQL_INSTANCE}" \
    --database-version=POSTGRES_17 \
    --edition=ENTERPRISE \
    --tier=db-f1-micro \
    --region="${REGION}" \
    --storage-size=10GB \
    --storage-type=SSD \
    --storage-auto-increase \
    --backup-start-time=09:00 \
    --enable-point-in-time-recovery \
    --insights-config-query-insights-enabled \
    --database-flags=max_connections=100 \
    --project="${PROJECT_ID}" --quiet
fi

gcloud sql databases create "${DB_NAME}" \
  --instance="${SQL_INSTANCE}" \
  --project="${PROJECT_ID}" --quiet || true

if ! gcloud sql users list --instance="${SQL_INSTANCE}" --project="${PROJECT_ID}" --format="value(name)" --limit=50 --quiet | grep -qx "${DB_USER}"; then
  gcloud sql users create "${DB_USER}" \
    --instance="${SQL_INSTANCE}" \
    --password="${DB_PASSWORD}" \
    --project="${PROJECT_ID}" --quiet
else
  gcloud sql users set-password "${DB_USER}" \
    --instance="${SQL_INSTANCE}" \
    --password="${DB_PASSWORD}" \
    --project="${PROJECT_ID}" --quiet
fi

CONNECTION_NAME=$(gcloud sql instances describe "${SQL_INSTANCE}" --project="${PROJECT_ID}" --format="value(connectionName)" --quiet)

echo "==> 4. Storing runtime secrets in Secret Manager"
upsert_secret() {
  local name="$1"
  local value="$2"
  if ! gcloud secrets describe "${name}" --project="${PROJECT_ID}" --quiet >/dev/null 2>&1; then
    printf "%s" "${value}" | gcloud secrets create "${name}" --data-file=- --project="${PROJECT_ID}" --quiet
  else
    printf "%s" "${value}" | gcloud secrets versions add "${name}" --data-file=- --project="${PROJECT_ID}" --quiet
  fi
  gcloud secrets add-iam-policy-binding "${name}" \
    --member="serviceAccount:${SA_EMAIL}" \
    --role="roles/secretmanager.secretAccessor" \
    --project="${PROJECT_ID}" --quiet >/dev/null
}

upsert_secret "vimgolf-secret-key-base" "${SECRET_KEY_BASE}"
upsert_secret "vimgolf-db-password" "${DB_PASSWORD}"
upsert_secret "vimgolf-github-oauth-id" "${GITHUB_OAUTH_ID}"
upsert_secret "vimgolf-github-oauth-secret" "${GITHUB_OAUTH_SECRET}"
upsert_secret "vimgolf-twitter-oauth-id" "${TWITTER_OAUTH_ID}"
upsert_secret "vimgolf-twitter-oauth-secret" "${TWITTER_OAUTH_SECRET}"

echo "==> 5. Deploying ${SERVICE_NAME} to Cloud Run (${REGION})"
CLOUDSDK_CORE_INTERACTIVE_UX_STYLE=OFF gcloud run deploy "${SERVICE_NAME}" \
  --project="${PROJECT_ID}" \
  --region="${REGION}" \
  --source . \
  --service-account="${SA_EMAIL}" \
  --allow-unauthenticated \
  --cpu=1 \
  --memory=512Mi \
  --min-instances=1 \
  --max-instances=5 \
  --concurrency=40 \
  --port=8080 \
  --add-cloudsql-instances="${CONNECTION_NAME}" \
  --set-env-vars="RAILS_ENV=production,RAILS_LOG_TO_STDOUT=true,RAILS_SERVE_STATIC_FILES=true,ASSUME_SSL=true,FORCE_SSL=true,RAILS_MAX_THREADS=5,DB_NAME=${DB_NAME},DB_USER=${DB_USER},DB_HOST=/cloudsql/${CONNECTION_NAME}" \
  --set-secrets="SECRET_KEY_BASE=vimgolf-secret-key-base:latest,DB_PASSWORD=vimgolf-db-password:latest,GITHUB_OAUTH_ID=vimgolf-github-oauth-id:latest,GITHUB_OAUTH_SECRET=vimgolf-github-oauth-secret:latest,TWITTER_OAUTH_ID=vimgolf-twitter-oauth-id:latest,TWITTER_OAUTH_SECRET=vimgolf-twitter-oauth-secret:latest" \
  --labels="managed-by=antigravity" \
  --quiet

echo "==> Done! Cloud Run URL:"
gcloud run services describe "${SERVICE_NAME}" \
  --project="${PROJECT_ID}" \
  --region="${REGION}" \
  --format="value(status.url)" \
  --quiet
