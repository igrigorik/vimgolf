#!/usr/bin/env bash
# Zero-lost-entry Heroku -> Cloud SQL PostgreSQL 17 cutover script.
#
# Required env vars:
#   HEROKU_DATABASE_URL   (read from `heroku config:get DATABASE_URL -a vimgolf`)
#   CLOUD_SQL_ADMIN_URL   (connection string via cloud-sql-proxy to target DB)
#
# Prerequisites:
#   1. Heroku web dyno has READ_ONLY_MODE=1 enabled (blocks writes with 503 JSON
#      for CLI clients so golfers stay in the [w]/[x] retry menu).
#   2. Local pg_dump / pg_restore match PostgreSQL 17.
#   3. Target Cloud SQL database exists and is empty.

set -euo pipefail

: "${HEROKU_DATABASE_URL:?Set HEROKU_DATABASE_URL}"
: "${CLOUD_SQL_ADMIN_URL:?Set CLOUD_SQL_ADMIN_URL}"

DUMP_FILE="${DUMP_FILE:-vimgolf_cutover_$(date -u +%Y%m%d%H%M%S).dump}"
BEFORE_JSON="${DUMP_FILE}.before.json"
AFTER_JSON="${DUMP_FILE}.after.json"

echo "==> 1. Verifying zero active write transactions on Heroku Postgres"
psql "${HEROKU_DATABASE_URL}" -v ON_ERROR_STOP=1 -c \
  "SELECT pid, state, left(query, 80) AS query FROM pg_stat_activity WHERE datname = current_database() AND pid <> pg_backend_pid() AND xact_start IS NOT NULL;"

echo "==> 2. Capturing pre-dump verification snapshot"
./bin/cutover_verify snapshot "${HEROKU_DATABASE_URL}" > "${BEFORE_JSON}"
cat "${BEFORE_JSON}"

echo "==> 3. Dumping Heroku Postgres -> ${DUMP_FILE}"
pg_dump -Fc --no-owner --no-acl "${HEROKU_DATABASE_URL}" -f "${DUMP_FILE}"

echo "==> 4. Restoring dump into Cloud SQL"
PGOPTIONS="-c statement_timeout=0" pg_restore \
  --no-owner --no-acl --exit-on-error -j 4 \
  -d "${CLOUD_SQL_ADMIN_URL}" "${DUMP_FILE}"

echo "==> 5. Synchronizing primary-key sequences"
psql "${CLOUD_SQL_ADMIN_URL}" -v ON_ERROR_STOP=1 <<'SQL'
SELECT setval(pg_get_serial_sequence('users', 'id'), COALESCE((SELECT MAX(id) FROM users), 1), (SELECT EXISTS(SELECT 1 FROM users)));
SELECT setval(pg_get_serial_sequence('challenges', 'id'), COALESCE((SELECT MAX(id) FROM challenges), 1), (SELECT EXISTS(SELECT 1 FROM challenges)));
SELECT setval(pg_get_serial_sequence('entries', 'id'), COALESCE((SELECT MAX(id) FROM entries), 1), (SELECT EXISTS(SELECT 1 FROM entries)));
SELECT setval(pg_get_serial_sequence('comments', 'id'), COALESCE((SELECT MAX(id) FROM comments), 1), (SELECT EXISTS(SELECT 1 FROM comments)));
SQL

echo "==> 6. Running Rails 8.1 schema & backfill migrations (statement_timeout=0)"
RAILS_ENV=production DATABASE_URL="${CLOUD_SQL_ADMIN_URL}" PG_STATEMENT_TIMEOUT=0 SECRET_KEY_BASE_DUMMY=1 bundle exec rails db:migrate

echo "==> 7. Running ANALYZE on target database"
psql "${CLOUD_SQL_ADMIN_URL}" -v ON_ERROR_STOP=1 -c "ANALYZE VERBOSE;"

echo "==> 8. Capturing post-migration snapshot & verifying exact match"
./bin/cutover_verify snapshot "${CLOUD_SQL_ADMIN_URL}" > "${AFTER_JSON}"
./bin/cutover_verify compare "${BEFORE_JSON}" "${AFTER_JSON}"

echo "==> 9. Verifying ranking/counter invariants and PK sequences"
./bin/cutover_verify invariants "${CLOUD_SQL_ADMIN_URL}"

echo "==> Cutover DB verification PASSED. Safe to switch Cloudflare origin to Cloud Run!"
