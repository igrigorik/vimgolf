class OptimizeVimgolfSchemaAndBackfillStats < ActiveRecord::Migration[8.1]
  def up
    disable_statement_timeout_for_migration!

    add_column :entries, :best, :boolean, null: false, default: false
    add_column :entries, :comments_count, :integer, null: false, default: 0

    add_column :challenges, :entries_count, :integer, null: false, default: 0
    add_column :challenges, :users_count, :integer, null: false, default: 0
    add_column :challenges, :best_score, :integer
    add_column :challenges, :worst_score, :integer

    # Change nickname from varchar to text so PostgreSQL dumps lower(nickname)
    # without an explicit ::text cast, keeping db/schema.rb loadable on SQLite.
    change_column :users, :nickname, :text, null: false

    # Normalize OAuth provider names so legacy 'twitter' / 'twitter2' and
    # mixed-case 'Github' rows resolve consistently.
    execute <<~SQL.squish
      UPDATE users
      SET provider = CASE
        WHEN LOWER(TRIM(provider)) = 'twitter2' THEN 'twitter'
        ELSE LOWER(TRIM(provider))
      END
      WHERE provider IS NOT NULL
    SQL

    # Backfill deterministic best entry per (challenge_id, user_id).
    execute "UPDATE entries SET best = FALSE WHERE best = TRUE"
    execute <<~SQL.squish
      UPDATE entries
      SET best = TRUE
      WHERE id IN (
        SELECT id FROM (
          SELECT id,
                 ROW_NUMBER() OVER (
                   PARTITION BY challenge_id, user_id
                   ORDER BY score ASC, created_at ASC, id ASC
                 ) AS rn
          FROM entries
        ) ranked
        WHERE ranked.rn = 1
      )
    SQL

    # Backfill entries.comments_count (only touch entries that have comments).
    execute <<~SQL.squish
      UPDATE entries
      SET comments_count = (
        SELECT COUNT(*) FROM comments WHERE comments.entry_id = entries.id
      )
      WHERE EXISTS (
        SELECT 1 FROM comments WHERE comments.entry_id = entries.id
      )
    SQL

    # Backfill denormalized challenge stats. Note that worst_score is the worst
    # score among best=TRUE entries (matching Challenge#worst_score semantics),
    # not MAX(score) across discarded attempts.
    execute <<~SQL.squish
      UPDATE challenges
      SET (entries_count, users_count, best_score, worst_score) = (
        SELECT COUNT(*),
               COUNT(CASE WHEN best = TRUE THEN 1 END),
               MIN(CASE WHEN best = TRUE THEN score END),
               MAX(CASE WHEN best = TRUE THEN score END)
        FROM entries
        WHERE entries.challenge_id = challenges.id
      )
    SQL

    # Create partial & composite indexes after backfill for fast bulk builds.
    add_index :entries, [:challenge_id, :score, :created_at, :id],
              where: "best = true",
              name: "index_entries_best_leaderboard"
    add_index :entries, [:user_id, :challenge_id],
              unique: true,
              where: "best = true",
              name: "index_entries_best_user_challenge"
    add_index :entries, [:challenge_id, :user_id, :score, :created_at, :id],
              name: "index_entries_challenge_user_ranking"

    remove_index :entries, name: "index_entries_on_challenge_id", if_exists: true
    remove_index :entries, name: "index_entries_on_challenge_id_and_score_and_created_at", if_exists: true
    # Keep index_entries_on_user_id for FK checks and non-best user queries.

    add_index :users, [:uid, :provider], name: "index_users_on_uid_and_provider"
    add_index :users, "lower(nickname)", name: "index_users_on_lower_nickname"
  end

  def down
    disable_statement_timeout_for_migration!

    remove_index :users, name: "index_users_on_lower_nickname", if_exists: true
    remove_index :users, name: "index_users_on_uid_and_provider", if_exists: true

    add_index :entries, :challenge_id, name: "index_entries_on_challenge_id" unless index_exists?(:entries, :challenge_id, name: "index_entries_on_challenge_id")
    unless index_exists?(:entries, [:challenge_id, :score, :created_at], name: "index_entries_on_challenge_id_and_score_and_created_at")
      add_index :entries, [:challenge_id, :score, :created_at], name: "index_entries_on_challenge_id_and_score_and_created_at"
    end

    remove_index :entries, name: "index_entries_challenge_user_ranking", if_exists: true
    remove_index :entries, name: "index_entries_best_user_challenge", if_exists: true
    remove_index :entries, name: "index_entries_best_leaderboard", if_exists: true

    change_column :users, :nickname, :string, null: false

    remove_column :challenges, :worst_score
    remove_column :challenges, :best_score
    remove_column :challenges, :users_count
    remove_column :challenges, :entries_count

    remove_column :entries, :comments_count
    remove_column :entries, :best
  end

  private

  def disable_statement_timeout_for_migration!
    if connection.adapter_name == "PostgreSQL"
      execute "SET LOCAL statement_timeout = 0"
    end
  end
end
