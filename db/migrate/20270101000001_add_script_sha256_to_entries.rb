require "digest"

class AddScriptSha256ToEntries < ActiveRecord::Migration[8.1]
  def up
    disable_statement_timeout_for_migration!

    add_column :entries, :script_sha256, :binary

    if connection.adapter_name == "PostgreSQL"
      execute "UPDATE entries SET script_sha256 = sha256(script) WHERE script_sha256 IS NULL"
    else
      migration_entry = Class.new(ActiveRecord::Base) do
        self.table_name = "entries"
      end
      migration_entry.reset_column_information
      migration_entry.where(script_sha256: nil).select(:id, :script).find_each do |entry|
        entry.update_columns(script_sha256: Digest::SHA256.digest(entry.script.to_s.b))
      end
    end

    change_column_null :entries, :script_sha256, false

    remove_index :entries, name: "index_entries_best_leaderboard", if_exists: true
    add_index :entries, [:challenge_id, :score, :created_at, :id, :script_sha256],
              where: "best = true",
              name: "index_entries_best_leaderboard"
  end

  def down
    disable_statement_timeout_for_migration!

    remove_index :entries, name: "index_entries_best_leaderboard", if_exists: true
    add_index :entries, [:challenge_id, :score, :created_at, :id],
              where: "best = true",
              name: "index_entries_best_leaderboard"

    remove_column :entries, :script_sha256
  end

  private

  def disable_statement_timeout_for_migration!
    if connection.adapter_name == "PostgreSQL"
      execute "SET LOCAL statement_timeout = 0"
    end
  end
end
