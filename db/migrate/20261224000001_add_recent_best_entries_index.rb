class AddRecentBestEntriesIndex < ActiveRecord::Migration[8.1]
  def change
    if connection.adapter_name == "PostgreSQL"
      execute "SET LOCAL statement_timeout = 0"
    end

    add_index :entries, [:created_at, :id],
              where: "best = true",
              name: "index_entries_best_recent"
  end
end
