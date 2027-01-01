# This file is auto-generated from the current state of the database. Instead
# of editing this file, please use the migrations feature of Active Record to
# incrementally modify your database, and then regenerate this schema definition.
#
# This file is the source Rails uses to define your schema when running `bin/rails
# db:schema:load`. When creating a new database, `bin/rails db:schema:load` tends to
# be faster and is potentially less error prone than running all of your
# migrations from scratch. Old migrations may fail to apply correctly if those
# migrations use external dependencies or application code.
#
# It's strongly recommended that you check this file into your version control system.

ActiveRecord::Schema[8.1].define(version: 2027_01_01_000001) do
  # These are extensions that must be enabled in order to support this database
  enable_extension "pg_catalog.plpgsql"

  create_table "challenges", force: :cascade do |t|
    t.string "title", null: false
    t.text "description"
    t.text "diff"
    t.text "input", null: false
    t.string "input_type", null: false
    t.text "output", null: false
    t.string "output_type", null: false
    t.string "legacy_urlkey", limit: 24
    t.integer "user_id", null: false
    t.datetime "created_at", null: false
    t.datetime "updated_at", null: false
    t.integer "entries_count", default: 0, null: false
    t.integer "users_count", default: 0, null: false
    t.integer "best_score"
    t.integer "worst_score"
    t.index ["created_at"], name: "index_challenges_on_created_at"
    t.index ["legacy_urlkey"], name: "index_challenges_on_legacy_urlkey", unique: true
    t.index ["user_id"], name: "index_challenges_on_user_id"
  end

  create_table "comments", force: :cascade do |t|
    t.string "comment", null: false
    t.integer "user_id", null: false
    t.integer "entry_id", null: false
    t.datetime "created_at", null: false
    t.datetime "updated_at", null: false
    t.index ["entry_id"], name: "index_comments_on_entry_id"
    t.index ["user_id"], name: "index_comments_on_user_id"
  end

  create_table "entries", force: :cascade do |t|
    t.binary "script", null: false
    t.integer "score", null: false
    t.integer "user_id", null: false
    t.integer "challenge_id", null: false
    t.datetime "created_at", null: false
    t.datetime "updated_at", null: false
    t.boolean "best", default: false, null: false
    t.integer "comments_count", default: 0, null: false
    t.binary "script_sha256", null: false
    t.index ["challenge_id", "score", "created_at", "id", "script_sha256"], name: "index_entries_best_leaderboard", where: "(best = true)"
    t.index ["challenge_id", "user_id", "score", "created_at", "id"], name: "index_entries_challenge_user_ranking"
    t.index ["created_at", "id"], name: "index_entries_best_recent", where: "(best = true)"
    t.index ["user_id", "challenge_id"], name: "index_entries_best_user_challenge", unique: true, where: "(best = true)"
    t.index ["user_id"], name: "index_entries_on_user_id"
  end

  create_table "solid_cache_entries", force: :cascade do |t|
    t.binary "key", null: false
    t.binary "value", null: false
    t.datetime "created_at", null: false
    t.bigint "key_hash", null: false
    t.integer "byte_size", null: false
    t.index ["byte_size"], name: "index_solid_cache_entries_on_byte_size"
    t.index ["key_hash", "byte_size"], name: "index_solid_cache_entries_on_key_hash_and_byte_size"
    t.index ["key_hash"], name: "index_solid_cache_entries_on_key_hash", unique: true
  end

  create_table "users", force: :cascade do |t|
    t.string "provider"
    t.bigint "uid"
    t.text "nickname", null: false
    t.string "name"
    t.string "location"
    t.string "image"
    t.string "description"
    t.string "key", null: false
    t.datetime "created_at", null: false
    t.datetime "updated_at", null: false
    t.index "lower(nickname)", name: "index_users_on_lower_nickname"
    t.index ["key"], name: "index_users_on_key"
    t.index ["nickname"], name: "index_users_on_nickname"
    t.index ["uid", "provider"], name: "index_users_on_uid_and_provider"
  end
end
