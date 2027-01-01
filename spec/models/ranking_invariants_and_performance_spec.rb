require "spec_helper"

describe "Ranking invariants, cascades, and query budgets", type: :request do
  describe "entries.best and challenges summary maintenance" do
    let(:owner) { create(:user) }
    let(:user_a) { create(:user) }
    let(:user_b) { create(:user) }
    let(:challenge) { create(:challenge, user: owner) }

    it "maintains best, worst_score (from best=true only), entries_count, and users_count across creates and deletes" do
      e1 = challenge.entries.create!(user: user_a, script: "aaaa", score: 10, created_at: Time.utc(2020, 1, 2))
      e2 = challenge.entries.create!(user: user_a, script: "aa", score: 20, created_at: Time.utc(2020, 1, 3))
      e3 = challenge.entries.create!(user: user_b, script: "bbb", score: 5, created_at: Time.utc(2020, 1, 4))

      challenge.reload
      expect(e1.reload.best).to be true
      expect(e2.reload.best).to be false
      expect(e3.reload.best).to be true
      expect(challenge.entries_count).to eq(3)
      expect(challenge.users_count).to eq(2)
      expect(challenge.best_score).to eq(5)
      # Crucially worst_score is MAX(score WHERE best=true) = 10, NOT 20!
      expect(challenge.worst_score).to eq(10)

      # Deleting user_a's best entry promotes runner-up e2 (score 20) to best=true.
      e1.destroy!
      challenge.reload
      expect(e2.reload.best).to be true
      expect(challenge.entries_count).to eq(2)
      expect(challenge.users_count).to eq(2)
      expect(challenge.best_score).to eq(5)
      expect(challenge.worst_score).to eq(20)

      # Deleting remaining entries resets stats cleanly to 0 / nil.
      e2.destroy!
      e3.destroy!
      challenge.reload
      expect(challenge.entries_count).to eq(0)
      expect(challenge.users_count).to eq(0)
      expect(challenge.best_score).to be_nil
      expect(challenge.worst_score).to be_nil
    end

    it "breaks identical (score, created_at) ties deterministically by id" do
      ts = Time.utc(2020, 5, 1, 12, 0, 0)
      first = challenge.entries.create!(user: user_a, script: "first", score: 5, created_at: ts)
      second = challenge.entries.create!(user: user_a, script: "second", score: 5, created_at: ts)

      expect(first.reload.best).to be true
      expect(second.reload.best).to be false
    end

    it "allows adding entries to legacy challenges with NULL description and NULL diff" do
      legacy = create(:challenge, user: owner)
      Challenge.where(id: legacy.id).update_all(description: nil, diff: nil)

      legacy.reload
      expect { legacy.entries.create!(user: user_a, script: "ddZZ", score: 4) }.not_to raise_error
      expect(legacy.reload.entries_count).to eq(1)
      expect(legacy.users_count).to eq(1)
      expect(legacy.best_score).to eq(4)
      expect(legacy.worst_score).to eq(4)
    end

    it "reconciles surviving challenges when a User is destroyed" do
      other = create(:challenge, user: owner)
      challenge.entries.create!(user: user_a, script: "aa", score: 3)
      challenge.entries.create!(user: user_b, script: "bb", score: 8)
      e_other = other.entries.create!(user: user_a, script: "cc", score: 4)
      e_other.comments.create!(user: user_b, comment: "nice!")

      user_a.destroy!

      expect(challenge.reload.entries_count).to eq(1)
      expect(challenge.users_count).to eq(1)
      expect(challenge.best_score).to eq(8)
      expect(other.reload.entries_count).to eq(0)
      expect(other.users_count).to eq(0)
      expect(other.best_score).to be_nil
    end

    it "bulk-deletes challenge entries and comments without N+1 callbacks" do
      5.times do |i|
        e = challenge.entries.create!(user: user_a, script: "x#{i}y", score: 10 + i)
        e.comments.create!(user: user_b, comment: "comment #{i}")
      end

      expect { challenge.destroy! }.to change(Challenge, :count).by(-1)
      expect(Entry.where(challenge_id: challenge.id).count).to eq(0)
      expect(Comment.count).to eq(0)
    end
  end

  describe "bounded O(1) SQL query budgets (zero N+1 regressions)" do
    def count_sql(&block)
      queries = []
      callback = lambda do |*, payload|
        next if payload[:name] == "SCHEMA" || payload[:cached]
        next if payload[:sql].match?(/\A\s*(BEGIN|COMMIT|ROLLBACK|SAVEPOINT|RELEASE)/i)

        queries << payload[:sql]
      end
      ActiveSupport::Notifications.subscribed(callback, "sql.active_record", &block)
      queries
    end

    it "renders GET / with 50 challenges in <= 8 SQL queries" do
      u = create(:user)
      50.times do |i|
        c = create(:challenge, user: u, title: "Challenge #{i}")
        c.entries.create!(user: u, script: "ddZZ", score: 4)
      end

      queries = count_sql { get "/" }
      expect(response).to have_http_status(:ok)
      expect(queries.size).to be <= 8, "Expected <= 8 SQL queries on /, got #{queries.size}:\n#{queries.join("\n")}"
    end

    it "renders GET /challenges/:id with 40 entries and comments in <= 12 SQL queries" do
      owner = create(:user, nickname: "igrigorik")
      c = create(:challenge, user: owner)
      users = 40.times.map { create(:user) }
      users.each_with_index do |u, i|
        e = c.entries.create!(user: u, script: "ddZZ#{i}", score: 10 + i)
        e.comments.create!(user: owner, comment: "nice #{i}") if i < 15
      end

      queries = count_sql { get challenge_path(c.urlkey) }
      expect(response).to have_http_status(:ok)
      expect(queries.size).to be <= 12, "Expected <= 12 SQL queries on /challenges/:id, got #{queries.size}:\n#{queries.join("\n")}"
    end

    it "renders GET /:id/:username with 30 played challenges in <= 10 SQL queries" do
      player = create(:user, nickname: "veteran")
      other = create(:user, nickname: "rival")
      30.times do |i|
        c = create(:challenge, user: other, title: "C#{i}")
        c.entries.create!(user: other, script: "aa", score: 3)
        c.entries.create!(user: player, script: "bbb", score: 5)
        c.entries.create!(user: player, script: "cccc", score: 8)
      end

      queries = count_sql { get profile_path(player.id, player.nickname) }
      expect(response).to have_http_status(:ok)
      expect(queries.size).to be <= 10, "Expected <= 10 SQL queries on profile, got #{queries.size}:\n#{queries.join("\n")}"
    end

    it "renders GET /about with 12 moderators in <= 3 SQL queries" do
      ADMINS.each { |name| create(:user, nickname: name) }

      queries = count_sql { get "/about" }
      expect(response).to have_http_status(:ok)
      expect(queries.size).to be <= 3, "Expected <= 3 SQL queries on /about, got #{queries.size}:\n#{queries.join("\n")}"
    end

    it "avoids per-entry Solid Cache N+1 queries on challenge and /recent pages" do
      orig_perform_caching = ActionController::Base.perform_caching
      orig_cache_store = ActionController::Base.cache_store
      ActionController::Base.perform_caching = true
      ActionController::Base.cache_store = SolidCache::Store.new

      owner = create(:user, nickname: "igrigorik")
      c = create(:challenge, user: owner)
      40.times do |i|
        u = create(:user)
        script = i.zero? ? "\x1bZZ".b : "ddZZ#{i}".b
        c.entries.create!(user: u, script: script, score: 10 + i)
      end

      OmniAuth.config.test_mode = true
      OmniAuth.config.mock_auth[:github] = OmniAuth::AuthHash.new(
        provider: owner.provider,
        uid: owner.uid.to_s,
        info: { nickname: owner.nickname, name: owner.name, image: nil }
      )
      post "/auth/github/callback"

      cold_queries = count_sql { get challenge_path(c.urlkey) }
      expect(response).to have_http_status(:ok)
      expect(response.body).to include('<span class="entry-script">&lt;Esc&gt;</span>ZZ')
      expect(cold_queries.size).to be <= 16,
                                   "Expected <= 16 SQL queries on cold /challenges/:id, got #{cold_queries.size}:\n#{cold_queries.join("\n")}"

      warm_queries = count_sql { get challenge_path(c.urlkey) }
      expect(response).to have_http_status(:ok)
      expect(warm_queries.size).to be <= 14,
                                   "Expected <= 14 SQL queries on warm /challenges/:id, got #{warm_queries.size}:\n#{warm_queries.join("\n")}"
      expect(warm_queries.any? { |q| q.include?("OFFSET") }).to be false
      expect(warm_queries.any? { |q| q.include?("script_sha256") }).to be true
      expect(warm_queries.none? { |q| q.include?("sha256(") }).to be true

      recent_queries = count_sql { get recent_path }
      expect(response).to have_http_status(:ok)
      expect(response.body).to include('<span class="entry-script">&lt;Esc&gt;</span>ZZ')
      expect(recent_queries.size).to be <= 12,
                                     "Expected <= 12 SQL queries on /recent with SolidCache, got #{recent_queries.size}:\n#{recent_queries.join("\n")}"
    ensure
      OmniAuth.config.test_mode = false
      ActionController::Base.perform_caching = orig_perform_caching
      ActionController::Base.cache_store = orig_cache_store
    end
  end
end
