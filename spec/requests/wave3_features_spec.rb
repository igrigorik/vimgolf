require "spec_helper"

describe "Wave 3 web features and account management", type: :request do
  include OmniAuthHelper

  describe "non-selectable terminal prompt and copy buttons (#384)" do
    it "renders non-selectable prompts on / without a challenge copy button" do
      get root_path
      expect(response).to have_http_status(:ok)
      expect(response.body).to include('class="shell shell-prompt">$ </span>')
      expect(response.body).not_to include('data-copy-text="vimgolf put')
    end

    it "renders copy button for vimgolf put command on a challenge page" do
      challenge = create(:challenge)
      get challenge_path(challenge.urlkey)
      expect(response).to have_http_status(:ok)
      expect(response.body).to include(%(data-copy-text="vimgolf put #{challenge.urlkey}"))
    end

    it "renders copy button for API key when signed in" do
      mock_omni_auth_github
      post "/auth/github/callback"
      user = User.last

      get root_path
      expect(response).to have_http_status(:ok)
      expect(response.body).to include(%(id="vimgolf-api-key">#{user.key}</span>))
      expect(response.body).to include(%(data-copy-text="#{user.key}"))
    end
  end

  describe "API key regeneration (#341)" do
    def sign_in_via_github(uid:, nickname:, name: "Golfer")
      OmniAuth.config.test_mode = true
      OmniAuth.config.mock_auth[:github] = OmniAuth::AuthHash.new(
        provider: "github",
        uid: uid.to_s,
        info: { nickname: nickname, name: name, image: nil }
      )
      post "/auth/github/callback"
      User.find_by!(provider: "github", uid: uid)
    end

    it "redirects guests and blocks READ_ONLY_MODE" do
      post regenerate_account_key_path
      expect(response).to redirect_to(root_path)

      user = sign_in_via_github(uid: 9001, nickname: "key_user")
      original_key = user.key
      ClimateControl.modify READ_ONLY_MODE: "1" do
        post regenerate_account_key_path
        expect(response).to have_http_status(:service_unavailable)
        expect(user.reload.key).to eq(original_key)
      end
    end

    it "requires a CSRF token when forgery protection is enabled" do
      user = sign_in_via_github(uid: 9002, nickname: "csrf_key_user")
      original_key = user.key

      orig = ActionController::Base.allow_forgery_protection
      ActionController::Base.allow_forgery_protection = true
      begin
        post regenerate_account_key_path
        expect(response).to have_http_status(422)
        expect(user.reload.key).to eq(original_key)
      ensure
        ActionController::Base.allow_forgery_protection = orig
      end
    end

    it "rotates key, invalidates old key on POST /entry.json, and hides Account Settings from other users including admins" do
      challenge = create(:challenge)
      victim = sign_in_via_github(uid: 9003, nickname: "key_owner")
      old_key = victim.key

      get profile_path(victim.id, victim.nickname)
      expect(response).to have_http_status(:ok)
      expect(response.body).to include("Account Settings")
      expect(response.body).to include("Regenerate VimGolf Key")

      post regenerate_account_key_path
      expect(response).to redirect_to(profile_path(victim.id, victim.nickname))
      new_key = victim.reload.key
      expect(new_key).not_to eq(old_key)
      expect(new_key).to match(/\A[0-9a-f]{32}\z/)

      post "/entry.json",
           params: { entry: "ddZZ", challenge_id: challenge.urlkey, apikey: old_key }.to_json,
           headers: { "CONTENT_TYPE" => "application/json", "HTTP_ACCEPT" => "application/json" }
      expect(response).to have_http_status(:bad_request)

      post "/entry.json",
           params: { entry: "ddZZ", challenge_id: challenge.urlkey, apikey: new_key }.to_json,
           headers: { "CONTENT_TYPE" => "application/json", "HTTP_ACCEPT" => "application/json" }
      expect(response).to have_http_status(:ok)

      sign_in_via_github(uid: 9004, nickname: "igrigorik", name: "Admin")
      get profile_path(victim.id, victim.nickname)
      expect(response).to have_http_status(:ok)
      expect(response.body).not_to include("Account Settings")
    end
  end

  describe "self-service account deletion" do
    def sign_in_via_github(uid:, nickname:, name: "Golfer")
      OmniAuth.config.test_mode = true
      OmniAuth.config.mock_auth[:github] = OmniAuth::AuthHash.new(
        provider: "github",
        uid: uid.to_s,
        info: { nickname: nickname, name: name, image: nil }
      )
      post "/auth/github/callback"
      User.find_by!(provider: "github", uid: uid)
    end

    it "requires login, CSRF token, and respects READ_ONLY_MODE" do
      delete delete_account_path, params: { confirm_nickname: "anyone" }
      expect(response).to redirect_to(root_path)

      user = sign_in_via_github(uid: 9101, nickname: "del_guard")
      ClimateControl.modify READ_ONLY_MODE: "1" do
        delete delete_account_path, params: { confirm_nickname: user.nickname }
        expect(response).to have_http_status(:service_unavailable)
        expect(User.exists?(user.id)).to be true
      end

      orig = ActionController::Base.allow_forgery_protection
      ActionController::Base.allow_forgery_protection = true
      begin
        delete delete_account_path, params: { confirm_nickname: user.nickname }
        expect(response).to have_http_status(422)
        expect(User.exists?(user.id)).to be true
      ensure
        ActionController::Base.allow_forgery_protection = orig
      end
    end

    it "blocks admin self-deletion and rejects mismatched confirmation handle" do
      admin = sign_in_via_github(uid: 9102, nickname: "igrigorik", name: "Admin")
      get profile_path(admin.id, admin.nickname)
      expect(response.body).not_to include("Delete My Account")

      delete delete_account_path, params: { confirm_nickname: admin.nickname }
      expect(response).to redirect_to(profile_path(admin.id, admin.nickname))
      expect(User.exists?(admin.id)).to be true

      player = sign_in_via_github(uid: 9103, nickname: "real_handle")
      delete delete_account_path, params: { confirm_nickname: "wrong_handle" }
      expect(response).to redirect_to(profile_path(player.id, player.nickname))
      expect(User.exists?(player.id)).to be true
    end

    it "deletes user data, decrements other entries' comments_count, deletes solo challenges, and reassigns shared challenges to @deleted" do
      other = create(:user, nickname: "survivor")
      departing = sign_in_via_github(uid: 9104, nickname: "ByeUser")

      other_challenge = create(:challenge, user: other, title: "Other Challenge")
      other_entry = other_challenge.entries.create!(user: other, script: "ddZZ", score: 4)
      other_entry.comments.create!(user: departing, comment: "nice solution")
      other_entry.comments.create!(user: other, comment: "thanks!")
      expect(other_entry.reload.comments_count).to eq(2)

      departing_entry_on_other = other_challenge.entries.create!(user: departing, script: "xZZ", score: 3)
      departing_entry_on_other.comments.create!(user: other, comment: "great!")

      shared_challenge = create(:challenge, user: departing, title: "Shared Challenge")
      shared_challenge.entries.create!(user: departing, script: "aaZZ", score: 4)
      shared_challenge.entries.create!(user: other, script: "bbbZZ", score: 5)

      solo_challenge = create(:challenge, user: departing, title: "Solo Challenge")
      solo_challenge.entries.create!(user: departing, script: "ccZZ", score: 4)

      empty_challenge = create(:challenge, user: departing, title: "Empty Challenge")

      delete delete_account_path, params: { confirm_nickname: "@byeuser" }
      expect(response).to redirect_to(root_path)
      follow_redirect!
      expect(response.body).to include("Your VimGolf account has been deleted.")
      expect(response.body).to include("Sign in")

      expect(User.exists?(departing.id)).to be false
      expect(Entry.exists?(departing_entry_on_other.id)).to be false
      expect(other_entry.reload.comments_count).to eq(1)
      expect(other_challenge.reload.entries_count).to eq(1)
      expect(other_challenge.users_count).to eq(1)
      expect(other_challenge.best_score).to eq(4)

      expect(Challenge.exists?(solo_challenge.id)).to be false
      expect(Challenge.exists?(empty_challenge.id)).to be false

      shared_challenge.reload
      placeholder = User.find(shared_challenge.user_id)
      expect(placeholder.system_deleted_account?).to be true
      expect(placeholder.nickname).to eq("deleted")
      expect(shared_challenge.entries_count).to eq(1)
      expect(shared_challenge.users_count).to eq(1)
      expect(shared_challenge.best_score).to eq(5)

      # @deleted placeholder cannot be used for API uploads or destroyed
      post "/entry.json",
           params: { entry: "ddZZ", challenge_id: other_challenge.urlkey, apikey: placeholder.key }.to_json,
           headers: { "CONTENT_TYPE" => "application/json", "HTTP_ACCEPT" => "application/json" }
      expect(response).to have_http_status(:bad_request)
      expect(placeholder.destroy).to be false
      expect(User.exists?(placeholder.id)).to be true
    end
  end

  describe "personal best, rank, and percentile (#254)" do
    def sign_in_via_github(uid:, nickname:, name: "Golfer")
      OmniAuth.config.test_mode = true
      OmniAuth.config.mock_auth[:github] = OmniAuth::AuthHash.new(
        provider: "github",
        uid: uid.to_s,
        info: { nickname: nickname, name: name, image: nil }
      )
      post "/auth/github/callback"
      User.find_by!(provider: "github", uid: uid)
    end

    it "shows 100th percentile for sole and tied-#1 players and hides the banner from guests and non-competitors" do
      challenge = create(:challenge)
      p1 = sign_in_via_github(uid: 9201, nickname: "first_player")
      challenge.entries.create!(user: p1, script: "ddZZ", score: 4, created_at: Time.utc(2026, 1, 1))

      get challenge_path(challenge.urlkey)
      expect(response.body).to include("Your Best:")
      expect(response.body).to include("Rank <b>#1</b> of 1")
      expect(response.body).to include("100th</b> percentile")

      # Second player ties score 4 -> both get 100th percentile (0 golfers beat their score).
      p2 = sign_in_via_github(uid: 9202, nickname: "tied_player")
      challenge.entries.create!(user: p2, script: "ddZZ", score: 4, created_at: Time.utc(2026, 1, 2))

      get challenge_path(challenge.urlkey)
      expect(response.body).to include("Rank <b>#2</b> of 2")
      expect(response.body).to include("100th</b> percentile")

      # Third player scores worse -> 0th percentile; no fragment-cache bleed.
      p3 = sign_in_via_github(uid: 9203, nickname: "third_player")
      challenge.entries.create!(user: p3, script: "ddddddZZ", score: 8, created_at: Time.utc(2026, 1, 3))

      get challenge_path(challenge.urlkey)
      expect(response.body).to include("Rank <b>#3</b> of 3")
      expect(response.body).to include("0th</b> percentile")

      # Non-competitor sees no banner.
      sign_in_via_github(uid: 9204, nickname: "observer")
      get challenge_path(challenge.urlkey)
      expect(response.body).not_to include("Your Best:")

      # Guest sees no banner.
      delete signout_path
      get challenge_path(challenge.urlkey)
      expect(response.body).not_to include("Your Best:")
    end
  end

  describe "homepage challenge sort tabs (#391)" do
    it "sorts by newest, popular, easiest, and hardest while excluding unplayed challenges from score sorts and ignoring invalid sort params" do
      u1 = create(:user)
      u2 = create(:user)

      oldest = create(:challenge, user: u1, title: "Old Popular", created_at: Time.utc(2020, 1, 1))
      oldest.entries.create!(user: u1, script: "aaaaZZ", score: 10)
      oldest.entries.create!(user: u2, script: "bbbbZZ", score: 12)

      middle = create(:challenge, user: u1, title: "Middle Short", created_at: Time.utc(2021, 1, 1))
      middle.entries.create!(user: u1, script: "ddZZ", score: 4)

      newest_unplayed = create(:challenge, user: u1, title: "Newest Unplayed", created_at: Time.utc(2022, 1, 1))

      get root_path
      expect(response.body.index("Newest Unplayed")).to be < response.body.index("Middle Short")
      expect(response.body.index("Middle Short")).to be < response.body.index("Old Popular")

      get root_path(sort: "bogus")
      expect(response.body.index("Newest Unplayed")).to be < response.body.index("Old Popular")

      get root_path(sort: "popular")
      expect(response.body.index("Old Popular")).to be < response.body.index("Middle Short")
      expect(response.body.index("Middle Short")).to be < response.body.index("Newest Unplayed")

      get root_path(sort: "easiest")
      expect(response.body.index("Middle Short")).to be < response.body.index("Old Popular")
      expect(response.body).not_to include(newest_unplayed.title)

      get root_path(sort: "hardest")
      expect(response.body.index("Old Popular")).to be < response.body.index("Middle Short")
      expect(response.body).not_to include(newest_unplayed.title)
    end

    it "preserves ?sort= across pagination links" do
      u = create(:user)
      51.times { |i| create(:challenge, user: u, title: "C#{i}") }

      get root_path(sort: "popular")
      expect(response).to have_http_status(:ok)
      expect(response.body).to include("sort=popular")
      expect(response.body).to include("page=2")
    end
  end

  describe "edge-cached GET /challenges.json index (#201, #282)" do
    it "keeps HTML redirecting to / while serving lightweight cached JSON summaries with ETag 304" do
      c = create(:challenge, title: "Index Test", description: "Short desc", input: "secret_in", output: "secret_out", diff: "secret_diff")
      c.entries.create!(user: c.user, script: "ddZZ", score: 4)

      get "/challenges"
      expect(response).to redirect_to(root_path)

      get "/challenges.json"
      expect(response).to have_http_status(:ok)
      expect(response.headers["Cache-Control"]).to include("public", "max-age=60", "s-maxage=300")
      expect(response.headers["Set-Cookie"]).to be_nil
      expect(response.headers["ETag"]).to be_present

      payload = JSON.parse(response.body)
      expect(payload["client"]).to eq(Vimgolf::VERSION)
      expect(payload["challenges"].size).to eq(1)
      item = payload["challenges"].first
      expect(item["id"]).to eq(c.urlkey)
      expect(item["title"]).to eq("Index Test")
      expect(item["description"]).to eq("Short desc")
      expect(item["entries_count"]).to eq(1)
      expect(item["users_count"]).to eq(1)
      expect(item["best_score"]).to eq(4)
      expect(item["created_at"]).to be_present
      expect(item).not_to have_key("in")
      expect(item).not_to have_key("input")
      expect(item).not_to have_key("output")
      expect(item).not_to have_key("diff")

      etag = response.headers["ETag"]
      get "/challenges.json", headers: { "HTTP_IF_NONE_MATCH" => etag }
      expect(response).to have_http_status(:not_modified)
    end
  end

  describe "public /recent submissions feed (#183)" do
    def sign_in_via_github(uid:, nickname:, name: "Golfer")
      OmniAuth.config.test_mode = true
      OmniAuth.config.mock_auth[:github] = OmniAuth::AuthHash.new(
        provider: "github",
        uid: uid.to_s,
        info: { nickname: nickname, name: name, image: nil }
      )
      post "/auth/github/callback"
      User.find_by!(provider: "github", uid: uid)
    end

    it "shows metadata publicly without spoiling locked keystrokes, filters #1s, and lets admins delete back to /recent" do
      owner = create(:user, nickname: "chall_author")
      leader = create(:user, nickname: "top_golfer")
      slow = create(:user, nickname: "slow_golfer")
      challenge = create(:challenge, user: owner, title: "Recent Feed Challenge")

      top_entry = challenge.entries.create!(user: leader, script: "xZZ", score: 3, created_at: Time.utc(2026, 12, 20))
      challenge.entries.create!(user: slow, script: "abcdefgZZ", score: 9, created_at: Time.utc(2026, 12, 21))

      # Guest sees metadata and [#1] badge, zero keystroke spoilers
      get recent_path
      expect(response).to have_http_status(:ok)
      expect(response.body).to include("Recent Feed Challenge")
      expect(response.body).to include("@top_golfer")
      expect(response.body).to include("@slow_golfer")
      expect(response.body).to include("[#1]")
      expect(response.body).not_to include("xZZ")
      expect(response.body).not_to include("abcdefgZZ")

      # filter=top shows only #1 / tied-#1 entries
      get recent_path(filter: "top")
      expect(response).to have_http_status(:ok)
      expect(response.body).to include("@top_golfer")
      expect(response.body).not_to include("@slow_golfer")

      # Non-unlocking player sees own tier keystrokes but NOT locked #1 keystrokes
      sign_in_via_github(uid: 9301, nickname: "novice")
      challenge.entries.create!(user: User.find_by!(nickname: "novice"), script: "novice_entry", score: 12)
      get recent_path
      expect(response.body).to include("novice_entry")
      expect(response.body).not_to include("xZZ")

      # Moderator sees all keystrokes and Delete Entry redirects back to /recent
      sign_in_via_github(uid: 9302, nickname: "igrigorik", name: "Admin")
      get recent_path(filter: "top")
      expect(response.body).to include("xZZ")
      expect(response.body).to include("Delete Entry")

      delete delete_entry_path(challenge.urlkey, top_entry.id, return_to: "recent", filter: "top")
      expect(response).to redirect_to(recent_path(filter: "top"))
      expect(Entry.exists?(top_entry.id)).to be false
    end
  end

  describe "Getting Started guide on /about (#386)" do
    it "renders the walkthrough, starter challenge links, and updated setup tips without stray HTML" do
      get about_path
      expect(response).to have_http_status(:ok)
      expect(response.body).to include("Getting Started")
      expect(response.body).to include("5192f96ad8df110002000002")
      expect(response.body).to include("4d1a71b5b8cb340932000109")
      expect(response.body).to include("4d1a8bf2b8cb3409320002c4")
      expect(response.body).to include("4d1a34ccfa85f32065000004")
      expect(response.body).to include("GOLFSHOWDIFF")
      expect(response.body).to include('id="rules"')
      expect(response.body).to include("Neovim")
      expect(response.body).to include("GOLFVIM=nvim")
      expect(response.body).to include(":lua")
      expect(response.body).to include("vim -Z")
      expect(response.body).not_to include("IRC")
      expect(response.body).not_to include("command prompt. </a>.")
      expect(response.body).not_to include("freenode")
    end
  end
end
