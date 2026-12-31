require "spec_helper"

describe "OAuth, security, wire compatibility, and cutover safeguards", type: :request do
  include OmniAuthHelper

  describe "CLI download wire format (GET /challenges/:id.json)" do
    it "serves exact v0.5.0 schema for both legacy and 9v0 urlkeys" do
      legacy = create(:challenge, legacy_urlkey: "4d19832d8ae121365c00000b", input: "in1", input_type: "rb", output: "out1", output_type: "rb")
      modern = create(:challenge, input: "in2", input_type: "txt", output: "out2", output_type: "txt")

      [legacy, modern].each do |c|
        get "/challenges/#{c.urlkey}.json"
        expect(response).to have_http_status(:ok)
        expect(JSON.parse(response.body)).to eq(
          "in" => { "data" => c.input, "type" => c.input_type },
          "out" => { "data" => c.output, "type" => c.output_type },
          "client" => "0.5.0"
        )
      end
    end
  end

  describe "OAuth provider normalization and UID collision isolation" do
    before { OmniAuth.config.test_mode = true }

    it "matches legacy twitter rows on twitter2 login and keeps GitHub UID collisions separate" do
      twitter_user = User.create!(provider: "twitter", uid: 12345, nickname: "tw_user", name: "Twitter Old")
      github_user = User.create!(provider: "Github", uid: 12345, nickname: "gh_user", name: "GitHub Old")

      OmniAuth.config.mock_auth[:twitter2] = OmniAuth::AuthHash.new(
        provider: "twitter2",
        uid: "12345",
        info: { nickname: "tw_user", name: "Twitter New", image: nil }
      )
      post "/auth/twitter2/callback"
      expect(response).to redirect_to(root_url)
      expect(twitter_user.reload.name).to eq("Twitter New")
      expect(github_user.reload.name).to eq("GitHub Old")
      expect(User.count).to eq(2)

      OmniAuth.config.mock_auth[:github] = OmniAuth::AuthHash.new(
        provider: "github",
        uid: "12345",
        info: { nickname: "gh_user", name: nil, image: nil }
      )
      post "/auth/github/callback"
      expect(response).to redirect_to(root_url)
      expect(github_user.reload.name).to eq("gh_user")
      expect(twitter_user.reload.name).to eq("Twitter New")
      expect(User.count).to eq(2)
    end
  end

  describe "CSRF protection & destructive HTTP verbs" do
    around do |example|
      orig = ActionController::Base.allow_forgery_protection
      ActionController::Base.allow_forgery_protection = true
      example.run
    ensure
      ActionController::Base.allow_forgery_protection = orig
    end

    it "blocks state-changing web routes without CSRF token while allowing CLI POST /entry.json" do
      owner = create(:user)
      c = create(:challenge, user: owner)
      e = c.entries.create!(user: owner, script: "ddZZ", score: 4)

      post "/challenges", params: { challenge: { title: "x" } }
      expect(response).to have_http_status(422)
      expect(Challenge.count).to eq(1)

      delete "/challenges/#{c.urlkey}"
      expect(response).to have_http_status(422)
      expect(Challenge.count).to eq(1)

      delete "/entry/#{c.urlkey}/delete/#{e.id}"
      expect(response).to have_http_status(422)
      expect(Entry.count).to eq(1)

      post "/entry/#{c.urlkey}/comment/#{e.id}", params: { comment: { text: "hi" } }
      expect(response).to have_http_status(422)
      expect(Comment.count).to eq(0)

      delete "/signout"
      expect(response).to have_http_status(422)

      # Legacy GET destructive routes are removed
      get "/entry/#{c.urlkey}/delete/#{e.id}"
      expect(response).to have_http_status(:not_found)
      get "/signout"
      expect(response).to have_http_status(:not_found)

      # CLI API-key upload succeeds without CSRF token
      post "/entry.json",
           params: { entry: "ddZZ", challenge_id: c.urlkey, apikey: owner.key }.to_json,
           headers: { "CONTENT_TYPE" => "application/json", "HTTP_ACCEPT" => "application/json" }
      expect(response).to have_http_status(:ok)
    end
  end

  describe "READ_ONLY_MODE cutover freeze" do
    it "returns 503 JSON on POST /entry.json without writing while keeping reads at 200" do
      owner = create(:user)
      c = create(:challenge, user: owner)

      ClimateControl.modify READ_ONLY_MODE: "1" do
        get "/"
        expect(response).to have_http_status(:ok)

        get "/challenges/#{c.urlkey}.json"
        expect(response).to have_http_status(:ok)

        post "/entry.json",
             params: { entry: "ddZZ", challenge_id: c.urlkey, apikey: owner.key }.to_json,
             headers: { "CONTENT_TYPE" => "application/json", "HTTP_ACCEPT" => "application/json" }
        expect(response).to have_http_status(:service_unavailable)
        expect(JSON.parse(response.body)).to eq("status" => "maintenance")
        expect(c.reload.entries_count).to eq(0)
      end
    end
  end

  describe "UI bugs, XSS escaping, RSS feed, mass-assignment, and /up health check" do
    it "fixes comment author links, leaderboard anchors, and guest /login banners" do
      owner = create(:user, nickname: "chall_owner")
      commenter = create(:user, nickname: "comment_author")
      c = create(:challenge, user: owner)
      e = c.entries.create!(user: owner, script: "ddZZ", score: 4)
      comment = e.comments.create!(user: commenter, comment: "<script>alert(1)</script>")

      get challenge_path(c.urlkey)
      expect(response).to have_http_status(:ok)
      # Fixed leaderboard anchor uses entry.id
      expect(response.body).to include("href=\"##{e.id}\"")
      # Fixed guest sign-in banner points to /login
      expect(response.body).to include("href=\"/login\"")
      expect(response.body).not_to include("/auth/twitter?x_auth_access_type=read")
      # Fixed comment author link points to commenter user id, not comment.id
      expect(response.body).to include("href=\"/#{commenter.id}/#{commenter.nickname}\"")
      expect(response.body).not_to include("href=\"/#{comment.id}/#{commenter.nickname}\"")
      # XSS escaped
      expect(response.body).not_to include("<script>alert(1)</script>")
      expect(response.body).to include("&lt;script&gt;alert(1)&lt;/script&gt;")
    end

    it "escapes XSS in profile provider_profile helper and RSS feed" do
      evil = create(:user, nickname: 'bad"user<script>', name: "Evil", provider: "github")
      create(:challenge, user: evil, title: "Title <script>", description: "Desc & stuff")

      get profile_path(evil.id, evil.nickname)
      expect(response).to have_http_status(:ok)
      expect(response.body).not_to include("<script>")
      expect(response.body).to include("<svg")

      get "/feed.rss"
      expect(response).to have_http_status(:ok)
      expect(response.body).not_to include("<script>")
      expect(response.body).to include("&lt;script&gt;")
      expect(response.body).to include("<pubDate>")
    end

    it "blocks mass-assignment of user_id and legacy_urlkey in POST /challenges" do
      mock_omni_auth_github
      post "/auth/github/callback"
      victim = create(:user)

      post "/challenges", params: {
        challenge: {
          title: "Safe Challenge",
          description: "Safe Desc",
          user_id: victim.id,
          legacy_urlkey: "000000000000000000000001",
          input: Rack::Test::UploadedFile.new(Rails.root.join("spec/data/input.txt"), "text/plain"),
          output: Rack::Test::UploadedFile.new(Rails.root.join("spec/data/output.txt"), "text/plain"),
          diff: Rack::Test::UploadedFile.new(Rails.root.join("spec/data/diff.txt"), "text/plain")
        }
      }

      created = Challenge.last
      expect(created.user_id).not_to eq(victim.id)
      expect(created.legacy_urlkey).to be_nil
    end

    it "serves /up health check with 200 OK" do
      get "/up"
      expect(response).to have_http_status(:ok)
    end

    it "sets public edge-cache headers without cookies on /feed.rss and /challenges/:id.json" do
      challenge = create(:challenge)

      get "/feed.rss"
      expect(response).to have_http_status(:ok)
      expect(response.headers["Cache-Control"]).to include("public", "max-age=60", "s-maxage=300")
      expect(response.headers["Set-Cookie"]).to be_nil

      get challenge_path(challenge.urlkey, format: :json)
      expect(response).to have_http_status(:ok)
      expect(response.headers["Cache-Control"]).to include("public", "max-age=60", "s-maxage=300")
      expect(response.headers["Set-Cookie"]).to be_nil
      expect(response.headers["ETag"]).to be_present
    end

    it "scores Vim 9.x pseudo-keys and combined modifiers accurately on POST /entry.json" do
      user = create(:user)
      challenge = create(:challenge, user: user)
      raw_keylog = "\x80\xfd\x6d\x80\xfc\x04V\x80\xfd\x6bZZ".b

      form_body = URI.encode_www_form(
        "challenge_id" => challenge.urlkey,
        "apikey" => user.key,
        "entry" => raw_keylog
      )

      post "/entry.json",
           params: form_body,
           headers: {
             "CONTENT_TYPE" => "application/x-www-form-urlencoded",
             "HTTP_ACCEPT" => "application/json"
           }

      expect(response).to have_http_status(:ok)
      saved = Entry.last
      expect(saved.score).to eq(4)
      expect(VimGolf::Keylog.new(saved.script).to_s).to eq("<C-V><Esc>ZZ")
    end

    it "handles text/xml Accept headers without 406 while keeping XML body parsing disabled" do
      user = create(:user, nickname: "xml_tester")
      challenge = create(:challenge, user: user)
      accept_headers = { "HTTP_ACCEPT" => "text/html, application/xhtml+xml, text/xml;q=0.9, */*;q=0.8" }

      get "/", headers: accept_headers
      expect(response).to have_http_status(:ok)

      get challenge_path(challenge.urlkey), headers: accept_headers
      expect(response).to have_http_status(:ok)

      get profile_path(user.id, user.nickname), headers: accept_headers
      expect(response).to have_http_status(:ok)

      post "/entry",
           params: "<entry><challenge_id>#{challenge.urlkey}</challenge_id><apikey>#{user.key}</apikey><entry>ddZZ</entry></entry>",
           headers: { "CONTENT_TYPE" => "application/xml", "HTTP_ACCEPT" => "application/json" }
      expect(response).to have_http_status(:bad_request)
      expect(Entry.count).to eq(0)
    end

    it "returns 406 without UnknownFormat exceptions for unsupported Accept headers and prefers HTML for */*" do
      user = create(:user, nickname: "format_tester")
      challenge = create(:challenge, user: user)
      exceptions = []
      sub = ActiveSupport::Notifications.subscribe("process_action.action_controller") do |*, payload|
        exceptions << payload[:exception] if payload[:exception]
      end

      begin
        get challenge_path(challenge.urlkey), headers: { "HTTP_ACCEPT" => "text/markdown" }
        expect(response).to have_http_status(:not_acceptable)

        get challenge_path(challenge.urlkey), headers: { "HTTP_ACCEPT" => "application/activity+json" }
        expect(response).to have_http_status(:not_acceptable)

        get "/", headers: { "HTTP_ACCEPT" => "application/json" }
        expect(response).to have_http_status(:not_acceptable)

        get profile_path(user.id, user.nickname), headers: { "HTTP_ACCEPT" => "text/markdown" }
        expect(response).to have_http_status(:not_acceptable)

        get user_challenge_path(challenge.urlkey, user.nickname), headers: { "HTTP_ACCEPT" => "text/markdown" }
        expect(response).to have_http_status(:not_acceptable)

        get "/challenges", headers: { "HTTP_ACCEPT" => "text/markdown" }
        expect(response).to have_http_status(:not_acceptable)

        get "/about", headers: { "HTTP_ACCEPT" => "application/json" }
        expect(response).to have_http_status(:not_acceptable)

        get "/recent", headers: { "HTTP_ACCEPT" => "application/json" }
        expect(response).to have_http_status(:not_acceptable)

        get "/feed.json"
        expect(response).to have_http_status(:not_acceptable)

        get challenge_path(challenge.urlkey), headers: { "HTTP_ACCEPT" => "*/*" }
        expect(response).to have_http_status(:ok)
        expect(response.media_type).to eq("text/html")

        get profile_path(user.id, user.nickname), headers: { "HTTP_ACCEPT" => "*/*" }
        expect(response).to have_http_status(:ok)
        expect(response.media_type).to eq("text/html")

        get user_challenge_path(challenge.urlkey, user.nickname), headers: { "HTTP_ACCEPT" => "*/*" }
        expect(response).to have_http_status(:ok)
        expect(response.media_type).to eq("text/html")

        get challenge_path(challenge.urlkey), headers: { "HTTP_ACCEPT" => "application/json" }
        expect(response).to have_http_status(:ok)
        expect(response.media_type).to eq("application/json")
      ensure
        ActiveSupport::Notifications.unsubscribe(sub)
      end

      expect(exceptions).to be_empty
    end

    it "returns 404 without querying users for non-numeric two-segment paths and legacy assets" do
      user = create(:user, nickname: "valid_user")
      queries = []
      sub = ActiveSupport::Notifications.subscribe("sql.active_record") do |*, payload|
        queries << payload[:sql] unless payload[:name] == "SCHEMA"
      end

      begin
        %w[
          /javascripts/application.js
          /javascripts/application.js.map
          /assets/application-7941238973273d25b4187dcef435ea60c803cc1a3a1c475bbfa0615de205ce1e.js
          /assets/application-7941238973273d25b4187dcef435ea60c803cc1a3a1c475bbfa0615de205ce1e.js.map
          /assets/vim_golf_logo-b6604c97f67ed10c1cc5fd8badf7d8fd4fccdd906537c9b898ea528ce48adf88.png
          /config/secrets.yml
          /api/health
          /swagger/index.html
        ].each do |path|
          get path
          expect(response).to have_http_status(:not_found)
        end

        expect(response.headers["Cache-Control"]).to be_nil
        get "/javascripts/application.js"
        expect(response).to have_http_status(:not_found)
        expect(response.headers["Cache-Control"]).to include("public", "max-age=86400")

        # In test mode Propshaft::Server intercepts /assets/* before the router; in production it is disabled
        # and nonexistent legacy assets fall through to the routes.rb short-circuit.
        %w[
          /assets/application-7941238973273d25b4187dcef435ea60c803cc1a3a1c475bbfa0615de205ce1e.js
          /assets/application-7941238973273d25b4187dcef435ea60c803cc1a3a1c475bbfa0615de205ce1e.js.map
          /assets/vim_golf_logo-b6604c97f67ed10c1cc5fd8badf7d8fd4fccdd906537c9b898ea528ce48adf88.png
        ].each do |path|
          status, headers, _body = Rails.application.routes.call(Rack::MockRequest.env_for(path))
          expect(status).to eq(404)
          expect(headers["cache-control"]).to include("public", "max-age=86400")
        end

        _status, headers, _body = Rails.application.routes.call(Rack::MockRequest.env_for("/assets/application-a512b002.js"))
        expect(headers["x-cascade"]).to eq("pass")
      ensure
        ActiveSupport::Notifications.unsubscribe(sub)
      end

      expect(queries).to be_empty

      get profile_path(user.id, user.nickname)
      expect(response).to have_http_status(:ok)
    end
  end
end
