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
end
