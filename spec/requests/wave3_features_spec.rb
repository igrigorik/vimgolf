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
end
