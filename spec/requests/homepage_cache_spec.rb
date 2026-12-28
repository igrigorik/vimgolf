require "spec_helper"

describe "Anonymous homepage edge caching", type: :request do
  include OmniAuthHelper

  def with_forgery_protection
    orig = ActionController::Base.allow_forgery_protection
    ActionController::Base.allow_forgery_protection = true
    yield
  ensure
    ActionController::Base.allow_forgery_protection = orig
  end

  it "emits public Cache-Control without Set-Cookie or CSRF meta tag when logged out" do
    create(:challenge, title: "Cached Challenge")

    with_forgery_protection do
      get root_path
      expect(response).to have_http_status(:ok)
      expect(response.headers["Cache-Control"]).to include("public", "max-age=60", "s-maxage=300")
      expect(response.headers["Set-Cookie"]).to be_nil
      expect(response.body).not_to include('name="csrf-token"')

      get root_path(sort: "popular")
      expect(response).to have_http_status(:ok)
      expect(response.headers["Cache-Control"]).to include("public", "max-age=60", "s-maxage=300")
      expect(response.headers["Set-Cookie"]).to be_nil
      expect(response.body).not_to include('name="csrf-token"')
    end
  end

  it "keeps homepage private with CSRF meta tags when signed in" do
    mock_omni_auth_github
    post "/auth/github/callback"
    expect(response).to redirect_to(root_url)

    with_forgery_protection do
      # First request carries the "Signed in" flash notice; second has empty flash.
      2.times do
        get root_path
        expect(response).to have_http_status(:ok)
        expect(response.headers["Cache-Control"]).not_to include("public")
        expect(response.headers["Cache-Control"]).not_to include("s-maxage")
        expect(response.body).to include('name="csrf-token"')
        expect(response.body).to include('id="vimgolf-api-key"')
      end
    end
  end

  it "keeps homepage private when a flash notice is displayed" do
    allow_any_instance_of(MainController).to receive(:flash).and_return(
      ActionDispatch::Flash::FlashHash.new(notice: "Your VimGolf account has been deleted.")
    )

    with_forgery_protection do
      get root_path
      expect(response).to have_http_status(:ok)
      expect(response.headers["Cache-Control"]).not_to include("public")
      expect(response.headers["Cache-Control"]).not_to include("s-maxage")
      expect(response.body).to include("Your VimGolf account has been deleted.")
    end
  end
end
