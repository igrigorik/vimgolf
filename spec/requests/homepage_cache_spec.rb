require "spec_helper"

describe "Anonymous homepage edge caching", type: :request do
  include OmniAuthHelper

  around do |example|
    orig = ActionController::Base.allow_forgery_protection
    ActionController::Base.allow_forgery_protection = true
    example.run
  ensure
    ActionController::Base.allow_forgery_protection = orig
  end

  it "emits public Cache-Control without Set-Cookie or CSRF meta tag when logged out" do
    create(:challenge, title: "Cached Challenge")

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

  it "keeps homepage private with CSRF meta tags when signed in" do
    mock_omni_auth_github
    post "/auth/github/callback"

    get root_path
    expect(response).to have_http_status(:ok)
    expect(response.headers["Cache-Control"]).not_to include("public")
    expect(response.headers["Cache-Control"]).not_to include("s-maxage")
    expect(response.body).to include('name="csrf-token"')
    expect(response.body).to include('id="vimgolf-api-key"')
  end

  it "keeps homepage private when a flash notice is displayed" do
    allow_any_instance_of(MainController).to receive(:flash).and_return(
      ActionDispatch::Flash::FlashHash.new(notice: "Your VimGolf account has been deleted.")
    )

    get root_path
    expect(response).to have_http_status(:ok)
    expect(response.headers["Cache-Control"]).not_to include("public")
    expect(response.headers["Cache-Control"]).not_to include("s-maxage")
    expect(response.body).to include("Your VimGolf account has been deleted.")
  end
end
