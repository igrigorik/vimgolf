require "spec_helper"

describe "POST /entry" do
  let(:challenge) do
    create(:challenge, title: "foo", description: "bar", input: "aa", output: "bb", diff: "aabb")
  end
  let(:user) do
    User.create!(name: "bill nye", image: "foo", uid: 1, provider: "github", nickname: "the science guy")
  end

  it "creates an entry with a valid api key and valid challenge id (JSON)" do
    body = { entry: "aa", challenge_id: challenge.urlkey, apikey: user.key }.to_json

    post("/entry", params: body, headers: json_headers)

    entries = challenge.reload.entries
    expect(response).to have_http_status(:ok)
    expect(json_response[:status]).to eq("ok")
    expect(entries.count).to eq(1)
    expect(entries.first.script).to eq("aa")
    expect(entries.first.score).to eq(2)
    expect(entries.first.best).to be true
    expect(entries.first.user).to eq(user)
    expect(challenge.entries_count).to eq(1)
    expect(challenge.users_count).to eq(1)
    expect(challenge.best_score).to eq(2)
    expect(challenge.worst_score).to eq(2)
  end

  it "accepts binary non-UTF-8 form-urlencoded CLI uploads without CSRF token" do
    fixture_bytes = File.binread(Rails.root.join("spec/lib/fixtures/4d19832d8ae121365c00000b.log"))
    expect(fixture_bytes.dup.force_encoding(Encoding::UTF_8).valid_encoding?).to be false

    form_body = URI.encode_www_form(
      "challenge_id" => challenge.urlkey,
      "apikey" => user.key,
      "entry" => fixture_bytes
    )

    post(
      "/entry.json",
      params: form_body,
      headers: {
        "CONTENT_TYPE" => "application/x-www-form-urlencoded",
        "HTTP_ACCEPT" => "application/json"
      }
    )

    expect(response).to have_http_status(:ok)
    expect(json_response[:status]).to eq("ok")
    saved = challenge.reload.entries.first
    expect(saved.script.b).to eq(fixture_bytes.b)
    expect(saved.score).to eq(VimGolf::Keylog.new(fixture_bytes).score)
    expect(saved.best).to be true
  end

  it "rejects entries consisting solely of ignored GVIM focus bytes" do
    focus_only = "\x80\xfd\x61\x80\xfd\x62".b
    form_body = URI.encode_www_form(
      "challenge_id" => challenge.urlkey,
      "apikey" => user.key,
      "entry" => focus_only
    )

    post(
      "/entry.json",
      params: form_body,
      headers: {
        "CONTENT_TYPE" => "application/x-www-form-urlencoded",
        "HTTP_ACCEPT" => "application/json"
      }
    )

    expect(response).to have_http_status(:bad_request)
    expect(json_response[:status]).to eq("failed")
    expect(json_response[:error]).to include("Entry cannot be empty")
    expect(challenge.reload.entries.count).to eq(0)
  end

  it "returns valid JSON even without Accept: application/json" do
    body = { entry: "aa", challenge_id: challenge.urlkey, apikey: user.key }.to_json
    post("/entry", params: body, headers: { "CONTENT_TYPE" => "application/json" })

    expect(response).to have_http_status(:ok)
    expect(json_response[:status]).to eq("ok")
  end

  it "fails for an invalid challenge id" do
    body = { entry: "foo", challenge_id: challenge.urlkey.reverse, apikey: user.key }.to_json
    post("/entry", params: body, headers: json_headers)

    expect(response).to have_http_status(:bad_request)
    expect(json_response[:status]).to eq("failed")
    expect(json_response[:error]).to eq("Challenge not found")
  end

  it "fails with an invalid api key" do
    body = { entry: "foo", challenge_id: challenge.urlkey, apikey: user.key.reverse }.to_json
    post("/entry", params: body, headers: json_headers)

    expect(response).to have_http_status(:bad_request)
    expect(json_response[:status]).to eq("failed")
    expect(json_response[:error]).to include("Invalid VimGolf API key")
  end

  it "fails with the deleted sentinel api key" do
    sentinel = User.deleted_placeholder!
    body = { entry: "foo", challenge_id: challenge.urlkey, apikey: sentinel.key }.to_json
    post("/entry", params: body, headers: json_headers)

    expect(response).to have_http_status(:bad_request)
    expect(json_response[:status]).to eq("failed")
    expect(json_response[:error]).to include("Invalid VimGolf API key")
  end

  it "fails with an empty api key" do
    body = { entry: "foobar", challenge_id: challenge.urlkey, apikey: "" }.to_json
    post("/entry", params: body, headers: json_headers)

    expect(response).to have_http_status(:bad_request)
    expect(json_response[:status]).to eq("failed")
    expect(json_response[:error]).to include("Missing VimGolf API key")
  end

  it "fails with a missing challenge id" do
    body = { entry: "foobar" }.to_json
    post("/entry", params: body, headers: json_headers)

    expect(response).to have_http_status(:bad_request)
    expect(json_response[:status]).to eq("failed")
    expect(json_response[:error]).to eq("Missing challenge ID")
  end

  it "fails when you're cheating" do
    body = { entry: "a" }.to_json
    post("/entry", params: body, headers: json_headers)

    expect(response).to have_http_status(:bad_request)
    expect(json_response[:status]).to eq("failed")
    expect(json_response[:error]).to eq("Invalid entry payload")
  end

  def json_response
    JSON.parse(response.body, symbolize_names: true)
  end

  def json_headers
    {
      "CONTENT_TYPE" => "application/json",
      "HTTP_ACCEPT" => "application/json"
    }
  end
end
