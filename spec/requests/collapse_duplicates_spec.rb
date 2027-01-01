require "spec_helper"

describe "Collapsing duplicate answers (#385)", type: :request do
  let(:owner) { create(:user, nickname: "chal_owner") }
  let(:challenge) { create(:challenge, user: owner) }
  let(:pioneer_user) { create(:user, name: "Marco", nickname: "mhinz") }
  let(:dup_user_1) { create(:user, name: "Asmund", nickname: "herrasbe") }
  let(:dup_user_2) { create(:user, name: "Justin", nickname: "justinjaffray") }

  before do
    @pioneer = create(:entry, challenge: challenge, user: pioneer_user, script: "ddZZ", score: 4, created_at: Time.utc(2020, 1, 1))
    @dup1 = create(:entry, challenge: challenge, user: dup_user_1, script: "ddZZ", score: 4, created_at: Time.utc(2020, 1, 2))
    @dup2 = create(:entry, challenge: challenge, user: dup_user_2, script: "ddZZ", score: 4, created_at: Time.utc(2020, 1, 3))
    challenge.reload
  end

  def sign_in_as(user)
    OmniAuth.config.test_mode = true
    OmniAuth.config.mock_auth[:github] = OmniAuth::AuthHash.new(
      provider: user.provider,
      uid: user.uid.to_s,
      info: {
        nickname: user.nickname,
        name: user.name,
        image: user.image,
        description: user.description
      },
      extra: { raw_info: { location: user.location } }
    )
    post "/auth/github/callback"
  end

  after do
    OmniAuth.config.test_mode = false
  end

  it "folds duplicate entries under the pioneer with Option A copy for logged-out visitors" do
    get challenge_path(challenge.urlkey)
    expect(response).to have_http_status(:ok)
    expect(response.body).to include("2 other users had the same solution")
    expect(response.body).to include("show all")
    expect(response.body).to include(%(id="dups-#{@pioneer.id}" class="duplicates-drawer" style="display:none"))
    expect(response.body).not_to include("duplicate-own-preview")
  end

  it "shows duplicate comment badge and comment text inside the drawer" do
    @dup1.comments.create!(user: dup_user_1, comment: "neat shortcut note")
    get challenge_path(challenge.urlkey)
    expect(response.body).to include("1 comment")
    expect(response.body).to include("neat shortcut note")
    expect(response.body).to include("duplicate-badge-comment")
  end

  it "keeps the signed-in viewer's own duplicate visible as a preview in the fold without repeating it in the drawer" do
    sign_in_as(dup_user_2)
    get challenge_path(challenge.urlkey)
    expect(response).to have_http_status(:ok)
    expect(response.body).to include("2 other users had the same solution")
    expect(response.body).to include("duplicate-own-preview")
    expect(response.body).to include("your best &middot; matches #1")
    expect(response.body).to include(delete_entry_path(challenge.urlkey, @dup2.id))
    expect(response.body).to include("show all")

    drawer_section = response.body.split(%(id="dups-#{@pioneer.id}")).last
    expect(drawer_section).to include(%(data-entry-id="#{@dup1.id}"))
    expect(drawer_section).not_to include(%(data-entry-id="#{@dup2.id}"))
    expect(drawer_section).to include(%(data-toggle-duplicate-actions="#{@dup1.id}"))
    expect(drawer_section).to include(%(data-comment-url="#{comment_entry_path(challenge.urlkey, @dup1.id)}"))
    expect(drawer_section).not_to include("<form")
    expect(drawer_section).not_to include("authenticity_token")
  end

  it "omits redundant show all link when viewer owns the only duplicate" do
    @dup1.destroy!
    challenge.reload
    sign_in_as(dup_user_2)

    get challenge_path(challenge.urlkey)
    expect(response).to have_http_status(:ok)
    expect(response.body).to include("1 other user had the same solution")
    expect(response.body).to include("duplicate-own-preview")
    expect(response.body).not_to include("show all")
    expect(response.body).not_to include("duplicates-drawer")
  end

  it "stores raw binary script_sha256 on create and refreshes it when script changes" do
    entry = create(:entry, challenge: challenge, user: create(:user), script: "\x1bZZ".b, score: 3)
    expect(entry.reload.script_sha256).to eq(Digest::SHA256.digest("\x1bZZ".b))

    entry.update!(script: "ddZZ")
    expect(entry.reload.script_sha256).to eq(Digest::SHA256.digest("ddZZ".b))
  end

  it "keeps identical scripts at different scores and distinct scripts at the same score in separate groups" do
    same_score_diff_script = create(:entry, challenge: challenge, user: create(:user), script: "xxZZ", score: 4, created_at: Time.utc(2020, 1, 4))
    diff_score_same_script = create(:entry, challenge: challenge, user: create(:user), script: "ddZZ", score: 5, created_at: Time.utc(2020, 1, 5))
    challenge.reload

    solutions = Challenge::Solutions.new(challenge, owner)
    groups = solutions.page_groups.map { |g| [g.pioneer.id, g.duplicates.map(&:id)] }

    expect(groups).to eq([
      [@pioneer.id, [@dup1.id, @dup2.id]],
      [same_score_diff_script.id, []],
      [diff_score_same_script.id, []]
    ])
  end
end
