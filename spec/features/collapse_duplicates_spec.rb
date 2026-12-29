require "spec_helper"

feature "Duplicate solution drawer interactions (#385)", js: true do
  let(:owner) { create(:user, nickname: "chal_owner") }
  let(:challenge) { create(:challenge, user: owner) }
  let(:pioneer_user) { create(:user, name: "Marco", nickname: "mhinz") }
  let(:dup_user) { create(:user, name: "Asmund", nickname: "herrasbe") }

  let!(:pioneer) { create(:entry, challenge: challenge, user: pioneer_user, script: "ddZZ", score: 4, created_at: Time.utc(2020, 1, 1)) }
  let!(:dup) { create(:entry, challenge: challenge, user: dup_user, script: "ddZZ", score: 4, created_at: Time.utc(2020, 1, 2)) }

  before { challenge.reload }

  scenario "toggling show all and hide all expands and collapses the drawer" do
    visit challenge_path(challenge.urlkey)

    expect(page).to have_text("1 other user had the same solution")
    expect(page).not_to have_css("#dups-#{pioneer.id}", visible: true)

    click_link "show all"
    expect(page).to have_css("#dups-#{pioneer.id}", visible: true)
    expect(page).to have_text("herrasbe")
    expect(page).to have_link("hide all")

    click_link "hide all"
    expect(page).not_to have_css("#dups-#{pioneer.id}", visible: true)
    expect(page).to have_link("show all")
  end

  scenario "clicking a collapsed duplicate's rank in the leaderboard auto-expands the drawer" do
    visit challenge_path(challenge.urlkey)

    expect(page).not_to have_css("#dups-#{pioneer.id}", visible: true)

    within("#content .grid_5") do
      click_link "#2"
    end

    expect(page).to have_css("#dups-#{pioneer.id}", visible: true)
    expect(page).to have_css(".duplicate-row[data-entry-id='#{dup.id}']", visible: true)
  end

  scenario "signed-in owner lazily opens actions to comment on and delete a collapsed duplicate" do
    OmniAuth.config.test_mode = true
    OmniAuth.config.mock_auth[:github] = OmniAuth::AuthHash.new(
      provider: owner.provider,
      uid: owner.uid.to_s,
      info: { nickname: owner.nickname, name: owner.name, image: nil }
    )

    orig_fp = ActionController::Base.allow_forgery_protection
    ActionController::Base.allow_forgery_protection = true
    begin
      visit "/login"
      click_button "Login via GitHub"
      visit challenge_path(challenge.urlkey)

      click_link "show all"
      within(".duplicate-row[data-entry-id='#{dup.id}']") do
        click_link "Comment / Edit"
        fill_in "comment[text]", with: "lazy drawer comment"
        click_button "Comment"
      end

      click_link "show all"
      expect(page).to have_text("lazy drawer comment")
      within(".duplicate-row[data-entry-id='#{dup.id}']") do
        click_link "Comment / Edit"
        click_button "Delete Entry"
      end

      expect(Entry.exists?(dup.id)).to be false
    ensure
      ActionController::Base.allow_forgery_protection = orig_fp
      OmniAuth.config.test_mode = false
    end
  end
end
