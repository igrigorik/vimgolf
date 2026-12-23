require "spec_helper"

feature "Entries for Challenges" do
  include OmniAuthHelper

  before(:each) do
    owner = User.create!(
      name: "bill nye",
      nickname: "the science guy",
      provider: "twitter",
      image: "foo.jpg",
      uid: 123545
    )

    Challenge.create!(
      title: "test",
      description: "test",
      input: "a",
      input_type: "txt",
      output: "b",
      output_type: "txt",
      diff: "c",
      user: owner
    )
  end

  context "Entry exists on a Challenge, user is the owner" do
    before(:example) do
      mock_omni_auth

      entry = Entry.new(
        script: "ddZZ",
        score: VimGolf::Keylog.new("ddZZ").score,
        created_at: Time.now.utc,
        user: User.last
      )

      challenge = Challenge.first
      challenge.entries << entry
    end

    scenario "can comment on an entry", js: true do
      visit root_path
      click_link "Sign in"
      click_button "Login via Twitter"
      click_link "test"
      click_link "Comment / Edit"
      fill_in "comment_text", with: "test comment"
      expect do
        click_button "Comment"
        expect(page).to have_css ".comment", text: "the science guy: test comment"
        expect(page).to have_text "1 comment"
      end.to change { Challenge.first.entries.first.comments.count }.from(0).to(1)
    end

    scenario "can delete an entry", js: true do
      visit root_path
      click_link "Sign in"
      click_button "Login via Twitter"
      click_link "test"
      click_link "Comment / Edit"
      expect do
        click_button "Delete Entry"
        expect(page).to have_text "0 entries"
      end.to change { Challenge.first.entries.count }.from(1).to(0)
    end
  end

  context "Entry exists on a Challenge created by another golfer, viewer is challenge owner" do
    let(:golfer) { create(:user) }
    let(:entry) { build(:entry, user: golfer) }

    before(:example) do
      mock_omni_auth
      Challenge.first.entries << entry
    end

    scenario "owner can delete every entry", js: true do
      visit root_path
      click_link "Sign in"
      click_button "Login via Twitter"
      click_link "test"
      click_link "Comment / Edit"
      expect do
        click_button "Delete Entry"
        expect(page).to have_text "0 entries"
      end.to change { Challenge.first.entries.count }.from(1).to(0)
    end
  end

  context "Entry exists on a Challenge, user is a participator" do
    before(:example) do
      mock_omni_auth_participator

      participator = User.create!(
        name: "zelda",
        nickname: "Z",
        provider: "twitter",
        image: "foo.jpg",
        uid: 1235456
      )

      entry = Entry.new(
        script: "ddZZ",
        score: VimGolf::Keylog.new("ddZZ").score,
        created_at: Time.now.utc,
        user_id: participator.id
      )

      Challenge.first.entries << entry
    end

    scenario "can comment on an entry", js: true do
      visit root_path
      click_link "Sign in"
      click_button "Login via Twitter"
      click_link "test"
      click_link "Comment / Edit"
      fill_in "comment_text", with: "test comment participator"
      expect do
        click_button "Comment"
        expect(page).to have_css ".comment", text: "Z: test comment participator"
        expect(page).to have_text "1 comment"
      end.to change { Challenge.first.entries.first.comments.count }.from(0).to(1)
    end

    scenario "can delete own entry", js: true do
      visit root_path
      click_link "Sign in"
      click_button "Login via Twitter"
      click_link "test"
      click_link "Comment / Edit"
      expect do
        click_button "Delete Entry"
        expect(page).to have_text "0 entries"
      end.to change { Challenge.first.entries.count }.from(1).to(0)
    end
  end
end
