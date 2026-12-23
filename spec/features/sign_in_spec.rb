require "spec_helper"

feature "Sign In" do
  include OmniAuthHelper

  before(:each) do
    mock_omni_auth
    mock_omni_auth_github
  end

  context "as a first-time user" do
    scenario "with Twitter" do
      visit root_path
      click_link "Sign in"

      expect(current_path).to eq(login_path)
      expect(page).to have_button("Login via Twitter")
      expect(page).to have_button("Login via GitHub")

      click_button "Login via Twitter"

      expect(current_path).to eq(root_path)
      expect(page).to have_text "Welcome @the science guy"
    end

    scenario "with GitHub" do
      visit root_path
      click_link "Sign in"

      expect(current_path).to eq(login_path)
      click_button "Login via GitHub"

      expect(current_path).to eq(root_path)
      expect(page).to have_text "Welcome @the god coder"
    end
  end

  context "as an existing user" do
    scenario "with legacy twitter provider signing in via twitter2" do
      user = User.create!(
        nickname: "foo",
        name: "bar",
        uid: 123545,
        image: "foo",
        provider: "twitter"
      )

      visit root_path
      click_link "Sign in"
      click_button "Login via Twitter"

      expect(current_path).to eq(root_path)
      expect(page).to have_text "Welcome @the science guy"
      expect(user.reload.name).to eq("bill nye")
      expect(User.count).to eq(1)
    end

    scenario "with GitHub" do
      user = User.create!(
        nickname: "foo",
        name: "bar",
        uid: 521343,
        image: "foo",
        provider: "github"
      )

      visit root_path
      click_link "Sign in"
      click_button "Login via GitHub"

      expect(current_path).to eq(root_path)
      expect(page).to have_text "Welcome @the god coder"
      expect(user.reload.name).to eq("Linus Torvalds")
      expect(User.count).to eq(1)
    end

    scenario "can sign out via DELETE button" do
      visit root_path
      click_link "Sign in"
      click_button "Login via GitHub"
      expect(page).to have_button("Sign out")

      click_button "Sign out"
      expect(current_path).to eq(root_path)
      expect(page).to have_link("Sign in")
    end
  end
end
