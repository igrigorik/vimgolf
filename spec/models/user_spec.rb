require "spec_helper"

describe User do
  describe "Validations" do
    it { should validate_numericality_of(:uid) }
    it { should validate_presence_of(:provider) }
    it { should validate_presence_of(:nickname) }
    it { should validate_presence_of(:name) }
  end

  describe "Provider normalization" do
    it "normalizes mixed-case and twitter2 providers" do
      u1 = create(:user, provider: "Github")
      u2 = create(:user, provider: "twitter2")
      expect(u1.provider).to eq("github")
      expect(u2.provider).to eq("twitter")
    end
  end

  describe "Default API key" do
    it "creates an API key automatically" do
      user = User.create!(
        provider: "github",
        uid: 1,
        nickname: "test_user",
        name: "Test User"
      )

      expect(user.key).not_to be_nil
      expect(user.key.length).to eq(32)
    end
  end

  describe "Associations" do
    it "references many challenges" do
      expect(described_class.reflect_on_association(:challenges).macro).to eq(:has_many)
    end
  end

  describe "#admin?" do
    it "returns true when nickname matches admin list (case-insensitive)" do
      expect(User.new(nickname: "Igrigorik").admin?).to be true
    end

    it "returns false when nickname is not in admin list" do
      expect(User.new(nickname: "nelsonsar").admin?).to be false
    end
  end
end
