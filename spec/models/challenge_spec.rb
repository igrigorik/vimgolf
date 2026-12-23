require "spec_helper"

describe Challenge do
  describe "Validations" do
    it { is_expected.to validate_presence_of(:title) }
    it { is_expected.to validate_presence_of(:description) }

    it { is_expected.to validate_length_of(:input) }
    it { is_expected.to validate_length_of(:output) }
    it { is_expected.to validate_length_of(:diff) }
  end

  describe ".find_by_urlkey" do
    let(:challenge) { create(:challenge) }

    it "finds new-style 9v0 urlkeys" do
      expect(Challenge.find_by_urlkey(challenge.urlkey)).to eq(challenge)
    end

    it "finds legacy 24-hex urlkeys" do
      legacy = create(:challenge, legacy_urlkey: "4d19832d8ae121365c00000b")
      expect(Challenge.find_by_urlkey("4d19832d8ae121365c00000b")).to eq(legacy)
    end

    it "returns nil for non-string, wrong-length, or nonexistent urlkeys without raising" do
      expect(Challenge.find_by_urlkey(1)).to be_nil
      expect(Challenge.find_by_urlkey(nil)).to be_nil
      expect(Challenge.find_by_urlkey("short")).to be_nil
      expect(Challenge.find_by_urlkey("9v0" + "f" * 21)).to be_nil
      expect(Challenge.find_by_urlkey("zzzzzzzzzzzzzzzzzzzzzzzz")).to be_nil
    end
  end

  describe "#participator?" do
    let(:owner) { create(:user) }
    let(:challenge) { create(:challenge, user: owner) }

    it "returns true for the challenge owner" do
      expect(challenge.participator?(owner)).to be true
    end

    it "returns true when user has an entry in challenge" do
      participant = create(:user)
      challenge.entries << build(:entry, user: participant)
      expect(challenge.participator?(participant)).to be true
    end

    it "returns true when user is admin" do
      admin = create(:user, nickname: "igrigorik")
      expect(challenge.participator?(admin)).to be true
    end
  end

  describe "#top_entries" do
    let(:user) { create(:user) }
    let(:challenge) { create(:challenge, user: user) }
    let(:participant) { create(:user) }
    let(:best_entry) { build(:entry, user: participant, score: 1, created_at: Time.utc(2020, 1, 2)) }
    let(:another_entry) { build(:entry, user: user, score: 1, created_at: Time.utc(2020, 1, 3)) }

    before do
      challenge.entries << build(:entry, user: participant, score: 10, created_at: Time.utc(2020, 1, 1))
      challenge.entries << best_entry
      challenge.entries << another_entry
    end

    it "returns the single best entry per user ordered by score, created_at, id" do
      expect(challenge.top_entries.to_a).to eq([best_entry, another_entry])
    end
  end
end
