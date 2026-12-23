require "spec_helper"

describe Challenge::Solutions do
  let(:golfer) { create(:user) }
  let(:owner) { create(:user) }
  let(:challenge) { create(:challenge, user: owner) }

  describe "#creator?" do
    it "returns true for challenge owner" do
      expect(Challenge::Solutions.new(challenge, owner, 1).creator?).to be true
    end

    it "returns false for another golfer" do
      expect(Challenge::Solutions.new(challenge, golfer, 1).creator?).to be false
    end
  end

  describe "empty challenge" do
    it "returns 0 counts and empty entries without nil-range leak" do
      solutions = Challenge::Solutions.new(challenge.reload, nil, 1)
      expect(solutions.visible_score).to be_nil
      expect(solutions.count_remaining).to eq(0)
      expect(solutions.count_displayed).to eq(0)
      expect(solutions.entries).to eq([])
    end
  end

  describe "visibility and ties" do
    let(:user_a) { create(:user) }
    let(:user_b) { create(:user) }
    let(:user_c) { create(:user) }

    before do
      challenge.entries << build(:entry, user: user_a, score: 1, created_at: Time.utc(2018, 3, 28))
      challenge.entries << build(:entry, user: user_a, score: 2, created_at: Time.utc(2018, 4, 30))
      challenge.entries << build(:entry, user: user_b, score: 2, created_at: Time.utc(2018, 3, 28))
      challenge.entries << build(:entry, user: user_b, score: 9, created_at: Time.utc(2018, 4, 30))
      challenge.entries << build(:entry, user: user_c, score: 10, created_at: Time.utc(2018, 3, 28))
      challenge.reload
    end

    it "shows only worst visible best=true score to logged-out visitors" do
      solutions = Challenge::Solutions.new(challenge, nil, 1)
      expect(solutions.visible_score).to eq(10)
      expect(solutions.count_remaining).to eq(2)
      expect(solutions.count_displayed).to eq(1)
    end

    it "unlocks the next rung below the viewer's best score" do
      solutions = Challenge::Solutions.new(challenge, user_c, 1)
      expect(solutions.visible_score).to eq(2)
      expect(solutions.count_remaining).to eq(1)
      expect(solutions.count_displayed).to eq(2)
    end

    it "unlocks everything when viewer holds the best score" do
      solutions = Challenge::Solutions.new(challenge, user_a, 1)
      expect(solutions.visible_score).to eq(0)
      expect(solutions.count_remaining).to eq(0)
      expect(solutions.count_displayed).to eq(3)
    end
  end
end
