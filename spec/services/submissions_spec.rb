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

  describe "duplicate grouping (#385)" do
    let(:pioneer_user) { create(:user) }
    let(:dup_user_1) { create(:user) }
    let(:dup_user_2) { create(:user) }
    let(:other_user) { create(:user) }

    let!(:pioneer) { create(:entry, challenge: challenge, user: pioneer_user, script: "ddZZ", score: 4, created_at: Time.utc(2020, 1, 1)) }
    let!(:dup_1) { create(:entry, challenge: challenge, user: dup_user_1, script: "ddZZ", score: 4, created_at: Time.utc(2020, 1, 2)) }
    let!(:dup_2) { create(:entry, challenge: challenge, user: dup_user_2, script: "ddZZ", score: 4, created_at: Time.utc(2020, 1, 3)) }
    let!(:other) { create(:entry, challenge: challenge, user: other_user, script: "xZZ", score: 4, created_at: Time.utc(2020, 1, 4)) }

    before { challenge.reload }

    it "groups identical scripts under the earliest pioneer and preserves exact positions" do
      solutions = Challenge::Solutions.new(challenge, owner, 1)
      expect(solutions.groups_count).to eq(2)
      expect(solutions.count_displayed).to eq(4)

      groups = solutions.page_groups
      expect(groups.map { |g| g.pioneer.id }).to eq([pioneer.id, other.id])
      expect(groups.first.pioneer.position).to eq(1)
      expect(groups.first.duplicates.map(&:id)).to eq([dup_1.id, dup_2.id])
      expect(groups.first.duplicates.map(&:position)).to eq([2, 3])
      expect(groups.first.own_duplicate).to be_nil
      expect(groups.second.pioneer.position).to eq(4)
      expect(groups.second.duplicates).to eq([])
    end

    it "separates viewer's own duplicate out of hidden_duplicates" do
      solutions = Challenge::Solutions.new(challenge, dup_user_2, 1)
      group = solutions.page_groups.first
      expect(group.pioneer.id).to eq(pioneer.id)
      expect(group.own_duplicate.id).to eq(dup_2.id)
      expect(group.hidden_duplicates.map(&:id)).to eq([dup_1.id])
    end

    it "does not set own_duplicate when viewer owns the pioneer entry" do
      solutions = Challenge::Solutions.new(challenge, pioneer_user, 1)
      group = solutions.page_groups.first
      expect(group.pioneer.id).to eq(pioneer.id)
      expect(group.own_duplicate).to be_nil
      expect(group.hidden_duplicates.map(&:id)).to eq([dup_1.id, dup_2.id])
    end

    it "groups before paginating so distinct solutions do not repeat across pages" do
      stub_const("Challenge::Solutions::PER_PAGE", 1)
      page1 = Challenge::Solutions.new(challenge, owner, 1).page_groups
      page2 = Challenge::Solutions.new(challenge, owner, 2).page_groups

      expect(page1.map { |g| g.pioneer.id }).to eq([pioneer.id])
      expect(page1.first.duplicates.map(&:id)).to eq([dup_1.id, dup_2.id])
      expect(page2.map { |g| g.pioneer.id }).to eq([other.id])
    end
  end
end
