require "spec_helper"

describe Challenge::PlayerSolutions do
  describe "All submissions by testuser" do
    let(:user1) { create(:user) }
    let(:user2) { create(:user) }
    let(:user3) { create(:user) }
    let(:user4) { create(:user) }
    let(:user5) { create(:user) }
    let(:challenge) { create(:challenge, user: user3) }

    before do
      challenge.entries << build(:entry, user: user1, score: 52, created_at: Time.utc(2018, 3, 27))
      challenge.entries << build(:entry, user: user5, score: 51, created_at: Time.utc(2018, 3, 28))
      challenge.entries << build(:entry, user: user2, score: 49, created_at: Time.utc(2018, 3, 29))
      challenge.entries << build(:entry, user: user3, score: 45, created_at: Time.utc(2018, 3, 30))
      challenge.entries << build(:entry, user: user1, score: 44, created_at: Time.utc(2018, 4, 1))
      challenge.entries << build(:entry, user: user4, score: 40, created_at: Time.utc(2018, 4, 2))
      challenge.entries << build(:entry, user: user2, score: 38, created_at: Time.utc(2018, 4, 3))
      challenge.entries << build(:entry, user: user2, score: 37, created_at: Time.utc(2018, 4, 4))
      challenge.entries << build(:entry, user: user3, score: 32, created_at: Time.utc(2018, 4, 5))
      challenge.entries << build(:entry, user: user1, score: 29, created_at: Time.utc(2018, 4, 6))
      challenge.entries << build(:entry, user: user4, score: 27, created_at: Time.utc(2018, 4, 7))
      challenge.entries << build(:entry, user: user3, score: 22, created_at: Time.utc(2018, 4, 11))
      challenge.reload
    end

    it "shows all submissions by the user itself with exact #n and #>n ranks" do
      result = []
      Challenge::PlayerSolutions.new(challenge, user1, user1).each { |e| result.push(e) }

      expect(result[0].user).to eq(user1)
      expect(result[0].score).to eq(29)
      expect(result[0].position).to eq(3)

      expect(result[1].user).to eq(user1)
      expect(result[1].score).to eq(44)
      expect(result[1].position).to eq(">4")

      expect(result[2].user).to eq(user1)
      expect(result[2].score).to eq(52)
      expect(result[2].position).to eq(">5")
    end

    it "only shows submissions allowed by viewer score" do
      result = []
      Challenge::PlayerSolutions.new(challenge, user5, user1).each { |e| result.push(e) }

      expect(result.size).to eq(1)
      expect(result[0].score).to eq(52)
      expect(result[0].position).to eq(">5")
    end

    it "shows correct number of remaining entries" do
      spu = Challenge::PlayerSolutions.new(challenge, user5, user1)
      expect(spu.count_remaining).to eq(2)
      expect(spu.empty?).to be false
      expect(spu.highlight_owner?).to be false
      expect(spu.count_uniq_users).to eq(5)
    end
  end
end
