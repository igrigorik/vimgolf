class Comment < ApplicationRecord
  belongs_to :user
  belongs_to :entry, counter_cache: true, touch: true, inverse_of: :comments

  validates :comment, presence: true, length: { minimum: 1 }

  after_commit :touch_challenge

  def nickname
    user.nickname
  end

  private

  def touch_challenge
    Challenge.where(id: entry&.challenge_id).update_all(updated_at: Time.current) if entry&.challenge_id
  end
end
