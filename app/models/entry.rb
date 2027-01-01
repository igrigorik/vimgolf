require "digest"

class Entry < ApplicationRecord
  has_many :comments, dependent: :delete_all, inverse_of: :entry
  belongs_to :challenge, inverse_of: :entries
  belongs_to :user

  validate :validate_script

  before_save :set_script_sha256
  around_create :lock_challenge_and_reconcile_on_create
  around_destroy :lock_challenge_and_reconcile_on_destroy

  def self.any_owned_by?(current_user)
    current_user.present? && exists?(user_id: current_user.id)
  end

  def owned_by?(current_user)
    current_user && user_id == current_user.id
  end

  def keystrokes
    VimGolf::Keylog.new(script.to_s.b, created_at)
  end

  private

  def validate_script
    raw = script.to_s.b
    keylog = VimGolf::Keylog.new(raw).convert
    errors.add(:entry, "Entry cannot be empty") if keylog.empty?
    errors.add(:entry, "Entry is too large") if keylog.length > MAX_FILESIZE
  end

  def set_script_sha256
    return unless new_record? || will_save_change_to_script? || script_sha256.nil?

    self.script_sha256 = Digest::SHA256.digest(script.to_s.b)
  end

  # Acquire Challenge row lock BEFORE inserting into entries to guarantee strict
  # Challenge -> Entry lock ordering and avoid AB-BA deadlocks.
  def lock_challenge_and_reconcile_on_create
    Challenge.where(id: challenge_id).lock(true).pick(:id) if challenge_id
    yield
    Challenge.reconcile_after_entry_change!(challenge_id, user_id) if challenge_id && user_id
  end

  def lock_challenge_and_reconcile_on_destroy
    if destroyed_by_association && [Challenge, User].include?(destroyed_by_association.active_record)
      yield
      return
    end

    Challenge.where(id: challenge_id).lock(true).pick(:id) if challenge_id
    yield
    Challenge.reconcile_after_entry_change!(challenge_id, user_id) if challenge_id && user_id
  end
end
