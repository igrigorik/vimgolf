require "securerandom"

class User < ApplicationRecord
  PROFILE_PER_PAGE = 20

  validates :provider, presence: true
  validates :nickname, presence: true
  validates :name, presence: true
  validates :uid, numericality: true

  DELETED_PLACEHOLDER_PROVIDER = "system".freeze
  DELETED_PLACEHOLDER_UID = 0
  DELETED_PLACEHOLDER_NICKNAME = "deleted".freeze

  has_many :challenges
  has_many :entries
  has_many :comments

  attribute :key, :string, default: -> { SecureRandom.hex }
  normalizes :provider, with: ->(p) { normalize_provider(p) }

  before_destroy :cleanup_account_dependencies

  def self.deleted_placeholder!
    where(provider: DELETED_PLACEHOLDER_PROVIDER, uid: DELETED_PLACEHOLDER_UID).order(:id).first ||
      create!(
        provider: DELETED_PLACEHOLDER_PROVIDER,
        uid: DELETED_PLACEHOLDER_UID,
        nickname: DELETED_PLACEHOLDER_NICKNAME,
        name: "Deleted Golfer"
      )
  end

  def system_deleted_account?
    provider == DELETED_PLACEHOLDER_PROVIDER && uid == DELETED_PLACEHOLDER_UID
  end

  def self.normalize_provider(provider)
    p = provider.to_s.strip.downcase
    p == "twitter2" ? "twitter" : p
  end

  def self.from_omniauth(auth)
    provider = normalize_provider(auth["provider"])
    uid = auth["uid"].to_i
    info = auth["info"] || {}
    nickname = info["nickname"].presence || info["name"].presence || "golfer_#{uid}"
    name = info["name"].presence || nickname
    image = info["image"].presence || "identicon"

    attrs = {
      provider: provider,
      uid: uid,
      nickname: nickname,
      name: name,
      location: info["location"],
      image: image,
      description: info["description"]
    }

    user = where(provider: provider, uid: uid).order(:id).first
    if user
      user.update!(attrs)
      user
    else
      create!(attrs)
    end
  end

  def self.find_by_username(username)
    return nil if username.blank?

    str = username.to_s
    exact_sql = "CASE WHEN nickname = #{connection.quote(str)} THEN 0 ELSE 1 END, id ASC"
    where("lower(nickname) = lower(?)", str)
      .order(Arel.sql(exact_sql))
      .first
  end

  def self.moderators
    where("lower(nickname) IN (?)", ADMINS.map(&:downcase)).order(:id)
  end

  def admin?
    ADMINS.include?(nickname.to_s.downcase)
  end

  def regenerate_key!
    new_key = loop do
      candidate = SecureRandom.hex
      break candidate if candidate != key && !self.class.exists?(key: candidate)
    end
    update!(key: new_key)
    new_key
  end

  def played_challenges_count
    entries.where(best: true).count
  end

  # O(page_size) query walking the partial index (user_id, challenge_id) WHERE best = true
  # backwards and computing position + attempts_count only for the current page.
  def played_challenges(page: 1, per_page: PROFILE_PER_PAGE)
    page_num = [page.to_i, 1].max
    offset = (page_num - 1) * per_page

    sql = self.class.sanitize_sql_array([<<~SQL.squish, id, per_page, offset])
      SELECT page.*,
        (
          SELECT COUNT(*) + 1
          FROM entries b
          WHERE b.challenge_id = page.challenge_id
            AND b.best = TRUE
            AND (b.score, b.created_at, b.id) < (page.score, page.created_at, page.id)
        ) AS position,
        (
          SELECT COUNT(*)
          FROM entries a
          WHERE a.challenge_id = page.challenge_id
            AND a.user_id = page.user_id
        ) AS attempts_count
      FROM (
        SELECT id, score, user_id, challenge_id, created_at
        FROM entries
        WHERE user_id = ? AND best = TRUE
        ORDER BY challenge_id DESC
        LIMIT ? OFFSET ?
      ) page
      ORDER BY page.challenge_id DESC
    SQL

    rows = Entry.find_by_sql(sql)
    if rows.any?
      challenge_scope = Challenge.select(
        :id, :title, :description, :legacy_urlkey, :user_id,
        :entries_count, :users_count, :best_score, :worst_score,
        :created_at, :updated_at
      )
      ActiveRecord::Associations::Preloader.new(
        records: rows,
        associations: :challenge,
        scope: challenge_scope
      ).call
    end
    rows
  end

  private

  def cleanup_account_dependencies
    throw(:abort) if system_deleted_account?

    # 1. Remove comments authored by this user and recount comments_count on surviving entries.
    commented_entry_ids = Comment.where(user_id: id).distinct.pluck(:entry_id)
    if commented_entry_ids.any?
      Comment.where(user_id: id).delete_all
      surviving_entry_ids = Entry.where(id: commented_entry_ids).where.not(user_id: id).pluck(:id)
      if surviving_entry_ids.any?
        now = Time.current
        recount_sql = self.class.sanitize_sql_array([<<~SQL.squish, now, surviving_entry_ids])
          UPDATE entries
          SET comments_count = (
            SELECT COUNT(*) FROM comments WHERE comments.entry_id = entries.id
          ),
          updated_at = ?
          WHERE id IN (?)
        SQL
        self.class.connection.execute(recount_sql)
        touched_challenge_ids = Entry.where(id: surviving_entry_ids).distinct.pluck(:challenge_id)
        Challenge.where(id: touched_challenge_ids).update_all(updated_at: now) if touched_challenge_ids.any?
      end
    end

    # 2. Remove entries (and comments on those entries) authored by this user and reconcile challenges.
    affected_challenge_ids = Entry.where(user_id: id).distinct.order(:challenge_id).pluck(:challenge_id)
    if affected_challenge_ids.any?
      # Lock surviving challenges in ascending id order to prevent deadlocks.
      locked_ids = Challenge.where(id: affected_challenge_ids).order(:id).lock(true).pluck(:id)
      Comment.where(entry_id: Entry.where(user_id: id).select(:id)).delete_all
      Entry.where(user_id: id).delete_all
      locked_ids.each do |cid|
        Challenge.reconcile_after_entry_change!(cid, id)
      end
    end

    # 3. Preserve community challenges that still have other players' entries under @deleted;
    #    destroy empty/solo challenges owned by this user.
    owned_challenge_ids = Challenge.where(user_id: id).order(:id).pluck(:id)
    return if owned_challenge_ids.empty?

    shared_ids = Entry.where(challenge_id: owned_challenge_ids).distinct.pluck(:challenge_id)
    solo_ids = owned_challenge_ids - shared_ids
    if shared_ids.any?
      placeholder = self.class.deleted_placeholder!
      Challenge.where(id: shared_ids).update_all(user_id: placeholder.id, updated_at: Time.current)
    end
    Challenge.where(id: solo_ids).find_each(&:destroy!) if solo_ids.any?
  end
end
