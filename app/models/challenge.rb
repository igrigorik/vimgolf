class Challenge < ApplicationRecord
  LIST_COLUMNS = [
    :id, :title, :description, :legacy_urlkey, :user_id,
    :entries_count, :users_count, :best_score, :worst_score,
    :created_at, :updated_at
  ].freeze

  belongs_to :user
  has_many :entries

  validates :title, presence: true
  validates :description, presence: true

  validates :input, length: { minimum: 1, maximum: MAX_FILESIZE }
  validates :output, length: { minimum: 1, maximum: MAX_FILESIZE }
  validates :diff, length: { minimum: 1, maximum: MAX_FILESIZE }

  before_destroy :delete_entries_and_comments_in_bulk

  scope :for_listing, -> { select(LIST_COLUMNS).order(created_at: :desc, id: :desc) }

  SORTS = %w[newest popular easiest hardest].freeze

  def self.sorted_for_listing(sort)
    case sort.to_s
    when "popular"
      for_listing.reorder(users_count: :desc, entries_count: :desc, id: :desc)
    when "easiest"
      for_listing.where.not(best_score: nil).reorder(best_score: :asc, users_count: :desc, id: :desc)
    when "hardest"
      for_listing.where.not(best_score: nil).reorder(best_score: :desc, users_count: :desc, id: :desc)
    else
      for_listing
    end
  end

  # Define a 'urlkey' that mimics MongoDB ids, for compatibility with challenge
  # URLs before the conversion from MongoDB.
  #
  # For existing challenges, use the legacy MongoDB id (imported into the
  # 'legacy_urlkey' column.)
  #
  # For new challenges, create a similar format, using the '9v0' prefix (so
  # they all sort later than the MongoDB ones), followed by hex encoding of
  # the timestamp of creation of the challenge (36-bit), then the ActiveRecord
  # id of the challenge (48-bit).
  def urlkey
    legacy_urlkey || format("9v0%09<timestamp>x%012<id>x", timestamp: created_at.to_i, id: id)
  end

  def self.find_by_urlkey(key)
    str = key.to_s
    return nil unless str.length == 24

    if str.start_with?("9v0")
      return nil unless str.match?(/\A9v0[0-9a-f]{21}\z/)

      challenge = find_by(id: str[12..23].to_i(16))
      return nil if challenge.nil? || challenge.legacy_urlkey || challenge.created_at.to_i != str[3..11].to_i(16)

      challenge
    else
      return nil unless str.match?(/\A[0-9a-f]{24}\z/i)

      find_by(legacy_urlkey: str)
    end
  end

  def self.find_by_urlkey!(key)
    find_by_urlkey(key) || raise(ActiveRecord::RecordNotFound, "Couldn't find Challenge with urlkey=#{key}")
  end

  # Reconcile entries.best for (challenge_id, user_id) and recompute denormalized
  # challenge stats. Caller MUST already hold a row lock on the challenge.
  def self.reconcile_after_entry_change!(challenge_id, user_id)
    winner_id = Entry.where(challenge_id: challenge_id, user_id: user_id)
                     .order(score: :asc, created_at: :asc, id: :asc)
                     .pick(:id)

    # Demote stale best=true rows FIRST to respect the unique partial index.
    stale_scope = Entry.where(challenge_id: challenge_id, user_id: user_id, best: true)
    stale_scope = stale_scope.where.not(id: winner_id) if winner_id
    stale_scope.update_all(best: false)

    Entry.where(id: winner_id, best: false).update_all(best: true) if winner_id

    stats_sql = sanitize_sql_array([<<~SQL.squish, challenge_id])
      SELECT COUNT(*),
             COUNT(CASE WHEN best = TRUE THEN 1 END),
             MIN(CASE WHEN best = TRUE THEN score END),
             MAX(CASE WHEN best = TRUE THEN score END)
      FROM entries
      WHERE challenge_id = ?
    SQL
    entries_count, users_count, best_score, worst_score = connection.select_rows(stats_sql).first

    # Use update_all so legacy challenges with NULL description/diff never fail validation.
    where(id: challenge_id).update_all(
      entries_count: entries_count.to_i,
      users_count: users_count.to_i,
      best_score: best_score,
      worst_score: worst_score,
      updated_at: Time.current
    )
  end

  def attach_uploaded_files(input_file:, output_file:, diff_file:)
    self.diff = read_upload(diff_file)
    if input_file.present?
      self.input = read_upload(input_file)
      self.input_type = uploaded_extension(input_file)
    end
    if output_file.present?
      self.output = read_upload(output_file)
      self.output_type = uploaded_extension(output_file)
    end
  end

  def to_param
    urlkey
  end

  def top_entries
    entries.where(best: true).order(score: :asc, created_at: :asc, id: :asc)
  end

  def best_player_score(player_id)
    entries.where(user_id: player_id, best: true).pick(:score)
  end

  def player_standing(player)
    return nil unless player

    sql = self.class.sanitize_sql_array([<<~SQL.squish, id, player.id])
      SELECT
        me.score,
        (
          SELECT COUNT(*) + 1
          FROM entries b
          WHERE b.challenge_id = me.challenge_id
            AND b.best = TRUE
            AND (b.score, b.created_at, b.id) < (me.score, me.created_at, me.id)
        ) AS position,
        (
          SELECT COUNT(*)
          FROM entries b
          WHERE b.challenge_id = me.challenge_id
            AND b.best = TRUE
            AND b.score < me.score
        ) AS better_count
      FROM entries me
      WHERE me.challenge_id = ? AND me.user_id = ? AND me.best = TRUE
      LIMIT 1
    SQL

    row = self.class.connection.select_rows(sql).first
    return nil unless row

    score, position, better_count = row.map(&:to_i)
    total = [users_count.to_i, 1].max
    percentile = total <= 1 ? 100 : ((((total - 1 - better_count) * 100.0) / (total - 1))).round

    {
      score: score,
      position: position,
      total_players: total,
      percentile: percentile
    }
  end

  def bellow_score(score)
    entries.where(best: true).where("score < ?", score).maximum(:score) || 0
  end

  def displayed_solutions(visible_score)
    return Entry.none if visible_score.nil?

    top_entries.where("score >= ?", visible_score)
  end

  def remaining_solutions(visible_score)
    return Entry.none if visible_score.nil?

    top_entries.where("score < ?", visible_score)
  end

  # Disjoint UNION ALL index-only scan avoiding heap/script reads for other users' entries.
  def player_entries(player_id)
    return [] unless entries.exists?(user_id: player_id)

    sql = self.class.sanitize_sql_array([<<~SQL.squish, id, id, player_id, player_id])
      SELECT e.*, ranked.position
      FROM (
        SELECT id,
               ROW_NUMBER() OVER (ORDER BY score ASC, created_at ASC, id ASC) AS position
        FROM (
          SELECT id, score, created_at
          FROM entries
          WHERE challenge_id = ? AND best = TRUE
          UNION ALL
          SELECT id, score, created_at
          FROM entries
          WHERE challenge_id = ? AND user_id = ? AND best = FALSE
        ) combined
      ) ranked
      INNER JOIN entries e ON e.id = ranked.id
      WHERE e.user_id = ?
      ORDER BY e.score ASC, e.created_at ASC, e.id ASC
    SQL

    rows = Entry.find_by_sql(sql)
    if rows.any?
      ActiveRecord::Associations::Preloader.new(records: rows, associations: { comments: :user }).call
    end
    rows
  end

  def count_uniq_users
    users_count
  end

  def count_entries
    entries_count
  end

  def count_entries_by(player_id)
    entries.where(user_id: player_id).count
  end

  def participator?(current_user)
    owner?(current_user) || competitor?(current_user)
  end

  def owner?(current_user)
    current_user && ((user_id == current_user.id) || current_user.admin?)
  end

  private

  def competitor?(current_user)
    current_user && entries.exists?(user_id: current_user.id)
  end

  def read_upload(file)
    return nil unless file.respond_to?(:read)

    file.read
  end

  def uploaded_extension(file)
    filename = file.respond_to?(:original_filename) ? file.original_filename.to_s : ""
    filename.split(".").last
  end

  def delete_entries_and_comments_in_bulk
    Comment.where(entry_id: Entry.where(challenge_id: id).select(:id)).delete_all
    Entry.where(challenge_id: id).delete_all
  end
end
