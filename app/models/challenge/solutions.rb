class Challenge
  class Solutions
    PER_PAGE = 100

    SolutionGroup = Struct.new(:pioneer, :duplicates, :own_duplicate) do
      def hidden_duplicates
        own_duplicate ? duplicates.reject { |d| d.id == own_duplicate.id } : duplicates
      end
    end

    attr_reader :challenge, :viewer, :page

    def initialize(challenge, viewer, page = 1)
      @challenge = challenge
      @viewer = viewer
      @page = [(page || 1).to_i, 1].max
    end

    def challenge_id
      challenge.urlkey
    end

    def each
      start_pos = PER_PAGE * (page - 1) + count_remaining + 1
      entries.each_with_index do |entry, index|
        yield RankedEntry.new(entry, start_pos + index)
      end
    end

    def each_group(&block)
      page_groups.each(&block)
    end

    def page_groups
      return @page_groups if defined?(@page_groups)

      slice = grouped_index.slice((page - 1) * PER_PAGE, PER_PAGE) || []
      return @page_groups = [] if slice.empty?

      pioneer_ids = slice.map { |group| group.first.first }
      dup_ids = slice.flat_map { |group| group[1..].map(&:first) }
      loaded = Entry.where(id: pioneer_ids)
                    .preload(:user, comments: :user)
                    .index_by(&:id)
      if dup_ids.any?
        loaded.merge!(
          Entry.where(id: dup_ids)
               .select(:id, :challenge_id, :user_id, :score, :best, :comments_count, :created_at, :updated_at)
               .preload(:user, comments: :user)
               .index_by(&:id)
        )
      end

      @page_groups = slice.filter_map do |group|
        ranked = group.filter_map do |entry_id, position|
          entry = loaded[entry_id]
          RankedEntry.new(entry, position) if entry
        end
        next if ranked.empty?

        pioneer = ranked.first
        duplicates = ranked[1..]
        own_duplicate = viewer ? duplicates.find { |d| d.owner?(viewer) } : nil
        SolutionGroup.new(pioneer, duplicates, own_duplicate)
      end
    end

    def groups_count
      grouped_index.size
    end

    def entries
      return @entries if defined?(@entries)
      return @entries = [] if visible_score.nil?

      @entries = challenge.displayed_solutions(visible_score)
                          .preload(:user, comments: :user)
                          .offset((page - 1) * PER_PAGE)
                          .limit(PER_PAGE)
                          .to_a
    end

    def visible_score
      return @visible_score if defined?(@visible_score)

      @visible_score = if !viewer
                         challenge.worst_score
                       elsif viewer.admin? || creator?
                         0
                       else
                         best = challenge.best_player_score(viewer.id)
                         best ? challenge.bellow_score(best) : challenge.worst_score
                       end
    end

    def creator?
      viewer && challenge.user_id == viewer.id
    end

    def highlight_owner?
      true
    end

    def player_can_edit?(solution)
      viewer && (viewer.admin? || creator? || solution.owner?(viewer))
    end
    alias player_can_delete? player_can_edit?

    def count_uniq_users
      challenge.users_count
    end

    def count_remaining
      return @count_remaining if defined?(@count_remaining)
      return @count_remaining = 0 if visible_score.nil?

      @count_remaining = challenge.remaining_solutions(visible_score).count
    end

    def count_displayed
      return @count_displayed if defined?(@count_displayed)
      return @count_displayed = 0 if visible_score.nil?

      @count_displayed = [challenge.users_count - count_remaining, 0].max
    end

    def paginated
      Kaminari
        .paginate_array([], total_count: groups_count)
        .page(page)
        .per(PER_PAGE)
    end

    private

    # Group unlocked best=true entries by [score, script bytes] before pagination
    # so identical solutions do not repeat across pages while keeping exact ranks.
    def grouped_index
      return @grouped_index if defined?(@grouped_index)
      return @grouped_index = [] if visible_score.nil?

      @grouped_index = if Entry.connection.adapter_name == "PostgreSQL"
                         grouped_index_pg
                       else
                         grouped_index_ruby
                       end
    end

    def grouped_index_pg
      sql = Challenge.sanitize_sql_array([<<~SQL.squish, challenge.id, visible_score])
        SELECT id,
               MIN(id) OVER (PARTITION BY score, sha256(script)) AS group_key
        FROM entries
        WHERE challenge_id = ? AND best = TRUE AND score >= ?
        ORDER BY score ASC, created_at ASC, id ASC
      SQL
      rows = Entry.connection.select_rows(sql)
      base_pos = count_remaining + 1
      groups_by_key = {}
      ordered_groups = []

      rows.each_with_index do |(entry_id, group_key), index|
        item = [entry_id.to_i, base_pos + index]
        if (group = groups_by_key[group_key])
          group << item
        else
          group = [item]
          groups_by_key[group_key] = group
          ordered_groups << group
        end
      end

      ordered_groups
    end

    def grouped_index_ruby
      rows = challenge.displayed_solutions(visible_score)
                      .select(:id, :score, :script)
                      .to_a
      base_pos = count_remaining + 1
      groups_by_key = {}
      ordered_groups = []

      rows.each_with_index do |row, index|
        key = [row.score, row.script.to_s.b]
        item = [row.id, base_pos + index]
        if (group = groups_by_key[key])
          group << item
        else
          group = [item]
          groups_by_key[key] = group
          ordered_groups << group
        end
      end

      ordered_groups
    end
  end
end
