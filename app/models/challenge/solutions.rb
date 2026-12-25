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

      entry_ids = slice.flat_map { |group| group.map(&:first) }
      loaded = Entry.where(id: entry_ids)
                    .preload(:user, comments: :user)
                    .index_by(&:id)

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

      @grouped_index = ordered_groups
    end
  end
end
