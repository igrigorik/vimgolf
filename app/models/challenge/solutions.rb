class Challenge
  class Solutions
    PER_PAGE = 100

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
        .paginate_array([], total_count: count_displayed)
        .page(page)
        .per(PER_PAGE)
    end
  end
end
