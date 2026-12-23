class Challenge
  class PlayerSolutions
    attr_reader :challenge, :viewer, :player

    def initialize(challenge, viewer, player)
      @challenge = challenge
      @viewer = viewer
      @player = player
    end

    def challenge_id
      challenge.urlkey
    end

    def each
      each_unfiltered do |solution|
        yield solution if visible_score && solution.score >= visible_score
      end
    end

    def each_unfiltered
      # Adjust entries from the query: the first entry's rank is exact, while
      # subsequent attempts are excluded from the main ranking and rendered as
      # #>n (after the entry in position n).
      adjust = 0
      submissions.each do |entry|
        entry.association(:user).target = player
        position = entry["position"].to_i - adjust
        position = ">#{position}" if adjust > 0
        yield RankedEntry.new(entry, position)
        adjust += 1
      end
    end

    def empty?
      submissions.empty?
    end

    def submissions
      @submissions ||= challenge.player_entries(player.id)
    end

    def visible_score
      return @visible_score if defined?(@visible_score)

      @visible_score = if !viewer
                         nil
                       elsif viewer.admin? || creator?
                         0
                       else
                         challenge.best_player_score(viewer.id)
                       end
    end

    def creator?
      viewer && challenge.user_id == viewer.id
    end

    def highlight_owner?
      false
    end

    def player_can_edit?(_solution)
      false
    end
    alias player_can_delete? player_can_edit?

    def count_uniq_users
      challenge.users_count
    end

    def count_remaining
      return @count_remaining if defined?(@count_remaining)

      count = 0
      each_unfiltered do |solution|
        count += 1 unless visible_score && solution.score >= visible_score
      end
      @count_remaining = count
    end
  end
end
