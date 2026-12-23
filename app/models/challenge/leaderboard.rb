class Challenge
  class Leaderboard
    PER_PAGE = 30

    attr_reader :challenge, :page

    def initialize(challenge, page = 1)
      @challenge = challenge
      @page = [(page || 1).to_i, 1].max
    end

    def each
      start_pos = PER_PAGE * (page - 1) + 1
      entries.each_with_index do |entry, index|
        yield(entry, entry.user, start_pos + index)
      end
    end

    def entries
      @entries ||= challenge.top_entries
                            .select(:id, :challenge_id, :user_id, :score, :created_at)
                            .preload(:user)
                            .offset((page - 1) * PER_PAGE)
                            .limit(PER_PAGE)
                            .to_a
    end

    def empty?
      entries.empty?
    end

    def paginated
      Kaminari
        .paginate_array([], total_count: challenge.users_count)
        .page(page)
        .per(PER_PAGE)
    end
  end
end
