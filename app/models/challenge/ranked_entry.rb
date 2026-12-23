class Challenge
  class RankedEntry
    attr_reader :entry, :position

    def initialize(entry, position)
      @entry = entry
      @position = position
    end

    def id
      entry.id
    end

    def score
      entry.score
    end

    def script
      entry.script
    end

    def keystrokes
      entry.keystrokes
    end

    def comments
      entry.comments
    end

    def comments_count
      entry.comments_count
    end

    def created_at
      entry.created_at
    end

    def user
      entry.user
    end

    def owner?(player)
      entry.owned_by?(player)
    end
  end
end
