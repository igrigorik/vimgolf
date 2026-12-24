class MainController < ApplicationController
  def index
    per_page = 50
    page = param_page
    @sort = Challenge::SORTS.include?(params[:sort]) ? params[:sort] : "newest"

    @stats = Rails.cache.fetch("global_stats", expires_in: 5.minutes) do
      {
        users: User.count,
        challenges: Challenge.count,
        entries: Entry.count
      }
    end

    scope = Challenge.sorted_for_listing(@sort)
    @challenges = scope.limit(per_page).offset((page - 1) * per_page).to_a
    total_count = %w[easiest hardest].include?(@sort) ? scope.except(:select, :order).count : @stats[:challenges]

    @paginatable_array = Kaminari
                         .paginate_array([], total_count: total_count)
                         .page(page)
                         .per(per_page)
  end

  def feed
    request.session_options[:skip] = true
    @challenges = Challenge.for_listing.limit(15).to_a
    last_modified = @challenges.filter_map(&:updated_at).max

    expires_in 1.minute, public: true, "s-maxage" => 5.minutes.to_i
    if stale?(etag: @challenges, last_modified: last_modified, public: true)
      respond_to do |format|
        format.rss { render layout: false }
      end
    end
  end

  def about
    @moderators = User.moderators.to_a
  end

  def oauth
    redirect_to root_path if current_user
  end

  private

  def param_page
    [(params[:page] || 1).to_i, 1].max
  end
end
