class MainController < ApplicationController
  def index
    respond_to do |format|
      format.html do
        if (request.get? || request.head?) && current_user.nil? && flash.empty?
          request.session_options[:skip] = true
          @skip_csrf_meta_tags = true
          expires_in 1.minute, public: true, "s-maxage" => 5.minutes.to_i
        end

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

      format.any { head :not_acceptable }
    end
  end

  def feed
    request.session_options[:skip] = true
    @challenges = Challenge.for_listing.limit(15).to_a
    last_modified = @challenges.filter_map(&:updated_at).max

    expires_in 1.minute, public: true, "s-maxage" => 5.minutes.to_i
    if stale?(etag: @challenges, last_modified: last_modified, public: true)
      respond_to do |format|
        format.rss { render layout: false }
        format.any { head :not_acceptable }
      end
    end
  end

  def about
    respond_to do |format|
      format.html { @moderators = User.moderators.to_a }
      format.any { head :not_acceptable }
    end
  end

  def recent
    respond_to do |format|
      format.html do
        @filter = params[:filter] == "top" ? "top" : "all"

        scope = Entry.where(best: true)
        scope = scope.joins(:challenge).where("entries.score <= challenges.best_score") if @filter == "top"

        @entries = scope.order(created_at: :desc, id: :desc).limit(50).to_a
        if @entries.any?
          ActiveRecord::Associations::Preloader.new(
            records: @entries,
            associations: :user
          ).call
          ActiveRecord::Associations::Preloader.new(
            records: @entries,
            associations: :challenge,
            scope: Challenge.select(Challenge::LIST_COLUMNS)
          ).call
        end

        @visible_thresholds = compute_visible_thresholds(@entries)
      end

      format.any { head :not_acceptable }
    end
  end

  def oauth
    redirect_to root_path if current_user
  end

  private

  def compute_visible_thresholds(entries)
    return {} if current_user.nil? || current_user.admin? || entries.empty?

    challenge_ids = entries.map(&:challenge_id).uniq
    viewer_bests = Entry.where(challenge_id: challenge_ids, user_id: current_user.id, best: true)
                        .pluck(:challenge_id, :score)
                        .to_h
    return {} if viewer_bests.empty?

    clauses = viewer_bests.map { |cid, score| "(challenge_id = #{cid.to_i} AND score < #{score.to_i})" }
    unlocked_floors = Entry.where(best: true)
                           .where(clauses.join(" OR "))
                           .group(:challenge_id)
                           .maximum(:score)

    viewer_bests.each_with_object({}) do |(cid, _), thresholds|
      thresholds[cid] = unlocked_floors[cid] || 0
    end
  end

  def param_page
    [(params[:page] || 1).to_i, 1].max
  end
end
