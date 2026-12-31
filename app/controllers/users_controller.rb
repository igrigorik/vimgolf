class UsersController < ApplicationController
  before_action :reject_in_read_only_mode, only: [:regenerate_key, :destroy]
  before_action :login, only: [:regenerate_key, :destroy]

  def show
    respond_to do |format|
      format.html do
        user = User.find_by(id: params[:id], nickname: params[:username]) ||
               (User.find_by(id: params[:id])&.then { |u| u if u.nickname.casecmp?(params[:username].to_s) })
        if user.nil?
          redirect_to root_path
        else
          page = [(params[:page] || 1).to_i, 1].max
          per_page = User::PROFILE_PER_PAGE

          @player = user
          @played_count = user.played_challenges_count
          @tried_challenges = user.played_challenges(page: page, per_page: per_page)
          @contributed = user.challenges.for_listing.to_a
          @played_pagination = Kaminari
                               .paginate_array([], total_count: @played_count)
                               .page(page)
                               .per(per_page)
        end
      end

      format.any { head :not_acceptable }
    end
  end

  def regenerate_key
    current_user.regenerate_key!
    redirect_to profile_path(current_user.id, current_user.nickname),
                notice: "Your VimGolf API key has been regenerated. Re-run 'vimgolf setup' in your terminal."
  end

  def destroy
    if current_user.admin?
      return redirect_to profile_path(current_user.id, current_user.nickname),
                         alert: "Moderator accounts cannot be self-deleted while listed in ADMINS."
    end

    typed = params[:confirm_nickname].to_s.strip.sub(/\A@/, "")
    unless typed.casecmp?(current_user.nickname)
      return redirect_to profile_path(current_user.id, current_user.nickname),
                         alert: "Confirmation handle did not match @#{current_user.nickname}. Account was not deleted."
    end

    current_user.destroy!
    Rails.cache.delete("global_stats")
    reset_session
    redirect_to root_path, notice: "Your VimGolf account has been deleted."
  end
end
