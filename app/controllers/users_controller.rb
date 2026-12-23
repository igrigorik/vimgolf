class UsersController < ApplicationController
  def show
    user = User.find_by(id: params[:id], nickname: params[:username]) ||
           (User.find_by(id: params[:id])&.then { |u| u if u.nickname.casecmp?(params[:username].to_s) })
    return redirect_to root_path unless user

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
