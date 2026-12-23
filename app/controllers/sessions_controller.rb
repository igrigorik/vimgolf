class SessionsController < ApplicationController
  before_action :reject_in_read_only_mode, only: [:create, :destroy]

  def create
    auth = request.env["omniauth.auth"]
    return redirect_to(root_url, alert: "Authentication failed") if auth.blank?

    user = User.from_omniauth(auth)
    reset_session
    session[:user_id] = user.id
    Rails.cache.delete("global_stats")

    redirect_to root_url, notice: "Signed in"
  rescue ActiveRecord::RecordInvalid
    redirect_to root_url, alert: "Could not complete sign in"
  end

  def destroy
    reset_session
    redirect_to root_url, notice: "Signed out"
  end
end
