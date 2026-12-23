class ApplicationController < ActionController::Base
  protect_from_forgery with: :exception

  before_action :set_current_user

  helper_method :current_user

  private

  def current_user
    return @current_user if defined?(@current_user)

    @current_user = session[:user_id] ? User.find_by(id: session[:user_id]) : nil
  end

  def set_current_user
    Current.user = current_user
  end

  def login
    redirect_to root_path if current_user.nil?
  end

  def read_only_mode?
    ENV["READ_ONLY_MODE"] == "1"
  end

  def reject_in_read_only_mode
    return unless read_only_mode?

    if request.format.json? || request.path.start_with?("/entry")
      render json: { "status" => "maintenance" }, status: :service_unavailable
    else
      render plain: "VimGolf is briefly in read-only maintenance mode. Please try again in a minute.",
             status: :service_unavailable
    end
  end
end
