class EntryController < ApplicationController
  skip_forgery_protection only: :create
  skip_parameter_encoding :create
  wrap_parameters false

  before_action :reject_in_read_only_mode, only: [:create, :comment, :destroy]
  before_action :login, only: [:comment, :destroy]
  before_action :load_entry, only: [:comment, :destroy]

  def comment
    text = params.dig(:comment, :text)
    if @challenge.participator?(current_user) && @entry && text.present?
      @entry.comments.create(
        comment: text,
        user: current_user
      )
    end

    redirect_to challenge_path(params[:challenge])
  end

  def create
    raw_entry = params[:entry]
    apikey = params[:apikey]
    challenge_id = params[:challenge_id]
    error = nil

    if !raw_entry.is_a?(String) || raw_entry.bytesize < 2
      error = "Invalid entry payload"
    elsif challenge_id.blank?
      error = "Missing challenge ID"
    elsif apikey.blank?
      error = "Missing VimGolf API key — run 'vimgolf setup'"
    else
      @challenge = Challenge.find_by_urlkey(challenge_id)
      @user = User.find_by(key: apikey.to_s)

      if @challenge.nil?
        error = "Challenge not found"
      elsif @user.nil? || @user.system_deleted_account?
        error = "Invalid VimGolf API key — sign in on vimgolf.com and run 'vimgolf setup'"
      else
        script = raw_entry.b
        @entry = @challenge.entries.create(
          script: script,
          score: VimGolf::Keylog.new(script).score,
          created_at: Time.now.utc,
          user: @user
        )
        if @entry.persisted?
          Rails.cache.delete("global_stats")
        else
          error = @entry.errors.full_messages.presence&.join(", ") || "Invalid entry"
        end
      end
    end

    if @entry&.persisted?
      render json: { "status" => "ok" }
    else
      render json: { "status" => "failed", "error" => error }, status: :bad_request
    end
  end

  def destroy
    if @entry && (@challenge.owner?(current_user) || @entry.owned_by?(current_user))
      @entry.destroy
      Rails.cache.delete("global_stats")
    end

    if params[:return_to] == "recent"
      redirect_to recent_path(filter: params[:filter].presence)
    else
      redirect_to challenge_path(params[:challenge])
    end
  end

  private

  def load_entry
    @challenge = Challenge.find_by_urlkey(params[:challenge])
    raise ActiveRecord::RecordNotFound if @challenge.nil?

    @entry = @challenge.entries.find(params[:entry])
  rescue ActiveRecord::RecordNotFound
    respond_to do |format|
      format.json { render json: { "status" => "failed" }, status: :bad_request }
      format.html { redirect_to root_path }
    end
  end
end
