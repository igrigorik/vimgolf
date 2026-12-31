class ChallengesController < ApplicationController
  before_action :reject_in_read_only_mode, only: [:new, :create, :destroy]
  before_action :login, only: [:create, :new, :destroy]

  def index
    respond_to do |format|
      format.json do
        request.session_options[:skip] = true
        challenges = Challenge.for_listing.to_a
        last_modified = challenges.filter_map(&:updated_at).max

        expires_in 1.minute, public: true, "s-maxage" => 5.minutes.to_i
        if stale?(etag: [challenges.size, last_modified], last_modified: last_modified, public: true)
          render json: {
            "challenges" => challenges.map { |c| json_summary(c) },
            "client" => Vimgolf::VERSION
          }
        end
      end

      format.html { redirect_to root_path }
      format.any { head :not_acceptable }
    end
  end

  def new
    @challenge = Challenge.new
  end

  def destroy
    @challenge = Challenge.find_by_urlkey(params[:id])
    @challenge.destroy if @challenge&.owner?(current_user)
    Rails.cache.delete("global_stats")
    redirect_to root_path
  end

  def create
    permitted = challenge_params
    @challenge = Challenge.new(
      title: permitted[:title],
      description: permitted[:description],
      user: current_user
    )
    @challenge.attach_uploaded_files(
      input_file: permitted[:input],
      output_file: permitted[:output],
      diff_file: permitted[:diff]
    )

    if @challenge.save
      Rails.cache.delete("global_stats")
      redirect_to @challenge, notice: "Challenge was successfully created"
    else
      render :new, status: :unprocessable_entity
    end
  end

  def show
    challenge = Challenge.find_by_urlkey(params[:id])
    return redirect_to root_path if challenge.nil?

    respond_to do |format|
      format.html do
        @show_challenge = challenge
        @player_standing = challenge.player_standing(current_user)
        @submissions = Challenge::Solutions.new(challenge, current_user, params[:submissions_page])
        @leaderboard = Challenge::Leaderboard.new(challenge, params[:leaderboard_page])
      end

      format.json do
        request.session_options[:skip] = true
        expires_in 1.minute, public: true, "s-maxage" => 5.minutes.to_i
        if stale?(challenge, public: true)
          render json: json_show(challenge)
        end
      end

      format.any { head :not_acceptable }
    end
  end

  def user
    respond_to do |format|
      format.html do
        challenge = Challenge.find_by_urlkey(params[:id])
        player = challenge && User.find_by_username(params[:username])
        if player.nil?
          redirect_to root_path
        else
          @show_challenge = challenge
          @submissions = Challenge::PlayerSolutions.new(challenge, current_user, player)
        end
      end

      format.any { head :not_acceptable }
    end
  end

  private

  def challenge_params
    params.expect(challenge: [:title, :description, :input, :output, :diff])
  end

  def json_show(challenge)
    {
      "in" => {
        "data" => challenge.input,
        "type" => challenge.input_type
      },
      "out" => {
        "data" => challenge.output,
        "type" => challenge.output_type
      },
      "client" => Vimgolf::VERSION
    }
  end

  def json_summary(challenge)
    {
      "id" => challenge.urlkey,
      "title" => challenge.title,
      "description" => challenge.description,
      "entries_count" => challenge.entries_count,
      "users_count" => challenge.users_count,
      "best_score" => challenge.best_score,
      "created_at" => challenge.created_at&.iso8601
    }
  end
end
