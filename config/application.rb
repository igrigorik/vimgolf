require_relative "boot"

require "rails"
require "active_model/railtie"
require "active_job/railtie"
require "active_record/railtie"
require "action_controller/railtie"
require "action_view/railtie"

# Require the gems listed in Gemfile, including any gems
# you've limited to :test, :development, or :production.
Bundler.require(*Rails.groups)

module Vimgolf
  class Application < Rails::Application
    # Initialize configuration defaults for Rails 8.1.
    config.load_defaults 8.1

    # Ignore non-autoloadable directories under lib/, including the CLI gem
    # (which defines VimGolf::* and is loaded via Bundler path gem).
    config.autoload_lib(ignore: %w[assets tasks vimgolf bot_rate_limiter.rb])

    require_relative "../lib/bot_rate_limiter"
    config.middleware.use BotRateLimiter

    config.encoding = "utf-8"

    config.generators do |g|
      g.orm :active_record
    end
  end
end
