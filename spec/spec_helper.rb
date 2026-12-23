require "simplecov"
require "simplecov-cobertura"
SimpleCov.start "rails" do
  formatter SimpleCov::Formatter::MultiFormatter.new([
    SimpleCov::Formatter::HTMLFormatter,
    SimpleCov::Formatter::CoberturaFormatter
  ])
end

ENV["RAILS_ENV"] ||= "test"
require File.expand_path("../config/environment", __dir__)
require "rspec/rails"
require "capybara/cuprite"
require "shoulda/matchers"

ActiveRecord::Migration.maintain_test_schema!

Dir[Rails.root.join("spec/support/**/*.rb")].sort.each { |f| require f }

Capybara.javascript_driver = :cuprite
Capybara.register_driver(:cuprite) do |app|
  Capybara::Cuprite::Driver.new(
    app,
    window_size: [1200, 800],
    timeout: 15,
    browser_options: { "no-sandbox": nil, "disable-dev-shm-usage": nil }
  )
end
Capybara.server = :puma, { Silent: true }

Shoulda::Matchers.configure do |config|
  config.integrate do |with|
    with.test_framework :rspec
    with.library :rails
  end
end

RSpec.configure do |config|
  config.mock_with :rspec
  config.infer_spec_type_from_file_location!

  config.before(:each) do
    Rails.cache.clear
    Comment.delete_all
    Entry.delete_all
    Challenge.delete_all
    User.delete_all
    OmniAuth.config.mock_auth[:twitter] = nil
    OmniAuth.config.mock_auth[:twitter2] = nil
    OmniAuth.config.mock_auth[:github] = nil
  end

  config.include FactoryBot::Syntax::Methods

  config.before(:suite) do
    FactoryBot.find_definitions
  end
end
