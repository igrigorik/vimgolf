source "https://rubygems.org"
ruby ">= 3.2"

gem "rails", "~> 8.1.0"
gem "propshaft"
gem "solid_cache"
gem "pg", "~> 1.5"
gem "puma", ">= 6.4"
gem "thruster"
gem "bootsnap", ">= 1.4.2", require: false

gem "omniauth", "~> 2.1"
gem "omniauth-rails_csrf_protection", ">= 1.0.2"
gem "omniauth-twitter2"
gem "omniauth-github"

gem "kaminari", "~> 1.2"

gem "abbrev" # Required by highline 2.1 on Ruby 3.4+ (removed from default gems)
gem "vimgolf", path: "lib/vimgolf"

group :development, :test do
  gem "sqlite3", "~> 2.1"
  gem "rspec-rails", "~> 7.1"
  gem "rails-controller-testing"
  gem "shoulda-matchers", "~> 6.0"
  gem "simplecov", require: false
  gem "simplecov-cobertura", require: false
  gem "capybara"
  gem "cuprite"
  gem "climate_control"
  gem "diff-lcs", require: false
  gem "factory_bot", "~> 6.4"
  gem "faker"
  gem "debug", platforms: %i[mri windows]
  gem "rubocop"
  gem "rubocop-rails"
  gem "rubocop-rspec"
  gem "webmock"
end
