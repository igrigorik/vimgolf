# Require an explicit secret in production (except during Docker assets:precompile
# when SECRET_KEY_BASE_DUMMY=1 is set).
if Rails.env.production? && ENV["SECRET_KEY_BASE_DUMMY"].blank?
  secret = ENV["SECRET_KEY_BASE"].presence || ENV["SECRET_TOKEN"].presence
  raise "SECRET_KEY_BASE or SECRET_TOKEN must be set in production" if secret.blank?

  Rails.application.config.secret_key_base = secret
elsif !Rails.env.production?
  Rails.application.config.secret_key_base =
    ENV["SECRET_KEY_BASE"].presence ||
    ENV["SECRET_TOKEN"].presence ||
    Digest::SHA256.hexdigest("vimgolf-#{Rails.env}-local-secret-key-base")
end
