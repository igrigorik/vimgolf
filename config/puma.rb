threads_count = ENV.fetch("RAILS_MAX_THREADS", 5).to_i
threads threads_count, threads_count

port ENV.fetch("PORT", 8080)
environment ENV.fetch("RAILS_ENV", "development")

if ENV.fetch("WEB_CONCURRENCY", "0").to_i > 0
  workers ENV["WEB_CONCURRENCY"].to_i
  preload_app!
end

plugin :tmp_restart

pidfile ENV["PIDFILE"] if ENV["PIDFILE"]
