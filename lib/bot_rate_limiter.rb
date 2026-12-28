require "action_dispatch"

# Lightweight in-process rate limiter keyed by Cloudflare bot classification
# headers (set/overwritten unconditionally at the edge by Transform Rules).
# Uses monotonic memory counters with bounded eviction so bursts never hit
# PostgreSQL / Solid Cache.
class BotRateLimiter
  SEO_BOT_CATEGORIES = ["Search Engine Optimization"].freeze
  SEARCH_BOT_CATEGORIES = ["Search Engine Crawler", "AI Search"].freeze

  SEO_LIMIT = Integer(ENV.fetch("RATE_LIMIT_SEO_REQUESTS", 5))
  SEO_WINDOW = Integer(ENV.fetch("RATE_LIMIT_SEO_WINDOW", 60))

  SEARCH_LIMIT = Integer(ENV.fetch("RATE_LIMIT_SEARCH_REQUESTS", 15))
  SEARCH_WINDOW = Integer(ENV.fetch("RATE_LIMIT_SEARCH_WINDOW", 10))

  BURST_LIMIT = Integer(ENV.fetch("RATE_LIMIT_BURST_REQUESTS", 60))
  BURST_WINDOW = Integer(ENV.fetch("RATE_LIMIT_BURST_WINDOW", 10))

  MAX_BUCKETS = 10_000

  EXEMPT_EXACT_PATHS = %w[/up /robots.txt /favicon.ico /challenges.json /entry /login /signout].freeze
  EXEMPT_PREFIXES = %w[/assets/ /favicon- /auth/ /entry/].freeze

  def initialize(app)
    @app = app
    @mutex = Mutex.new
    @buckets = {}
  end

  def call(env)
    method = env["REQUEST_METHOD"]
    path = env["PATH_INFO"].to_s

    if enabled? && %w[GET HEAD].include?(method) && !exempt_path?(path)
      tier, limit, window, category = classify(env)
      ip = client_ip(env)
      key = [tier, category, ip]

      allowed, retry_after = check_limit(key, limit, window)
      unless allowed
        log_throttle(tier, category, ip, path, retry_after)
        return rate_limited_response(limit, window, retry_after)
      end
    end

    @app.call(env)
  end

  def reset!
    @mutex.synchronize { @buckets.clear }
  end

  private

  def enabled?
    ENV["BOT_RATE_LIMITING"] != "0"
  end

  def exempt_path?(path)
    return true if EXEMPT_EXACT_PATHS.include?(path)
    return true if EXEMPT_PREFIXES.any? { |prefix| path.start_with?(prefix) }
    return true if path.start_with?("/challenges/") && path.end_with?(".json")

    false
  end

  def classify(env)
    verified = env["HTTP_X_VIMGOLF_VERIFIED_BOT"] == "true"
    category = env["HTTP_X_VIMGOLF_BOT_CATEGORY"].to_s.strip

    if verified && SEO_BOT_CATEGORIES.include?(category)
      [:seo, SEO_LIMIT, SEO_WINDOW, category]
    elsif verified && SEARCH_BOT_CATEGORIES.include?(category)
      [:search, SEARCH_LIMIT, SEARCH_WINDOW, category]
    else
      [:burst, BURST_LIMIT, BURST_WINDOW, ""]
    end
  end

  def client_ip(env)
    cf_ip = env["HTTP_CF_CONNECTING_IP"].to_s.strip
    return cf_ip unless cf_ip.empty?

    remote = ActionDispatch::Request.new(env).remote_ip.to_s
    remote.empty? ? env["REMOTE_ADDR"].to_s : remote
  end

  def check_limit(key, limit, window)
    now = Process.clock_gettime(Process::CLOCK_MONOTONIC)

    @mutex.synchronize do
      prune_expired(now) if @buckets.size >= MAX_BUCKETS

      bucket = @buckets[key]
      if bucket.nil? || now >= bucket[1]
        @buckets[key] = [1, now + window]
        return [true, 0]
      end

      count, reset_at = bucket
      if count < limit
        bucket[0] = count + 1
        [true, 0]
      else
        retry_after = (reset_at - now).ceil.clamp(1, window)
        [false, retry_after]
      end
    end
  end

  def prune_expired(now)
    @buckets.delete_if { |_k, (_count, reset_at)| now >= reset_at }
    return if @buckets.size < MAX_BUCKETS

    # Drop oldest entries by insertion order if still over cap under a flood.
    overflow = @buckets.size - (MAX_BUCKETS / 2)
    @buckets.keys.first(overflow).each { |k| @buckets.delete(k) }
  end

  def log_throttle(tier, category, ip, path, retry_after)
    message = "[BotRateLimiter] 429 tier=#{tier} category=#{category.inspect} ip=#{ip} path=#{path} retry_after=#{retry_after}"
    if defined?(Rails) && Rails.logger
      Rails.logger.info(message)
    else
      warn(message)
    end
  end

  def rate_limited_response(limit, window, retry_after)
    [
      429,
      {
        "content-type" => "text/plain; charset=utf-8",
        "retry-after" => retry_after.to_s,
        "cache-control" => "no-store",
        "x-ratelimit-limit" => limit.to_s,
        "x-ratelimit-period" => window.to_s
      },
      ["Too Many Requests. Please retry after #{retry_after} seconds.\n"]
    ]
  end
end
