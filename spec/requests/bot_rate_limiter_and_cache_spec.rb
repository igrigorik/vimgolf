require "spec_helper"
require "rack/mock"

describe "Homepage edge caching and Cloudflare bot Retry-After rate limiting", type: :request do
  include OmniAuthHelper

  describe "anonymous homepage edge-cache headers" do
    it "emits public Cache-Control without Set-Cookie or CSRF meta tag when logged out" do
      create(:challenge, title: "Cached Challenge")

      get root_path
      expect(response).to have_http_status(:ok)
      expect(response.headers["Cache-Control"]).to include("public", "max-age=60", "s-maxage=300")
      expect(response.headers["Set-Cookie"]).to be_nil
      expect(response.body).not_to include('name="csrf-token"')

      get root_path(sort: "popular")
      expect(response).to have_http_status(:ok)
      expect(response.headers["Cache-Control"]).to include("public", "max-age=60", "s-maxage=300")
      expect(response.headers["Set-Cookie"]).to be_nil
      expect(response.body).not_to include('name="csrf-token"')
    end

    it "keeps homepage private with CSRF meta tags when signed in" do
      mock_omni_auth_github
      post "/auth/github/callback"

      get root_path
      expect(response).to have_http_status(:ok)
      expect(response.headers["Cache-Control"]).not_to include("public")
      expect(response.headers["Cache-Control"]).not_to include("s-maxage")
      expect(response.body).to include('name="csrf-token"')
      expect(response.body).to include("id=\"vimgolf-api-key\"")
    end

    it "keeps homepage private when a flash notice is displayed" do
      allow_any_instance_of(MainController).to receive(:flash).and_return(
        ActionDispatch::Flash::FlashHash.new(notice: "Your VimGolf account has been deleted.")
      )

      get root_path
      expect(response).to have_http_status(:ok)
      expect(response.headers["Cache-Control"]).not_to include("public")
      expect(response.headers["Cache-Control"]).not_to include("s-maxage")
      expect(response.body).to include("Your VimGolf account has been deleted.")
    end
  end

  describe BotRateLimiter do
    let(:inner_app) { ->(_env) { [200, { "content-type" => "text/plain" }, ["ok"]] } }
    let(:limiter) { described_class.new(inner_app) }

    def request_env(path = "/", method: "GET", headers: {})
      Rack::MockRequest.env_for(path, method: method).merge(headers)
    end

    it "rate limits verified Search Engine Optimization bots at 5/60s with Retry-After" do
      headers = {
        "HTTP_X_VIMGOLF_VERIFIED_BOT" => "true",
        "HTTP_X_VIMGOLF_BOT_CATEGORY" => "Search Engine Optimization",
        "HTTP_CF_CONNECTING_IP" => "198.51.100.10"
      }

      5.times do
        status, = limiter.call(request_env("/", headers: headers))
        expect(status).to eq(200)
      end

      status, resp_headers, body = limiter.call(request_env("/", headers: headers))
      expect(status).to eq(429)
      expect(resp_headers["cache-control"]).to eq("no-store")
      expect(resp_headers["x-ratelimit-limit"]).to eq("5")
      expect(resp_headers["x-ratelimit-period"]).to eq("60")
      retry_after = resp_headers["retry-after"].to_i
      expect(retry_after).to be_between(1, 60)
      expect(body.join).to include("retry after #{retry_after} seconds")

      # Separate IP gets its own bucket
      other_ip = headers.merge("HTTP_CF_CONNECTING_IP" => "198.51.100.11")
      status, = limiter.call(request_env("/", headers: other_ip))
      expect(status).to eq(200)
    end

    it "rate limits verified Search Engine Crawler and AI Search bots at 15/10s with Retry-After" do
      ["Search Engine Crawler", "AI Search"].each_with_index do |category, idx|
        headers = {
          "HTTP_X_VIMGOLF_VERIFIED_BOT" => "true",
          "HTTP_X_VIMGOLF_BOT_CATEGORY" => category,
          "HTTP_CF_CONNECTING_IP" => "203.0.113.#{idx + 1}"
        }

        15.times do
          status, = limiter.call(request_env("/", headers: headers))
          expect(status).to eq(200)
        end

        status, resp_headers, = limiter.call(request_env("/", headers: headers))
        expect(status).to eq(429)
        expect(resp_headers["retry-after"].to_i).to be_between(1, 10)
        expect(resp_headers["x-ratelimit-limit"]).to eq("15")
        expect(resp_headers["x-ratelimit-period"]).to eq("10")
      end
    end

    it "applies burst cap to unverified clients and ignores spoofed category header without verified=true" do
      spoofed_headers = {
        "HTTP_X_VIMGOLF_VERIFIED_BOT" => "false",
        "HTTP_X_VIMGOLF_BOT_CATEGORY" => "Search Engine Optimization",
        "HTTP_USER_AGENT" => "Mozilla/5.0 (compatible; bingbot/2.0)",
        "HTTP_CF_CONNECTING_IP" => "192.0.2.50"
      }

      60.times do
        status, = limiter.call(request_env("/some-legacy-user", headers: spoofed_headers))
        expect(status).to eq(200)
      end

      status, resp_headers, = limiter.call(request_env("/some-legacy-user", headers: spoofed_headers))
      expect(status).to eq(429)
      expect(resp_headers["retry-after"].to_i).to be_between(1, 10)
      expect(resp_headers["x-ratelimit-limit"]).to eq("60")
    end

    it "exempts health checks, CLI/JSON endpoints, assets, auth routes, and non-GET/HEAD requests" do
      headers = {
        "HTTP_X_VIMGOLF_VERIFIED_BOT" => "true",
        "HTTP_X_VIMGOLF_BOT_CATEGORY" => "Search Engine Optimization",
        "HTTP_CF_CONNECTING_IP" => "198.51.100.99"
      }

      %w[/up /robots.txt /favicon.ico /favicon-32x32.png /assets/app.css /challenges.json /challenges/abc123.json /auth/github /login /signout].each do |path|
        10.times do
          status, = limiter.call(request_env(path, headers: headers))
          expect(status).to eq(200), "expected #{path} to be exempt"
        end
      end

      10.times do
        status, = limiter.call(request_env("/entry.json", method: "POST", headers: headers))
        expect(status).to eq(200)
      end
    end
  end

  describe "mounted middleware integration" do
    it "returns 429 with Retry-After end-to-end for a verified SEO bot exceeding 5 requests" do
      headers = {
        "HTTP_X_VIMGOLF_VERIFIED_BOT" => "true",
        "HTTP_X_VIMGOLF_BOT_CATEGORY" => "Search Engine Optimization",
        "HTTP_CF_CONNECTING_IP" => "198.51.100.200"
      }

      5.times do
        get root_path, headers: headers
        expect(response).to have_http_status(:ok)
      end

      get root_path, headers: headers
      expect(response).to have_http_status(:too_many_requests)
      expect(response.headers["Retry-After"].to_i).to be_between(1, 60)
      expect(response.headers["Cache-Control"]).to eq("no-store")
    end
  end
end
