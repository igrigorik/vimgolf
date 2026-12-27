require "cgi"
require "digest"

module ApplicationHelper
  def render_keylog(keystrokes)
    buf = +""
    keystrokes.each do |key|
      escaped = CGI.escapeHTML(key.to_s)
      if key.size > 1
        buf << '<span class="entry-script">' << escaped << "</span>"
      else
        buf << escaped
      end
    end
    tag.pre(buf.html_safe, style: "margin-bottom:0")
  end

  def profile_link(user)
    return "" if user.nil?

    link_to "@#{user.nickname}", profile_path(user.id, user.nickname)
  end

  def provider_profile(user_object)
    return "" if user_object.nil?

    nickname = user_object.nickname.to_s
    case User.normalize_provider(user_object.provider)
    when "github"
      link_to "@#{nickname}", "https://www.github.com/#{ERB::Util.url_encode(nickname)}",
              class: "twitter-link", target: "_blank", rel: "noopener"
    when "twitter"
      link_to "@#{nickname}", "https://www.twitter.com/#{ERB::Util.url_encode(nickname)}",
              class: "twitter-link", target: "_blank", rel: "noopener"
    else
      content_tag(:span, "@#{nickname}")
    end
  end

  def twitter_profile(user)
    nickname = user.to_s
    link_to "@#{nickname}", "https://www.twitter.com/#{ERB::Util.url_encode(nickname)}",
            class: "twitter-link", target: "_blank", rel: "noopener"
  end

  # Deterministic 5x5 symmetric inline SVG identicon (zero PNG/chunky_png CPU overhead).
  def twitter_avatar(seed)
    bytes = Digest::SHA256.digest(seed.to_s).bytes
    hue = (bytes[0] * 360) / 256
    fg = "hsl(#{hue}, 55%, 45%)"
    rects = []

    5.times do |row|
      3.times do |col|
        bit_index = row * 3 + col
        next unless bytes[bit_index + 1].odd?

        rects << tag.rect(x: col, y: row, width: 1, height: 1, fill: fg)
        mirror = 4 - col
        rects << tag.rect(x: mirror, y: row, width: 1, height: 1, fill: fg) if mirror != col
      end
    end

    content_tag(
      :svg,
      safe_join([tag.rect(width: 5, height: 5, fill: "#f0f0f0"), *rects]),
      class: "user",
      width: 48,
      height: 48,
      viewBox: "0 0 5 5",
      role: "img",
      "aria-label": seed.to_s
    )
  end

  def current_url
    url_for(only_path: false)
  end

  def challenge_id(challenge)
    content_for(:challenge_id, challenge.urlkey) || "Your storage is empty"
  end
end
