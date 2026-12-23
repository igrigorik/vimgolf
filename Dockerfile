# syntax=docker/dockerfile:1

ARG RUBY_VERSION=3.4.2
FROM docker.io/library/ruby:${RUBY_VERSION}-slim AS base

WORKDIR /rails

RUN apt-get update -qq && \
    apt-get install --no-install-recommends -y curl libjemalloc2 libpq5 && \
    rm -rf /var/lib/apt/lists/* /var/cache/apt/archives/*

ENV RAILS_ENV="production" \
    BUNDLE_DEPLOYMENT="1" \
    BUNDLE_PATH="/usr/local/bundle" \
    BUNDLE_WITHOUT="development:test" \
    RUBY_YJIT_ENABLE="1" \
    PORT="8080"

FROM base AS build

RUN apt-get update -qq && \
    apt-get install --no-install-recommends -y build-essential git libpq-dev libyaml-dev pkg-config && \
    rm -rf /var/lib/apt/lists/* /var/cache/apt/archives/*

COPY Gemfile Gemfile.lock ./
COPY lib/vimgolf/vimgolf.gemspec lib/vimgolf/
COPY lib/vimgolf/lib/vimgolf/version.rb lib/vimgolf/lib/vimgolf/
RUN bundle install && \
    rm -rf ~/.bundle/ "${BUNDLE_PATH}"/ruby/*/cache "${BUNDLE_PATH}"/ruby/*/bundler/gems/*/.git && \
    bundle exec bootsnap precompile --gemfile

COPY . .

RUN bundle exec bootsnap precompile app/ lib/ && \
    SECRET_KEY_BASE_DUMMY=1 ./bin/rails assets:precompile

FROM base

COPY --from=build "${BUNDLE_PATH}" "${BUNDLE_PATH}"
COPY --from=build /rails /rails

RUN groupadd --system --gid 1000 rails && \
    useradd rails --uid 1000 --gid 1000 --create-home --shell /bin/bash && \
    mkdir -p log tmp/pids && \
    chown -R rails:rails db log tmp

USER 1000:1000

EXPOSE 8080

CMD ["/bin/sh", "-c", "export HTTP_PORT=\"${HTTP_PORT:-${PORT:-8080}}\"; JEMALLOC=$(ls /usr/lib/*/libjemalloc.so.2 2>/dev/null | head -n1); if [ -n \"$JEMALLOC\" ]; then export LD_PRELOAD=\"$JEMALLOC\"; fi; exec bundle exec thrust bundle exec puma -C config/puma.rb"]
