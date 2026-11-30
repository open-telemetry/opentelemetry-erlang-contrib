FROM elixir:1.20.5-alpine@sha256:4d35769da01630e0e623a439a6487b892f724b8698bd98fbefdd487048e5f909 as builder
RUN mix local.hex --force && mix local.rebar --force
WORKDIR /app
COPY . /app
RUN mix deps.get
RUN MIX_ENV=prod mix release

FROM elixir:1.20.5-alpine@sha256:4d35769da01630e0e623a439a6487b892f724b8698bd98fbefdd487048e5f909 as app
WORKDIR /app
COPY --from=builder /app/_build/prod/rel/basic_elixir .
CMD bin/basic_elixir start
