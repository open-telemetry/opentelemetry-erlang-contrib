FROM elixir:1.20.5-alpine@sha256:fe198b3efe7cd206a4489d1ec043d6691bf4b95f59993714343dedf32b8bb86c as builder
RUN mix local.hex --force && mix local.rebar --force
WORKDIR /app
COPY . /app
RUN mix deps.get
RUN MIX_ENV=prod mix release

FROM elixir:1.20.5-alpine@sha256:fe198b3efe7cd206a4489d1ec043d6691bf4b95f59993714343dedf32b8bb86c as app
WORKDIR /app
COPY --from=builder /app/_build/prod/rel/basic_elixir .
CMD bin/basic_elixir start
