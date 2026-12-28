defmodule OpentelemetryEcto.NoDatabaseMyXQLTestRepo do
  use Ecto.Repo,
    otp_app: :opentelemetry_ecto,
    adapter: Ecto.Adapters.MyXQL
end
