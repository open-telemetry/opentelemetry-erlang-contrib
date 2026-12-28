defmodule OpentelemetryEcto.Application do
  use Application

  @impl true
  def start(_type, _args) do
    Supervisor.start_link([OpentelemetryEcto.RepoMetadataTable],
      strategy: :one_for_one,
      name: OpentelemetryEcto.Supervisor
    )
  end
end
