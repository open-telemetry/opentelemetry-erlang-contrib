defmodule OpentelemetryEcto.RepoMetadataTable do
  use GenServer

  def start_link(_opts) do
    GenServer.start_link(__MODULE__, [], name: __MODULE__)
  end

  def ensure_table do
    GenServer.call(__MODULE__, :ensure_table)
  end

  @impl true
  def init(_opts), do: {:ok, %{}}

  @impl true
  def handle_call(:ensure_table, _from, state) do
    if :ets.whereis(:otel_ecto_repo_meta) == :undefined do
      :ets.new(:otel_ecto_repo_meta, [:public, :named_table, :set, {:read_concurrency, true}])
    end

    {:reply, :ok, state}
  end
end
