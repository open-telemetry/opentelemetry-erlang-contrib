defmodule OpentelemetryGrpc.SemConvTest do
  use ExUnit.Case, async: false

  alias OpentelemetryGrpc.SemConv

  setup do
    opt_in = System.get_env("OTEL_SEMCONV_STABILITY_OPT_IN")

    on_exit(fn ->
      case opt_in do
        nil -> System.delete_env("OTEL_SEMCONV_STABILITY_OPT_IN")
        opt_in -> System.put_env("OTEL_SEMCONV_STABILITY_OPT_IN", opt_in)
      end
    end)

    :ok
  end

  describe "stability/0" do
    test "keeps the experimental conventions when the variable is unset" do
      System.delete_env("OTEL_SEMCONV_STABILITY_OPT_IN")
      assert SemConv.stability() == :experimental
    end

    for {opt_in, stability} <- [
          {"", :experimental},
          {"http", :experimental},
          {"http/dup", :experimental},
          {"rpc", :stable},
          {" rpc , http", :stable},
          {"http,rpc", :stable},
          {"rpc/dup", :dup},
          {"rpc,rpc/dup", :dup},
          {"rpc/dup,rpc", :dup},
          {"http, rpc/dup", :dup}
        ] do
      @tag opt_in: opt_in, stability: stability
      test "reads #{inspect(opt_in)} as #{stability}", %{opt_in: opt_in, stability: stability} do
        System.put_env("OTEL_SEMCONV_STABILITY_OPT_IN", opt_in)
        assert SemConv.stability() == stability
      end
    end
  end

  describe "status_code_attributes/2" do
    test "names a status code by its gRPC name" do
      assert SemConv.status_code_attributes(:stable, 5) == %{"rpc.status_code": "NOT_FOUND"}
    end

    test "falls back to the number for a status code grpc has no name for" do
      assert SemConv.status_code_attributes(:stable, 100) == %{"rpc.status_code": "100"}
    end

    test "does not raise for a status that is not a number" do
      assert SemConv.status_code_attributes(:stable, nil) == %{"rpc.status_code": "_OTHER"}

      assert SemConv.status_code_attributes(:dup, nil) == %{
               "rpc.grpc.status_code": nil,
               "rpc.status_code": "_OTHER"
             }
    end
  end
end
