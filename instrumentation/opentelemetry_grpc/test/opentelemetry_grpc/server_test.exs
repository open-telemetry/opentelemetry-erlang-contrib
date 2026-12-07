defmodule OpentelemetryGrpc.ServerTest do
  use ExUnit.Case, async: false
  doctest OpentelemetryGrpc.Server

  require Record

  alias OpentelemetryGrpc.TestSupport
  alias Testserver.V1.{TestService, HelloRequest}

  for {name, spec} <- Record.extract_all(from_lib: "opentelemetry/include/otel_span.hrl") do
    Record.defrecord(name, spec)
  end

  for {name, spec} <- Record.extract_all(from_lib: "opentelemetry_api/include/opentelemetry.hrl") do
    Record.defrecord(name, spec)
  end

  @test_port 50054

  setup_all do
    Application.ensure_all_started(:telemetry)
    Application.ensure_all_started(:grpc)

    port = TestSupport.start_server(@test_port)

    on_exit(fn ->
      TestSupport.stop_server(port)
    end)

    {:ok, port: port}
  end

  setup do
    :application.stop(:opentelemetry)
    :application.set_env(:opentelemetry, :tracer, :otel_tracer_default)

    :application.set_env(:opentelemetry, :processors, [
      {:otel_batch_processor, %{scheduled_delay_ms: 1, exporter: {:otel_exporter_pid, self()}}}
    ])

    :application.start(:opentelemetry)

    # the default tests expect the experimental conventions, whatever the
    # environment the suite runs in asks for
    opt_in = System.get_env("OTEL_SEMCONV_STABILITY_OPT_IN")
    System.delete_env("OTEL_SEMCONV_STABILITY_OPT_IN")

    OpentelemetryGrpc.Server.setup()

    on_exit(fn ->
      for h <- :telemetry.list_handlers([]), do: :telemetry.detach(h.id)
      restore_opt_in(opt_in)
    end)

    :ok
  end

  describe "setup/1" do
    setup do
      for h <- :telemetry.list_handlers([]), do: :telemetry.detach(h.id)

      on_exit(fn ->
        for h <- :telemetry.list_handlers([]), do: :telemetry.detach(h.id)
      end)

      :ok
    end

    test "sets up with default options" do
      :ok = OpentelemetryGrpc.Server.setup()

      assert handlers = :telemetry.list_handlers([])

      server_events = [
        [:grpc, :server, :rpc, :start],
        [:grpc, :server, :rpc, :stop],
        [:grpc, :server, :rpc, :exception]
      ]

      for event <- server_events do
        assert Enum.any?(handlers, &match?(%{event_name: ^event}, &1))
      end
    end

    test "sets up with child span relationship" do
      :ok = OpentelemetryGrpc.Server.setup(span_relationship: :child)

      assert handlers = :telemetry.list_handlers([])

      assert Enum.any?(
               handlers,
               &match?(
                 %{
                   event_name: [:grpc, :server, :rpc, :start],
                   config: %{span_relationship: :child}
                 },
                 &1
               )
             )
    end

    test "sets up with link span relationship" do
      :ok = OpentelemetryGrpc.Server.setup(span_relationship: :link)

      assert handlers = :telemetry.list_handlers([])

      assert Enum.any?(
               handlers,
               &match?(
                 %{
                   event_name: [:grpc, :server, :rpc, :start],
                   config: %{span_relationship: :link}
                 },
                 &1
               )
             )
    end

    test "sets up with none span relationship" do
      :ok = OpentelemetryGrpc.Server.setup(span_relationship: :none)

      assert handlers = :telemetry.list_handlers([])

      assert Enum.any?(
               handlers,
               &match?(
                 %{
                   event_name: [:grpc, :server, :rpc, :start],
                   config: %{span_relationship: :none}
                 },
                 &1
               )
             )
    end

    test "raises on invalid span_relationship option" do
      assert_raise NimbleOptions.ValidationError, fn ->
        OpentelemetryGrpc.Server.setup(span_relationship: :invalid)
      end
    end
  end

  describe "integration tests" do
    test "records span on gRPC server requests", %{port: port} do
      {:ok, channel} =
        TestSupport.connect_client(port,
          interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor]
        )

      request = %HelloRequest{name: "ServerTest"}

      assert {:ok, _response} = TestService.Stub.say_hello(channel, request)

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :server,
                        attributes: attributes,
                        status: status
                      )}

      assert status == :undefined

      assert :otel_attributes.map(attributes) == %{
               :"rpc.system" => :grpc,
               :"rpc.service" => "testserver.v1.TestService",
               :"rpc.method" => "SayHello",
               :"network.protocol.name" => "http",
               :"network.protocol.version" => "2",
               :"network.transport" => "tcp",
               :"rpc.grpc.status_code" => 0,
               "elixir.grpc.server_module" => "Elixir.OpentelemetryGrpc.Test.TestServer"
             }

      TestSupport.disconnect_client(channel)
    end
  end

  describe "error handling" do
    @status_cases [
      %{
        name: "TriggerOK",
        grpc_code: 0,
        expected_status: :undefined,
        extra_attrs: %{}
      },
      %{
        name: "TriggerCancelled",
        grpc_code: 1,
        expected_status: :undefined,
        extra_attrs: %{}
      },
      %{
        name: "TriggerUnknown",
        grpc_code: 2,
        expected_status: {:status, :error, "Unknown error"},
        extra_attrs: %{:"error.type" => "UNKNOWN"}
      },
      %{
        name: "TriggerInvalidArgument",
        grpc_code: 3,
        expected_status: :undefined,
        extra_attrs: %{}
      },
      %{
        name: "TriggerDeadlineExceeded",
        grpc_code: 4,
        expected_status: {:status, :error, "Deadline exceeded"},
        extra_attrs: %{:"error.type" => "DEADLINE_EXCEEDED"}
      },
      %{
        name: "TriggerNotFound",
        grpc_code: 5,
        expected_status: :undefined,
        extra_attrs: %{}
      },
      %{
        name: "TriggerAlreadyExists",
        grpc_code: 6,
        expected_status: :undefined,
        extra_attrs: %{}
      },
      %{
        name: "TriggerPermissionDenied",
        grpc_code: 7,
        expected_status: :undefined,
        extra_attrs: %{}
      },
      %{
        name: "TriggerResourceExhausted",
        grpc_code: 8,
        expected_status: :undefined,
        extra_attrs: %{}
      },
      %{
        name: "TriggerFailedPrecondition",
        grpc_code: 9,
        expected_status: :undefined,
        extra_attrs: %{}
      },
      %{
        name: "TriggerAborted",
        grpc_code: 10,
        expected_status: :undefined,
        extra_attrs: %{}
      },
      %{
        name: "TriggerOutOfRange",
        grpc_code: 11,
        expected_status: :undefined,
        extra_attrs: %{}
      },
      %{
        name: "TriggerUnimplemented",
        grpc_code: 12,
        expected_status: {:status, :error, "Unimplemented"},
        extra_attrs: %{:"error.type" => "UNIMPLEMENTED"}
      },
      %{
        name: "TriggerInternal",
        grpc_code: 13,
        expected_status: {:status, :error, "Internal error"},
        extra_attrs: %{:"error.type" => "INTERNAL"}
      },
      %{
        name: "TriggerUnavailable",
        grpc_code: 14,
        expected_status: {:status, :error, "Service unavailable"},
        extra_attrs: %{:"error.type" => "UNAVAILABLE"}
      },
      %{
        name: "TriggerDataLoss",
        grpc_code: 15,
        expected_status: {:status, :error, "Data loss"},
        extra_attrs: %{:"error.type" => "DATA_LOSS"}
      },
      %{
        name: "TriggerUnauthenticated",
        grpc_code: 16,
        expected_status: :undefined,
        extra_attrs: %{}
      }
    ]

    for test_case <- @status_cases do
      @tag test_case: test_case
      test "#{test_case.name} records the proper #{inspect(test_case.expected_status)} status", %{
        port: port,
        test_case: test_case
      } do
        {:ok, channel} =
          TestSupport.connect_client(port,
            interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor]
          )

        TestService.Stub.say_hello(channel, %HelloRequest{name: test_case.name})

        assert_receive {:span,
                        span(
                          name: "testserver.v1.TestService/SayHello",
                          kind: :server,
                          status: status,
                          attributes: attributes
                        )}

        attr_map = :otel_attributes.map(attributes)

        assert status == test_case.expected_status

        # Build expected attributes
        expected_attrs = %{
          :"rpc.system" => :grpc,
          :"rpc.service" => "testserver.v1.TestService",
          :"rpc.method" => "SayHello",
          :"network.protocol.name" => "http",
          :"network.protocol.version" => "2",
          :"network.transport" => "tcp",
          :"rpc.grpc.status_code" => test_case.grpc_code,
          "elixir.grpc.server_module" => "Elixir.OpentelemetryGrpc.Test.TestServer"
        }

        assert attr_map == Map.merge(expected_attrs, test_case.extra_attrs)
      end
    end

    test "does not record an exception event when the handler raises NOT_FOUND", %{port: port} do
      {:ok, channel} =
        TestSupport.connect_client(port,
          interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor]
        )

      request = %HelloRequest{name: "TriggerNotFound"}

      assert {:error, %GRPC.RPCError{status: 5}} = TestService.Stub.say_hello(channel, request)

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :server,
                        events: events
                      )}

      assert :otel_events.list(events) == []
    end

    test "records an exception event when the handler raises INTERNAL", %{port: port} do
      {:ok, channel} =
        TestSupport.connect_client(port,
          interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor]
        )

      request = %HelloRequest{name: "TriggerInternal"}

      assert {:error, %GRPC.RPCError{status: 13}} = TestService.Stub.say_hello(channel, request)

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :server,
                        events: events
                      )}

      assert [event(name: :exception, attributes: event_attributes)] = :otel_events.list(events)

      assert %{
               :"exception.type" => "Elixir.GRPC.RPCError",
               :"exception.message" => "Internal error"
             } = :otel_attributes.map(event_attributes)
    end

    test "records span with exception", %{port: port} do
      {:ok, channel} =
        TestSupport.connect_client(port,
          interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor]
        )

      request = %HelloRequest{name: "TriggerException"}

      assert {:error, %GRPC.RPCError{status: 2}} = TestService.Stub.say_hello(channel, request)

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :server,
                        status: status,
                        attributes: attributes,
                        events: events
                      )}

      assert :otel_attributes.map(attributes) == %{
               :"rpc.system" => :grpc,
               :"rpc.service" => "testserver.v1.TestService",
               :"rpc.method" => "SayHello",
               :"network.protocol.name" => "http",
               :"network.protocol.version" => "2",
               :"network.transport" => "tcp",
               :"rpc.grpc.status_code" => 2,
               :"error.type" => "UNKNOWN",
               "elixir.grpc.server_module" => "Elixir.OpentelemetryGrpc.Test.TestServer"
             }

      assert status == OpenTelemetry.status(:error, "Server crashed")

      assert [event(name: :exception, attributes: event_attributes)] = :otel_events.list(events)

      assert %{
               :"exception.type" => "Elixir.RuntimeError",
               :"exception.message" => "Server crashed",
               :"exception.stacktrace" => stacktrace
             } = :otel_attributes.map(event_attributes)

      assert stacktrace =~ "OpentelemetryGrpc.Test.TestServer.say_hello/2"
    end

    test "records an Erlang error as the exception it normalizes to", %{port: port} do
      {:ok, channel} =
        TestSupport.connect_client(port,
          interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor]
        )

      request = %HelloRequest{name: "TriggerErlangError"}

      assert {:error, %GRPC.RPCError{status: 2}} = TestService.Stub.say_hello(channel, request)

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :server,
                        status: status,
                        attributes: attributes,
                        events: events
                      )}

      assert status == OpenTelemetry.status(:error, "bad argument in arithmetic expression")

      assert %{:"rpc.grpc.status_code" => 2, :"error.type" => "UNKNOWN"} =
               :otel_attributes.map(attributes)

      assert [event(name: :exception, attributes: event_attributes)] = :otel_events.list(events)

      assert %{:"exception.type" => "Elixir.ArithmeticError"} =
               :otel_attributes.map(event_attributes)
    end

    for {name, kind} <- [{"TriggerThrow", :throw}, {"TriggerExit", :exit}] do
      @tag request_name: name
      test "records UNKNOWN without a description when the handler uses #{kind}",
           %{port: port, request_name: request_name} do
        {:ok, channel} =
          TestSupport.connect_client(port,
            interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor]
          )

        request = %HelloRequest{name: request_name}

        assert {:error, %GRPC.RPCError{status: 2}} = TestService.Stub.say_hello(channel, request)

        assert_receive {:span,
                        span(
                          name: "testserver.v1.TestService/SayHello",
                          kind: :server,
                          status: status,
                          attributes: attributes
                        )}

        # the thrown or exited term is arbitrary, so it does not describe the error
        assert status == OpenTelemetry.status(:error)

        assert %{:"rpc.grpc.status_code" => 2, :"error.type" => "UNKNOWN"} =
                 :otel_attributes.map(attributes)
      end
    end
  end

  describe "a handler attached without setup/1" do
    setup do
      for h <- :telemetry.list_handlers([]), do: :telemetry.detach(h.id)

      :telemetry.attach_many(
        {__MODULE__, :without_setup},
        [
          [:grpc, :server, :rpc, :start],
          [:grpc, :server, :rpc, :stop],
          [:grpc, :server, :rpc, :exception]
        ],
        &OpentelemetryGrpc.Server.handle_event/4,
        %{span_relationship: :child}
      )

      :ok
    end

    test "keeps the experimental conventions", %{port: port} do
      assert {:ok, _response} = call_say_hello(port, "ServerTest")

      assert_receive {:span, span(kind: :server, attributes: attributes)}

      assert %{:"rpc.system" => :grpc, :"rpc.grpc.status_code" => 0} =
               :otel_attributes.map(attributes)
    end
  end

  describe "OTEL_SEMCONV_STABILITY_OPT_IN=rpc" do
    setup do
      opt_in_and_setup("rpc")
    end

    test "records the stable attributes on a successful call", %{port: port} do
      assert {:ok, _response} = call_say_hello(port, "ServerTest")

      assert_receive {:span, span(kind: :server, status: :undefined, attributes: attributes)}

      assert :otel_attributes.map(attributes) == %{
               :"rpc.system.name" => "grpc",
               :"rpc.method" => "testserver.v1.TestService/SayHello",
               :"rpc.status_code" => "OK",
               :"network.protocol.name" => "http",
               :"network.protocol.version" => "2",
               "elixir.grpc.server_module" => "Elixir.OpentelemetryGrpc.Test.TestServer"
             }
    end

    test "records the status code name without failing the span on NOT_FOUND", %{port: port} do
      assert {:error, %GRPC.RPCError{status: 5}} = call_say_hello(port, "TriggerNotFound")

      assert_receive {:span, span(kind: :server, status: :undefined, attributes: attributes)}

      attributes = :otel_attributes.map(attributes)
      assert %{:"rpc.status_code" => "NOT_FOUND"} = attributes
      refute Map.has_key?(attributes, :"error.type")
    end

    test "records the status code name and error type on INTERNAL", %{port: port} do
      assert {:error, %GRPC.RPCError{status: 13}} = call_say_hello(port, "TriggerInternal")

      assert_receive {:span,
                      span(
                        kind: :server,
                        status: {:status, :error, "Internal error"},
                        attributes: attributes
                      )}

      assert %{:"rpc.status_code" => "INTERNAL", :"error.type" => "INTERNAL"} =
               :otel_attributes.map(attributes)
    end

    test "records the status code name and error type on a raised UNAVAILABLE", %{port: port} do
      assert {:error, %GRPC.RPCError{status: 14}} = call_say_hello(port, "TriggerUnavailable")

      assert_receive {:span, span(kind: :server, attributes: attributes, events: events)}

      assert %{:"rpc.status_code" => "UNAVAILABLE", :"error.type" => "UNAVAILABLE"} =
               :otel_attributes.map(attributes)

      assert [event(name: :exception)] = :otel_events.list(events)
    end

    test "records UNKNOWN when the handler raises", %{port: port} do
      assert {:error, %GRPC.RPCError{status: 2}} = call_say_hello(port, "TriggerException")

      assert_receive {:span, span(kind: :server, attributes: attributes, events: events)}

      assert %{:"rpc.status_code" => "UNKNOWN", :"error.type" => "UNKNOWN"} =
               :otel_attributes.map(attributes)

      assert [event(name: :exception)] = :otel_events.list(events)
    end

    test "records UNKNOWN when the handler throws", %{port: port} do
      assert {:error, %GRPC.RPCError{status: 2}} = call_say_hello(port, "TriggerThrow")

      assert_receive {:span, span(kind: :server, attributes: attributes)}

      assert %{:"rpc.status_code" => "UNKNOWN", :"error.type" => "UNKNOWN"} =
               :otel_attributes.map(attributes)
    end
  end

  describe "OTEL_SEMCONV_STABILITY_OPT_IN=rpc/dup" do
    setup do
      opt_in_and_setup("rpc/dup")
    end

    test "records both the experimental and the stable attributes", %{port: port} do
      assert {:ok, _response} = call_say_hello(port, "ServerTest")

      assert_receive {:span, span(kind: :server, status: :undefined, attributes: attributes)}

      assert :otel_attributes.map(attributes) == %{
               :"rpc.system" => :grpc,
               :"rpc.system.name" => "grpc",
               :"rpc.service" => "testserver.v1.TestService",
               :"rpc.method" => "testserver.v1.TestService/SayHello",
               :"rpc.grpc.status_code" => 0,
               :"rpc.status_code" => "OK",
               :"network.protocol.name" => "http",
               :"network.protocol.version" => "2",
               :"network.transport" => "tcp",
               "elixir.grpc.server_module" => "Elixir.OpentelemetryGrpc.Test.TestServer"
             }
    end

    test "records UNKNOWN in both status codes when the handler raises", %{port: port} do
      assert {:error, %GRPC.RPCError{status: 2}} = call_say_hello(port, "TriggerException")

      assert_receive {:span, span(kind: :server, attributes: attributes)}

      assert %{:"rpc.grpc.status_code" => 2, :"rpc.status_code" => "UNKNOWN"} =
               :otel_attributes.map(attributes)
    end
  end

  describe "OTEL_SEMCONV_STABILITY_OPT_IN with rpc/dup next to rpc" do
    setup do
      opt_in_and_setup("rpc,rpc/dup")
    end

    test "records both the experimental and the stable attributes", %{port: port} do
      assert {:ok, _response} = call_say_hello(port, "ServerTest")

      assert_receive {:span, span(kind: :server, status: :undefined, attributes: attributes)}

      assert :otel_attributes.map(attributes) == %{
               :"rpc.system" => :grpc,
               :"rpc.system.name" => "grpc",
               :"rpc.service" => "testserver.v1.TestService",
               :"rpc.method" => "testserver.v1.TestService/SayHello",
               :"rpc.grpc.status_code" => 0,
               :"rpc.status_code" => "OK",
               :"network.protocol.name" => "http",
               :"network.protocol.version" => "2",
               :"network.transport" => "tcp",
               "elixir.grpc.server_module" => "Elixir.OpentelemetryGrpc.Test.TestServer"
             }
    end
  end

  defp opt_in_and_setup(opt_in) do
    # the top-level setup restores the value the suite started with
    System.put_env("OTEL_SEMCONV_STABILITY_OPT_IN", opt_in)

    for h <- :telemetry.list_handlers([]), do: :telemetry.detach(h.id)
    OpentelemetryGrpc.Server.setup()

    :ok
  end

  defp call_say_hello(port, name) do
    {:ok, channel} =
      TestSupport.connect_client(port,
        interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor]
      )

    result = TestService.Stub.say_hello(channel, %HelloRequest{name: name})
    TestSupport.disconnect_client(channel)
    result
  end

  defp restore_opt_in(nil), do: System.delete_env("OTEL_SEMCONV_STABILITY_OPT_IN")
  defp restore_opt_in(opt_in), do: System.put_env("OTEL_SEMCONV_STABILITY_OPT_IN", opt_in)
end
