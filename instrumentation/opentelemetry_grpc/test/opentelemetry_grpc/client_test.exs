defmodule OpentelemetryGrpc.ClientTest do
  use ExUnit.Case, async: false
  doctest OpentelemetryGrpc.Client

  require Record

  alias OpentelemetryGrpc.TestSupport
  alias Testserver.V1.{TestService, HelloRequest}

  for {name, spec} <- Record.extract_all(from_lib: "opentelemetry/include/otel_span.hrl") do
    Record.defrecord(name, spec)
  end

  for {name, spec} <- Record.extract_all(from_lib: "opentelemetry_api/include/opentelemetry.hrl") do
    Record.defrecord(name, spec)
  end

  @test_port 50053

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

    OpentelemetryGrpc.Client.setup()

    on_exit(fn ->
      for h <- :telemetry.list_handlers([]), do: :telemetry.detach(h.id)
      restore_opt_in(opt_in)
    end)

    :ok
  end

  describe "setup/0" do
    test "attaches telemetry handlers for client events" do
      assert handlers = :telemetry.list_handlers([])

      client_events = [
        [:grpc, :client, :rpc, :start],
        [:grpc, :client, :rpc, :stop],
        [:grpc, :client, :rpc, :exception]
      ]

      for event <- client_events do
        assert Enum.any?(handlers, &match?(%{event_name: ^event}, &1))
      end
    end
  end

  describe "integration tests" do
    test "records span on successful gRPC client requests", %{port: port} do
      {:ok, channel} =
        TestSupport.connect_client(port,
          interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor]
        )

      request = %HelloRequest{name: "ClientTest"}

      {:ok, response} = TestService.Stub.say_hello(channel, request)
      assert response.message == "Hello, ClientTest!"

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :client,
                        attributes: attributes,
                        status: status
                      )}

      assert :otel_attributes.map(attributes) == %{
               :"rpc.system" => :grpc,
               :"rpc.service" => "testserver.v1.TestService",
               :"rpc.method" => "SayHello",
               :"network.protocol.name" => "http",
               :"network.protocol.version" => "2",
               :"network.transport" => "tcp",
               :"server.address" => "127.0.0.1",
               :"server.port" => port,
               :"rpc.grpc.status_code" => 0
             }

      assert status == :undefined

      TestSupport.disconnect_client(channel)
    end

    test "records span on successful gRPC client requests with return_headers: true", %{
      port: port
    } do
      {:ok, channel} =
        TestSupport.connect_client(port,
          interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor]
        )

      request = %HelloRequest{name: "ClientTest"}

      # Test that the implementation correctly handles the 3-tuple format returned
      # when return_headers: true option is used. The gRPC stub returns
      # {:ok, response, metadata} instead of {:ok, response}, and we need to
      # ensure the status code is still properly recorded.
      {:ok, response, metadata} =
        TestService.Stub.say_hello(channel, request, return_headers: true)

      assert response.message == "Hello, ClientTest!"
      assert is_map(metadata.headers)
      assert is_map(metadata.trailers)

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :client,
                        attributes: attributes,
                        status: status
                      )}

      assert :otel_attributes.map(attributes) == %{
               :"rpc.system" => :grpc,
               :"rpc.service" => "testserver.v1.TestService",
               :"rpc.method" => "SayHello",
               :"network.protocol.name" => "http",
               :"network.protocol.version" => "2",
               :"network.transport" => "tcp",
               :"server.address" => "127.0.0.1",
               :"server.port" => port,
               :"rpc.grpc.status_code" => 0
             }

      assert status == :undefined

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
        expected_status: {:status, :error, "Client cancelled the request"},
        extra_attrs: %{:"error.type" => "CANCELLED"}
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
        expected_status: {:status, :error, "Invalid argument"},
        extra_attrs: %{:"error.type" => "INVALID_ARGUMENT"}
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
        expected_status: {:status, :error, "Not found"},
        extra_attrs: %{:"error.type" => "NOT_FOUND"}
      },
      %{
        name: "TriggerAlreadyExists",
        grpc_code: 6,
        expected_status: {:status, :error, "Already exists"},
        extra_attrs: %{:"error.type" => "ALREADY_EXISTS"}
      },
      %{
        name: "TriggerPermissionDenied",
        grpc_code: 7,
        expected_status: {:status, :error, "Permission denied"},
        extra_attrs: %{:"error.type" => "PERMISSION_DENIED"}
      },
      %{
        name: "TriggerResourceExhausted",
        grpc_code: 8,
        expected_status: {:status, :error, "Resource exhausted"},
        extra_attrs: %{:"error.type" => "RESOURCE_EXHAUSTED"}
      },
      %{
        name: "TriggerFailedPrecondition",
        grpc_code: 9,
        expected_status: {:status, :error, "Failed precondition"},
        extra_attrs: %{:"error.type" => "FAILED_PRECONDITION"}
      },
      %{
        name: "TriggerAborted",
        grpc_code: 10,
        expected_status: {:status, :error, "Aborted"},
        extra_attrs: %{:"error.type" => "ABORTED"}
      },
      %{
        name: "TriggerOutOfRange",
        grpc_code: 11,
        expected_status: {:status, :error, "Out of range"},
        extra_attrs: %{:"error.type" => "OUT_OF_RANGE"}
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
        expected_status: {:status, :error, "Unauthenticated"},
        extra_attrs: %{:"error.type" => "UNAUTHENTICATED"}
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
                          kind: :client,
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
          :"server.address" => "127.0.0.1",
          :"server.port" => port,
          :"rpc.grpc.status_code" => test_case.grpc_code
        }

        assert attr_map == Map.merge(expected_attrs, test_case.extra_attrs)

        TestSupport.disconnect_client(channel)
      end
    end

    test "records an exception event when the request fails to encode", %{port: port} do
      {:ok, channel} =
        TestSupport.connect_client(port,
          interceptors: [OpentelemetryGrpc.ContextPropagatorInterceptor]
        )

      error =
        assert_raise Protobuf.EncodeError, fn ->
          TestService.Stub.say_hello(channel, %HelloRequest{name: 123})
        end

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :client,
                        status: status,
                        attributes: attributes,
                        events: events
                      )}

      assert status == OpenTelemetry.status(:error, Exception.message(error))

      # the call failed before any status code came back
      assert %{:"error.type" => "Protobuf.EncodeError"} = :otel_attributes.map(attributes)

      assert [event(name: :exception, attributes: event_attributes)] = :otel_events.list(events)

      assert %{
               :"exception.type" => "Elixir.Protobuf.EncodeError",
               :"exception.stacktrace" => stacktrace
             } = :otel_attributes.map(event_attributes)

      assert stacktrace =~ "GRPC.Telemetry.client_span/3" or
               stacktrace =~ "GRPC.Client.Telemetry.client_span/3"

      TestSupport.disconnect_client(channel)
    end

    test "records an error type when the call fails on a disconnected channel", %{port: port} do
      {:ok, channel} = TestSupport.connect_client(port)
      TestSupport.disconnect_client(channel)

      expected_error_type =
        try do
          TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})
        catch
          :exit, _reason -> "_OTHER"
        else
          {:error, %GRPC.RPCError{status: 2}} -> "UNKNOWN"
          {:error, %GRPC.RPCError{status: 14}} -> "UNAVAILABLE"
        end

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :client,
                        status: {:status, :error, _description},
                        attributes: attributes
                      )}

      assert %{:"error.type" => ^expected_error_type} = :otel_attributes.map(attributes)
    end

    test "records an error type when the call returns an error that is not an RPCError" do
      stream = %{
        service_name: "testserver.v1.TestService",
        method_name: "SayHello",
        channel: %{host: "127.0.0.1", port: @test_port}
      }

      :telemetry.execute([:grpc, :client, :rpc, :start], %{}, %{stream: stream})

      :telemetry.execute([:grpc, :client, :rpc, :stop], %{}, %{
        stream: stream,
        result: {:error, :closed}
      })

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :client,
                        status: {:status, :error, _description},
                        attributes: attributes
                      )}

      # no status code came back to name the error by
      assert %{:"error.type" => "_OTHER"} = :otel_attributes.map(attributes)
    end

    test "records no status code when a server streaming call returns the stream" do
      stream = %{
        service_name: "testserver.v1.TestService",
        method_name: "SayHello",
        server_stream: true,
        channel: %{host: "127.0.0.1", port: @test_port}
      }

      :telemetry.execute([:grpc, :client, :rpc, :start], %{}, %{stream: stream})

      :telemetry.execute([:grpc, :client, :rpc, :stop], %{}, %{
        stream: stream,
        result: {:ok, Stream.map([], & &1)}
      })

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :client,
                        status: :undefined,
                        attributes: attributes
                      )}

      # the final status only arrives in the trailers, after the span ended
      attributes = :otel_attributes.map(attributes)
      refute Map.has_key?(attributes, :"rpc.grpc.status_code")
      refute Map.has_key?(attributes, :"error.type")
    end

    test "records no status code when a server streaming call returns the stream with headers" do
      stream = %{
        service_name: "testserver.v1.TestService",
        method_name: "SayHello",
        server_stream: true,
        channel: %{host: "127.0.0.1", port: @test_port}
      }

      :telemetry.execute([:grpc, :client, :rpc, :start], %{}, %{stream: stream})

      :telemetry.execute([:grpc, :client, :rpc, :stop], %{}, %{
        stream: stream,
        result: {:ok, Stream.map([], & &1), %{headers: %{}}}
      })

      assert_receive {:span, span(kind: :client, status: :undefined, attributes: attributes)}

      refute Map.has_key?(:otel_attributes.map(attributes), :"rpc.grpc.status_code")
    end

    test "records an error when a server streaming call fails to open" do
      stream = %{
        service_name: "testserver.v1.TestService",
        method_name: "SayHello",
        server_stream: true,
        channel: %{host: "127.0.0.1", port: @test_port}
      }

      :telemetry.execute([:grpc, :client, :rpc, :start], %{}, %{stream: stream})

      :telemetry.execute([:grpc, :client, :rpc, :stop], %{}, %{
        stream: stream,
        result: {:error, %GRPC.RPCError{status: 14, message: "Service unavailable"}}
      })

      assert_receive {:span,
                      span(
                        kind: :client,
                        status: {:status, :error, "Service unavailable"},
                        attributes: attributes
                      )}

      assert %{:"rpc.grpc.status_code" => 14, :"error.type" => "UNAVAILABLE"} =
               :otel_attributes.map(attributes)
    end

    test "records the unix socket path as the server address" do
      stream = %{
        service_name: "testserver.v1.TestService",
        method_name: "SayHello",
        channel: %{host: {:local, "/tmp/test.sock"}, port: 0}
      }

      :telemetry.execute([:grpc, :client, :rpc, :start], %{}, %{stream: stream})

      :telemetry.execute([:grpc, :client, :rpc, :stop], %{}, %{stream: stream, result: {:ok, %{}}})

      assert_receive {:span, span(kind: :client, attributes: attributes)}

      attributes = :otel_attributes.map(attributes)

      assert %{:"server.address" => "/tmp/test.sock"} = attributes

      refute Map.has_key?(attributes, :"server.port")
    end

    test "records unix as the network transport of a unix socket channel" do
      stream = %{
        service_name: "testserver.v1.TestService",
        method_name: "SayHello",
        channel: %{host: {:local, "/tmp/test.sock"}, port: 0}
      }

      :telemetry.execute([:grpc, :client, :rpc, :start], %{}, %{stream: stream})

      :telemetry.execute([:grpc, :client, :rpc, :stop], %{}, %{stream: stream, result: {:ok, %{}}})

      assert_receive {:span, span(kind: :client, attributes: attributes)}

      attributes = :otel_attributes.map(attributes)
      assert %{:"network.transport" => "unix"} = attributes
    end

    test "records a status code grpc has no name for without crashing", %{port: port} do
      channel = connect_failing_client(port, fn -> {:error, %GRPC.RPCError{status: 100}} end)

      assert {:error, %GRPC.RPCError{status: 100}} =
               TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :client,
                        status: status,
                        attributes: attributes
                      )}

      assert status == OpenTelemetry.status(:error, "gRPC error: _OTHER")

      assert %{:"rpc.grpc.status_code" => 100, :"error.type" => "_OTHER"} =
               :otel_attributes.map(attributes)

      TestSupport.disconnect_client(channel)
    end

    test "names a raised RPCError by its status code", %{port: port} do
      channel =
        connect_failing_client(port, fn ->
          raise GRPC.RPCError, status: :unavailable, message: "Service unavailable"
        end)

      assert_raise GRPC.RPCError, fn ->
        TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})
      end

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :client,
                        status: status,
                        attributes: attributes,
                        events: events
                      )}

      assert status == OpenTelemetry.status(:error, "Service unavailable")

      assert %{:"rpc.grpc.status_code" => 14, :"error.type" => "UNAVAILABLE"} =
               :otel_attributes.map(attributes)

      assert [event(name: :exception)] = :otel_events.list(events)

      TestSupport.disconnect_client(channel)
    end

    test "records an Erlang error as the exception it normalizes to", %{port: port} do
      channel = connect_failing_client(port, fn -> :erlang.error(:badarith) end)

      assert_raise ArithmeticError, fn ->
        TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})
      end

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :client,
                        status: status,
                        attributes: attributes,
                        events: events
                      )}

      assert status == OpenTelemetry.status(:error, "bad argument in arithmetic expression")
      assert %{:"error.type" => "ArithmeticError"} = :otel_attributes.map(attributes)
      assert [event(name: :exception)] = :otel_events.list(events)

      TestSupport.disconnect_client(channel)
    end

    for kind <- [:throw, :exit] do
      @tag kind: kind
      test "leaves the description empty when the call fails with #{kind}", %{
        port: port,
        kind: kind
      } do
        channel = connect_failing_client(port, fn -> apply(Kernel, kind, [:connection_gone]) end)

        assert catch_kind(kind, fn ->
                 TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})
               end) == :connection_gone

        assert_receive {:span,
                        span(
                          name: "testserver.v1.TestService/SayHello",
                          kind: :client,
                          status: status,
                          attributes: attributes
                        )}

        # the thrown or exited term is arbitrary, so it does not describe the error
        assert status == OpenTelemetry.status(:error)
        assert %{:"error.type" => "_OTHER"} = :otel_attributes.map(attributes)

        TestSupport.disconnect_client(channel)
      end
    end

    test "names a returned exception by its module and describes it by its message", %{
      port: port
    } do
      channel = connect_failing_client(port, fn -> {:error, %ArgumentError{message: "Foo"}} end)

      assert {:error, %ArgumentError{}} =
               TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})

      assert_receive {:span,
                      span(
                        name: "testserver.v1.TestService/SayHello",
                        kind: :client,
                        status: status,
                        attributes: attributes
                      )}

      assert status == OpenTelemetry.status(:error, "Foo")
      assert %{:"error.type" => "ArgumentError"} = :otel_attributes.map(attributes)

      TestSupport.disconnect_client(channel)
    end
  end

  describe "a handler attached without setup/1" do
    setup do
      for h <- :telemetry.list_handlers([]), do: :telemetry.detach(h.id)

      :telemetry.attach_many(
        {__MODULE__, :without_setup},
        [
          [:grpc, :client, :rpc, :start],
          [:grpc, :client, :rpc, :stop],
          [:grpc, :client, :rpc, :exception]
        ],
        &OpentelemetryGrpc.Client.handle_event/4,
        %{}
      )

      :ok
    end

    test "keeps the experimental conventions", %{port: port} do
      assert {:ok, _response} = call_say_hello(port, "ClientTest")

      assert_receive {:span, span(kind: :client, attributes: attributes)}

      assert %{:"rpc.system" => :grpc, :"rpc.grpc.status_code" => 0} =
               :otel_attributes.map(attributes)
    end
  end

  describe "OTEL_SEMCONV_STABILITY_OPT_IN=rpc" do
    setup do
      opt_in_and_setup("rpc")
    end

    test "records the stable attributes on a successful call", %{port: port} do
      assert {:ok, _response} = call_say_hello(port, "ClientTest")

      assert_receive {:span, span(kind: :client, status: :undefined, attributes: attributes)}

      assert :otel_attributes.map(attributes) == %{
               :"rpc.system.name" => "grpc",
               :"rpc.method" => "testserver.v1.TestService/SayHello",
               :"rpc.status_code" => "OK",
               :"network.protocol.name" => "http",
               :"network.protocol.version" => "2",
               :"server.address" => "127.0.0.1",
               :"server.port" => port
             }
    end

    test "records the status code name as the error type on NOT_FOUND", %{port: port} do
      assert {:error, %GRPC.RPCError{status: 5}} = call_say_hello(port, "TriggerNotFound")

      assert_receive {:span,
                      span(
                        kind: :client,
                        status: {:status, :error, "Not found"},
                        attributes: attributes
                      )}

      assert %{:"rpc.status_code" => "NOT_FOUND", :"error.type" => "NOT_FOUND"} =
               :otel_attributes.map(attributes)
    end

    test "does not record a status code for a server streaming call" do
      stream = %{
        service_name: "testserver.v1.TestService",
        method_name: "SayHello",
        server_stream: true,
        channel: %{host: "127.0.0.1", port: @test_port}
      }

      :telemetry.execute([:grpc, :client, :rpc, :start], %{}, %{stream: stream})

      :telemetry.execute([:grpc, :client, :rpc, :stop], %{}, %{
        stream: stream,
        result: {:ok, Stream.map([], & &1)}
      })

      assert_receive {:span, span(kind: :client, status: :undefined, attributes: attributes)}

      attributes = :otel_attributes.map(attributes)
      refute Map.has_key?(attributes, :"rpc.status_code")
      refute Map.has_key?(attributes, :"error.type")
    end

    test "does not record a status code for a server streaming call with headers" do
      stream = %{
        service_name: "testserver.v1.TestService",
        method_name: "SayHello",
        server_stream: true,
        channel: %{host: "127.0.0.1", port: @test_port}
      }

      :telemetry.execute([:grpc, :client, :rpc, :start], %{}, %{stream: stream})

      :telemetry.execute([:grpc, :client, :rpc, :stop], %{}, %{
        stream: stream,
        result: {:ok, Stream.map([], & &1), %{headers: %{}}}
      })

      assert_receive {:span, span(kind: :client, status: :undefined, attributes: attributes)}

      attributes = :otel_attributes.map(attributes)
      refute Map.has_key?(attributes, :"rpc.status_code")
      refute Map.has_key?(attributes, :"error.type")
    end

    test "records no network transport for a unix socket channel" do
      stream = %{
        service_name: "testserver.v1.TestService",
        method_name: "SayHello",
        channel: %{host: {:local, "/tmp/test.sock"}, port: 0}
      }

      :telemetry.execute([:grpc, :client, :rpc, :start], %{}, %{stream: stream})

      :telemetry.execute([:grpc, :client, :rpc, :stop], %{}, %{stream: stream, result: {:ok, %{}}})

      assert_receive {:span, span(kind: :client, attributes: attributes)}

      attributes = :otel_attributes.map(attributes)
      assert %{:"server.address" => "/tmp/test.sock"} = attributes
      refute Map.has_key?(attributes, :"server.port")
      refute Map.has_key?(attributes, :"network.transport")
    end

    test "records a status code grpc has no name for by its number", %{port: port} do
      channel = connect_failing_client(port, fn -> {:error, %GRPC.RPCError{status: 100}} end)

      assert {:error, %GRPC.RPCError{status: 100}} =
               TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})

      assert_receive {:span, span(kind: :client, attributes: attributes)}

      assert %{:"rpc.status_code" => "100", :"error.type" => "_OTHER"} =
               :otel_attributes.map(attributes)

      TestSupport.disconnect_client(channel)
    end

    test "names a raised RPCError by its status code", %{port: port} do
      channel =
        connect_failing_client(port, fn ->
          raise GRPC.RPCError, status: :unavailable, message: "Service unavailable"
        end)

      assert_raise GRPC.RPCError, fn ->
        TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})
      end

      assert_receive {:span, span(kind: :client, attributes: attributes)}

      assert %{:"rpc.status_code" => "UNAVAILABLE", :"error.type" => "UNAVAILABLE"} =
               :otel_attributes.map(attributes)

      TestSupport.disconnect_client(channel)
    end

    test "records UNKNOWN when a raised exception left no status code", %{port: port} do
      channel = connect_failing_client(port, fn -> raise ArgumentError, "boom" end)

      assert_raise ArgumentError, fn ->
        TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})
      end

      assert_receive {:span, span(kind: :client, attributes: attributes, events: events)}

      assert %{:"rpc.status_code" => "UNKNOWN", :"error.type" => "ArgumentError"} =
               :otel_attributes.map(attributes)

      assert [event(name: :exception)] = :otel_events.list(events)

      TestSupport.disconnect_client(channel)
    end

    test "records UNKNOWN when a throw left no status code", %{port: port} do
      channel = connect_failing_client(port, fn -> throw(:connection_gone) end)

      assert catch_throw(TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})) ==
               :connection_gone

      assert_receive {:span, span(kind: :client, attributes: attributes)}

      assert %{:"rpc.status_code" => "UNKNOWN", :"error.type" => "_OTHER"} =
               :otel_attributes.map(attributes)

      TestSupport.disconnect_client(channel)
    end

    test "records UNKNOWN when a returned exception carries no status code", %{port: port} do
      channel = connect_failing_client(port, fn -> {:error, %ArgumentError{message: "Foo"}} end)

      assert {:error, %ArgumentError{}} =
               TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})

      assert_receive {:span, span(kind: :client, attributes: attributes)}

      assert %{:"rpc.status_code" => "UNKNOWN", :"error.type" => "ArgumentError"} =
               :otel_attributes.map(attributes)

      TestSupport.disconnect_client(channel)
    end

    test "records UNKNOWN when a returned error carries no status code", %{port: port} do
      channel = connect_failing_client(port, fn -> {:error, :closed} end)

      assert {:error, :closed} =
               TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})

      assert_receive {:span, span(kind: :client, attributes: attributes)}

      assert %{:"rpc.status_code" => "UNKNOWN", :"error.type" => "_OTHER"} =
               :otel_attributes.map(attributes)

      TestSupport.disconnect_client(channel)
    end
  end

  describe "OTEL_SEMCONV_STABILITY_OPT_IN=rpc/dup" do
    setup do
      opt_in_and_setup("rpc/dup")
    end

    test "records both the experimental and the stable attributes", %{port: port} do
      assert {:ok, _response} = call_say_hello(port, "ClientTest")

      assert_receive {:span, span(kind: :client, status: :undefined, attributes: attributes)}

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
               :"server.address" => "127.0.0.1",
               :"server.port" => port
             }
    end

    # the experimental conventions never recorded a status code the server did
    # not send, so only the stable one gets UNKNOWN
    test "records UNKNOWN only in the stable status code when none came back", %{port: port} do
      channel = connect_failing_client(port, fn -> raise ArgumentError, "boom" end)

      assert_raise ArgumentError, fn ->
        TestService.Stub.say_hello(channel, %HelloRequest{name: "ClientTest"})
      end

      assert_receive {:span, span(kind: :client, attributes: attributes)}

      attributes = :otel_attributes.map(attributes)
      assert %{:"rpc.status_code" => "UNKNOWN"} = attributes
      refute Map.has_key?(attributes, :"rpc.grpc.status_code")

      TestSupport.disconnect_client(channel)
    end
  end

  describe "OTEL_SEMCONV_STABILITY_OPT_IN with rpc/dup next to rpc" do
    setup do
      opt_in_and_setup("rpc,rpc/dup")
    end

    test "records both the experimental and the stable attributes", %{port: port} do
      assert {:ok, _response} = call_say_hello(port, "ClientTest")

      assert_receive {:span, span(kind: :client, status: :undefined, attributes: attributes)}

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
               :"server.address" => "127.0.0.1",
               :"server.port" => port
             }
    end
  end

  defp connect_failing_client(port, fail) do
    {:ok, channel} =
      TestSupport.connect_client(port,
        interceptors: [{OpentelemetryGrpc.Test.FailingInterceptor, fail}]
      )

    channel
  end

  defp catch_kind(:throw, fun), do: catch_throw(fun.())
  defp catch_kind(:exit, fun), do: catch_exit(fun.())

  defp opt_in_and_setup(opt_in) do
    # the top-level setup restores the value the suite started with
    System.put_env("OTEL_SEMCONV_STABILITY_OPT_IN", opt_in)

    for h <- :telemetry.list_handlers([]), do: :telemetry.detach(h.id)
    OpentelemetryGrpc.Client.setup()

    :ok
  end

  defp call_say_hello(port, name) do
    {:ok, channel} = TestSupport.connect_client(port)
    result = TestService.Stub.say_hello(channel, %HelloRequest{name: name})
    TestSupport.disconnect_client(channel)
    result
  end

  defp restore_opt_in(nil), do: System.delete_env("OTEL_SEMCONV_STABILITY_OPT_IN")
  defp restore_opt_in(opt_in), do: System.put_env("OTEL_SEMCONV_STABILITY_OPT_IN", opt_in)
end
