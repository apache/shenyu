# Licensed to the Apache Software Foundation (ASF) under one
# or more contributor license agreements.  See the NOTICE file
# distributed with this work for additional information
# regarding copyright ownership.  The ASF licenses this file
# to you under the Apache License, Version 2.0 (the
# "License"); you may not use this file except in compliance
# with the License.  You may obtain a copy of the License at
#
#   http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing,
# software distributed under the License is distributed on an
# "AS IS" BASIS, WITHOUT WARRANTIES OR CONDITIONS OF ANY
# KIND, either express or implied.  See the License for the
# specific language governing permissions and limitations
# under the License.

from concurrent import futures
import socket

import grpc
from google.protobuf import json_format
from grpc_health.v1 import health, health_pb2, health_pb2_grpc

import echo_pb2
import echo_pb2_grpc
import stream_pb2
import stream_pb2_grpc


class Echo(echo_pb2_grpc.EchoServiceServicer):
    def echo(self, request, context):
        return echo_pb2.EchoResponse(message="ReceivedHELLO", traces=[echo_pb2.Trace(host=socket.gethostname())])


class Stream(stream_pb2_grpc.StreamServiceServicer):
    def unaryFun(self, request, context):
        return stream_pb2.ResponseData(text="unaryFun response: hello gRPC")

    def serverStreamingFun(self, request, context):
        for index in range(10):
            yield stream_pb2.ResponseData(text=f"serverStreamingFun response: hello {index}")

    def clientStreamingFun(self, requests, context):
        for _ in requests:
            pass
        return stream_pb2.ResponseData(text="clientStreamingFun onCompleted")

    def bidiStreamingFun(self, requests, context):
        for _ in requests:
            yield stream_pb2.ResponseData(text="bidiStreamingFun response: hello")
        yield stream_pb2.ResponseData(text="bidiStreamingFun onCompleted")


def encode(message):
    return echo_pb2.JsonPayload(data=json_format.MessageToJson(message))


def decode(message, target):
    return json_format.Parse(message.data, target, ignore_unknown_fields=True)


class EchoJSON(echo_pb2_grpc.EchoServiceJSONServicer):
    def echo(self, request, context):
        return encode(Echo().echo(decode(request, echo_pb2.EchoRequest()), context))


class StreamJSON(stream_pb2_grpc.StreamServiceJSONServicer):
    def unaryFun(self, request, context):
        return encode(Stream().unaryFun(decode(request, stream_pb2.RequestData()), context))

    def serverStreamingFun(self, request, context):
        return map(encode, Stream().serverStreamingFun(decode(request, stream_pb2.RequestData()), context))

    def clientStreamingFun(self, requests, context):
        decoded = (decode(request, stream_pb2.RequestData()) for request in requests)
        return encode(Stream().clientStreamingFun(decoded, context))

    def bidiStreamingFun(self, requests, context):
        decoded = (decode(request, stream_pb2.RequestData()) for request in requests)
        return map(encode, Stream().bidiStreamingFun(decoded, context))


if __name__ == "__main__":
    server = grpc.server(futures.ThreadPoolExecutor())
    echo_pb2_grpc.add_EchoServiceServicer_to_server(Echo(), server)
    stream_pb2_grpc.add_StreamServiceServicer_to_server(Stream(), server)
    echo_pb2_grpc.add_EchoServiceJSONServicer_to_server(EchoJSON(), server)
    stream_pb2_grpc.add_StreamServiceJSONServicer_to_server(StreamJSON(), server)
    readiness = health.HealthServicer()
    readiness.set("", health_pb2.HealthCheckResponse.SERVING)
    health_pb2_grpc.add_HealthServicer_to_server(readiness, server)
    server.add_insecure_port("0.0.0.0:38080")
    server.start()
    server.wait_for_termination()
