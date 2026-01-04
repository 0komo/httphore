import gleam/bit_array
import gleam/bytes_tree
import gleam/http
import gleam/http/request
import gleam/http/response
import gleam/list
import gleam/option.{type Option, None}
import gleam/result
import httphore/codec
import kafein as kafe
import mug

pub fn main() {
  let assert Ok(response) =
    http_request(
      http.Get,
      to: "http://echo.free.beeceptor.com/",
      options: default_request_options,
    )
  echo response
}

pub type RedirectStrategy {
  DontRedirect
  AlwaysRedirect
  RedirectOnly(times: Int)
}

pub type RequestOptions {
  RequestOptions(
    redirect_strategy: RedirectStrategy,
    force_redirect: Bool,
    timeout: Int,
    recv_timeout: Int,
    headers: List(#(String, String)),
    cookies: List(#(String, String)),
    body: Option(String),
  )
}

pub type RequestError(e) {
  NotAUri
  ConnectionClosed
  FailedToDecodeResponse(codec.HttpDecodeError)
  FailedToConnect(e)
  UnexpectedSocketError(mug.Error)
  UnknownError
  TimedOut
}

pub const default_request_options = RequestOptions(
  redirect_strategy: AlwaysRedirect,
  force_redirect: True,
  timeout: 1000,
  recv_timeout: 500,
  headers: [],
  cookies: [],
  body: None,
)

type RequestResult(a) =
  Result(a, RequestError(mug.ConnectError))

type SecRequestResult(a) =
  Result(a, RequestError(kafe.Error))

fn http_request(
  method: http.Method,
  to uri: String,
  options options: RequestOptions,
) -> RequestResult(response.Response(String)) {
  use request <- result.try(construct_request(method, uri, options))
  use socket <- result.try(connect(request, options))

  let request_msg =
    codec.encode_request(request, codec.default_encode_options)
    |> bytes_tree.from_string

  use _ <- try_socket_operation(mug.send_builder(socket, request_msg))
  use response_msg <- try_socket_operation(mug.receive(
    socket,
    options.recv_timeout,
  ))
  use response_msg <- result.try(
    bit_array.to_string(response_msg) |> result.replace_error(UnknownError),
  )
  use response <- result.try(
    codec.decode_response(response_msg)
    |> result.map_error(FailedToDecodeResponse),
  )

  Ok(response)
}

fn construct_request(
  method: http.Method,
  uri: String,
  options: RequestOptions,
) -> RequestResult(request.Request(String)) {
  use request <- result.try(request.to(uri) |> result.replace_error(NotAUri))
  let request =
    request
    |> request.set_body(option.unwrap(options.body, ""))
    |> request.set_method(method)
    |> request.set_header("Host", request.host)
  let request =
    list.fold(options.headers, request, fn(acc, header) {
      let #(name, value) = header
      request.set_header(acc, name, value)
    })
    |> list.fold(options.cookies, _, fn(acc, cookie) {
      let #(name, value) = cookie
      request.set_cookie(acc, name, value)
    })

  Ok(request)
}

fn connect(
  request: request.Request(String),
  options: RequestOptions,
) -> RequestResult(mug.Socket) {
  mug.new(
    request.host,
    option.unwrap(request.port, scheme_to_port(request.scheme)),
  )
  |> mug.timeout(options.timeout)
  |> mug.connect
  |> result.map_error(fn(e) {
    case e {
      mug.ConnectFailedIpv4(mug.Timeout)
      | mug.ConnectFailedIpv4(mug.Etimedout)
      | mug.ConnectFailedIpv6(mug.Timeout)
      | mug.ConnectFailedIpv6(mug.Etimedout)
      | mug.ConnectFailedBoth(mug.Timeout, mug.Timeout)
      | mug.ConnectFailedBoth(mug.Etimedout, mug.Etimedout) -> TimedOut
      _ -> FailedToConnect(e)
    }
  })
}

fn scheme_to_port(scheme: http.Scheme) -> Int {
  case scheme {
    http.Http -> 80
    http.Https -> 443
  }
}

fn try_socket_operation(
  res: Result(a, mug.Error),
  apply: fn(a) -> Result(b, RequestError(e)),
) -> Result(b, RequestError(e)) {
  let res =
    result.map_error(res, fn(e) {
      case e {
        mug.Timeout | mug.Etimedout -> TimedOut
        _ -> UnexpectedSocketError(e)
      }
    })
  result.try(res, apply)
}
