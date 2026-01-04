//// A module for encoding-decoding HTTP-related data.
////
//// NOTE: This is an internal module, API may change over the time.

import gleam/bit_array
import gleam/http
import gleam/http/request
import gleam/http/response
import gleam/int
import gleam/list
import gleam/option
import gleam/result
import gleam/string
import gleam/uri
import str/core as str

pub type HttpDecodeError {
  MissingHttpVersion
  MissingStatusCode
  UnknownHttpVersion(String)
  MalformedChunkedContent
  MalformedMessage
  MalformedHeaderField
}

pub type HttpEncodeOptions {
  EncodeOptions(proxy: Bool)
}

pub const default_encode_options = EncodeOptions(proxy: False)

pub fn decode_response(
  msg: String,
) -> Result(response.Response(String), HttpDecodeError) {
  // TODO: Return http_version and reason

  echo msg

  use #(_http_version, msg) <- result.try(http_version(msg))
  use #(status, msg) <- result.try(status_code(msg))
  let #(_reason, msg) = take_until_discard_crlf(msg)
  use #(headers, msg) <- result.try(headers(msg))
  let #(_, body) = take_until_discard_crlf(msg)

  let transfer_encoding = list.key_find(headers, "transfer-encoding")
  let content_length = list.key_find(headers, "content-length")

  case transfer_encoding, content_length {
    Ok(_), Ok(_) -> Error(MalformedMessage)
    Ok(coding), Error(_) if coding == "chunked" -> {
      echo body
      use #(body, _) <- result.try(
        decode_chunks(body) |> result.replace_error(MalformedChunkedContent),
      )
      Ok(response.Response(status:, headers:, body:))
    }
    Error(_), Ok(len) -> {
      use len <- result.try(
        int.base_parse(len, 10) |> result.replace_error(MalformedHeaderField),
      )
      let bytes = bit_array.from_string(body)
      let actual_len = bit_array.byte_size(bytes)

      case len, len > actual_len {
        0, False -> Ok(response.Response(status:, headers:, body:))
        _, False -> {
          use body <- result.try(bit_array.slice(bytes, at: 0, take: len))
          use body <- result.try(bit_array.to_string(body))
          Ok(response.Response(status:, headers:, body:))
        }
        _, True -> {
          let len = len - actual_len
          use body <- result.try(bit_array.slice(bytes, at: 0, take: len))
          use body <- result.try(bit_array.to_string(body))

          Ok(response.Response(status:, headers:, body:))
        }
      }
      |> result.replace_error(MalformedHeaderField)
    }
    _, _ -> Ok(response.Response(status:, headers:, body:))
  }
}

pub fn encode_request(
  request: request.Request(String),
  options: HttpEncodeOptions,
) -> String {
  let uri = request.to_uri(request)
  let method = http.method_to_string(request.method)
  let target = case request.method, options.proxy {
    http.Connect, _ ->
      request.host
      <> ":"
      <> option.unwrap(request.port, scheme_to_port(request.scheme))
      |> int.to_string
    http.Options, True ->
      http.scheme_to_string(request.scheme)
      <> "://"
      <> request.host
      <> ":"
      <> option.unwrap(request.port, scheme_to_port(request.scheme))
      |> int.to_string
    http.Options, False -> "*"
    _, True -> uri.to_string(uri)
    _, _ ->
      string.to_option(request.path)
      |> option.unwrap("/")
      <> request.query
      |> option.map(fn(query) { "&" <> query })
      |> option.unwrap("")
  }

  let headers =
    list.map(request.headers, fn(field) {
      let #(name, value) = field
      name <> ": " <> value
    })

  list.new()
  |> list.append([method <> " " <> target <> " HTTP/1.1"])
  |> list.append(headers)
  |> list.append(["", request.body])
  |> string.join(with: "\r\n")
}

fn decode_chunks(chunks: String) -> Result(#(String, String), Nil) {
  decode_chunk_loop(chunks, "")
}

fn decode_chunk_loop(
  rest: String,
  acc: String,
) -> Result(#(String, String), Nil) {
  use #(size, chunk, rest) <- result.try(decode_single_chunk(rest))
  case size {
    0 -> Ok(#(acc, rest))
    _ -> {
      let acc = acc <> chunk
      decode_chunk_loop(rest, acc)
    }
  }
}

fn decode_single_chunk(chunk: String) -> Result(#(Int, String, String), Nil) {
  let #(chunk_size, rest) = take_until_discard_crlf(chunk)
  let #(hex_size, _chunk_exts) = take_until_discard_semicolon(chunk_size)

  case str.is_hex(hex_size) {
    True -> {
      use size <- result.try(
        int.base_parse(hex_size, 16) |> result.replace_error(Nil),
      )

      let bytes = bit_array.from_string(rest)

      use taken <- result.try(bit_array.slice(bytes, at: 0, take: size))
      use taken <- result.try(bit_array.to_string(taken))

      use rest <- result.try(bit_array.slice(
        bytes,
        at: size,
        take: bit_array.byte_size(bytes) - size,
      ))
      use rest <- result.try(bit_array.to_string(rest))

      let #(_, rest) = take_until_discard_crlf(rest)

      Ok(#(size, taken, rest))
    }
    False -> Error(Nil)
  }
}

type Value(a) =
  #(a, String)

fn http_version(msg: String) -> Result(Value(String), HttpDecodeError) {
  let #(possibly_version, rest) = take_until_discard_sp(msg)
  case possibly_version {
    "HTTP/1.0" as version | "HTTP/1.1" as version ->
      Ok(#(string.crop(version, "HTTP/"), rest))
    "HTTP/" <> version -> Error(UnknownHttpVersion(version))
    _ -> Error(MissingHttpVersion)
  }
}

fn status_code(msg: String) -> Result(Value(Int), HttpDecodeError) {
  let #(possibly_status_code, rest) = take_until_discard_sp(msg)
  case str.is_numeric(possibly_status_code) {
    True -> {
      use status_code <- result.try(
        int.base_parse(possibly_status_code, 10)
        |> result.replace_error(MissingStatusCode),
      )
      Ok(#(status_code, rest))
    }
    False -> Error(MissingStatusCode)
  }
}

fn headers(
  msg: String,
) -> Result(Value(List(#(String, String))), HttpDecodeError) {
  headers_loop(msg, [])
}

fn headers_loop(
  rest: String,
  acc: List(#(String, String)),
) -> Result(Value(List(#(String, String))), HttpDecodeError) {
  case rest {
    "\r\n" <> _ -> {
      Ok(#(acc, rest))
    }
    _ -> {
      let #(line, rest) = take_until_discard_crlf(rest)
      case line {
        "" -> Error(MalformedMessage)
        _ -> {
          use header_field <- result.try(header_field(line))
          headers_loop(rest, list.append(acc, [header_field]))
        }
      }
    }
  }
}

fn header_field(line: String) -> Result(#(String, String), HttpDecodeError) {
  let field = str.splitn(line, ":", 2)
  case field {
    [name, value] -> {
      case is_field_name(name) {
        True -> {
          let value = value |> string.trim
          let name = string.lowercase(name)
          Ok(#(name, value))
        }
        False -> Error(MalformedHeaderField)
      }
    }
    _ -> Error(MalformedHeaderField)
  }
}

fn take_until_discard_sp(bin: String) -> Value(String) {
  let graphemes = string.to_graphemes(bin)
  let taken = graphemes |> list.take_while(fn(b) { b != " " })
  let rest = graphemes |> list.drop(list.length(taken) + 1)
  #(string.concat(taken), string.concat(rest))
}

fn take_until_discard_crlf(bin: String) -> Value(String) {
  let graphemes = string.to_graphemes(bin)
  let taken = graphemes |> list.take_while(fn(b) { b != "\r\n" })
  let rest = graphemes |> list.drop(list.length(taken) + 1)
  #(string.concat(taken), string.concat(rest))
}

fn take_until_discard_semicolon(text: String) -> Value(String) {
  let graphemes = string.to_graphemes(text)
  let taken = graphemes |> list.take_while(fn(b) { b != ";" })
  let rest = graphemes |> list.drop(list.length(taken) + 1)
  #(string.concat(taken), string.concat(rest))
}

fn is_field_name(text: String) -> Bool {
  string.to_graphemes(text)
  |> list.all(fn(b) { str.is_alphanumeric(b) || b == "-" })
}

fn scheme_to_port(scheme: http.Scheme) -> Int {
  case scheme {
    http.Http -> 80
    http.Https -> 443
  }
}
