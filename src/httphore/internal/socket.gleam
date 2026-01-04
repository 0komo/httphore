//// A module containing abstractions over TCP and TLS socket.

import gleam/bytes_tree.{type BytesTree}
import gleam/erlang/process
import kafein as kafe
import mug

pub type Socket {
  Tcp(mug.Socket)
  Tls(kafe.SslSocket)
}

pub type Error {
  TcpError(mug.Error)
  TlsError(kafe.Error)
}

pub type SocketMessage {
  Packet(Socket, BitArray)
  SocketClosed(Socket)
  SocketError(Socket, Error)
}

pub fn receive(
  socket: Socket,
  timeout_miliseconds timeout: Int,
) -> Result(BitArray, mug.Error) {
  case socket {
    Tcp(socket) -> mug.receive(socket, timeout)
    Tls(socket) -> kafe.receive(socket, timeout)
  }
}

pub fn receive_exact(
  socket: Socket,
  byte_size size: Int,
  timeout_miliseconds timeout: Int,
) -> Result(BitArray, mug.Error) {
  case socket {
    Tcp(socket) -> mug.receive_exact(socket, size, timeout)
    Tls(socket) -> kafe.receive_exact(socket, size, timeout)
  }
}

pub fn receive_next_packet_as_message(socket: Socket) -> Nil {
  case socket {
    Tcp(socket) -> mug.receive_next_packet_as_message(socket)
    Tls(socket) -> kafe.receive_next_packet_as_message(socket)
  }
}

pub fn select_socket_messages(
  selector: process.Selector(t),
  mapper: fn(SocketMessage) -> t,
) -> process.Selector(t) {
  selector
  |> mug.select_tcp_messages(fn(m) {
    mapper(case m {
      mug.Packet(socket, data) -> Packet(Tcp(socket), data)
      mug.SocketClosed(socket) -> SocketClosed(Tcp(socket))
      mug.TcpError(socket, error) -> SocketError(Tcp(socket), TcpError(error))
    })
  })
  |> kafe.select_ssl_messages(fn(m) {
    mapper(case m {
      kafe.Packet(socket, data) -> Packet(Tls(socket), data)
      kafe.SocketClosed(socket) -> SocketClosed(Tls(socket))
      kafe.SslError(socket, error) -> SocketError(Tls(socket), TlsError(error))
    })
  })
}

pub fn send_builder(socket: Socket, data: BytesTree) -> Result(Nil, mug.Error) {
  case socket {
    Tcp(socket) -> mug.send_builder(socket, data)
    Tls(socket) -> kafe.send_builder(socket, data)
  }
}

pub fn send(socket: Socket, data: BitArray) -> Result(Nil, mug.Error) {
  send_builder(socket, bytes_tree.from_bit_array(data))
}

pub fn shutdown(socket: Socket) -> Result(Nil, mug.Error) {
  case socket {
    Tcp(socket) -> mug.shutdown(socket)
    Tls(socket) -> kafe.shutdown(socket)
  }
}
