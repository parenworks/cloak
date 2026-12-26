"""Check TLS and IRC readiness without logging in or joining a channel."""
import socket
import ssl
import sys


def check(host, port):
    context = ssl.create_default_context()
    with socket.create_connection((host, port), timeout=5) as tcp:
        with context.wrap_socket(tcp, server_hostname=host) as client:
            client.sendall(b"CAP LS 302\r\n")
            with client.makefile("rb") as stream:
                if not stream.readline(512).startswith(b":CLoak CAP * LS :"):
                    raise RuntimeError("CLoak did not answer CAP LS")
            client.sendall(b"QUIT :Health check\r\n")
    print("PASS: certificate verified and IRC CAP LS answered")


if __name__ == "__main__":
    check(sys.argv[1], int(sys.argv[2]) if len(sys.argv) > 2 else 6697)
