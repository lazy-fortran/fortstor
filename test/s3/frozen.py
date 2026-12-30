"""Gateways to a server that keep the connection and let nothing through any more: frozen.py PORT. Prints two ports. The first one
takes 64 KiB of a request and no more. The second one lets requests through, but stops each answer after 64 KiB."""
import socket, sys, threading

LIMIT = 65536


def carry(a, b, limit):                         # and stops there, without closing anything
    count = 0
    while count < limit and (data := a.recv(min(65536, limit - count))):
        b.sendall(data)
        count += len(data)
    if count < limit:
        b.shutdown(socket.SHUT_WR)
    kept.append((a, b))


def serve(door, up, down):
    while True:
        near, _ = door.accept()
        far = socket.create_connection(("127.0.0.1", int(sys.argv[1])))
        for one in ((near, far, up), (far, near, down)):
            threading.Thread(target=carry, args=one, daemon=True).start()


kept, doors = [], [socket.create_server(("127.0.0.1", 0)) for _ in range(2)]
print(*(door.getsockname()[1] for door in doors), flush=True)
threading.Thread(target=serve, args=(doors[0], LIMIT, 1 << 60), daemon=True).start()
serve(doors[1], 1 << 60, LIMIT)
