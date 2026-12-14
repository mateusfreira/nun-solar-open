#!/usr/bin/env python3
"""Serial <-> TCP bridge for a USB-RS485 adapter (Modbus RTU over TCP), stdlib only.

Runs on the machine the adapter is plugged into (mac-server) so NunSolar on another
host can talk to the battery: every byte from the TCP client goes to the serial
port and every byte from the port goes back. One client at a time; a new client
replaces the old one. If the adapter is unplugged the bridge keeps retrying.

Env: RS485_PORT (default: first /dev/cu.usbserial-* or /dev/ttyUSB*), RS485_BAUD (9600),
     RS485_LISTEN (0.0.0.0), RS485_TCP_PORT (7020).
"""
import glob, os, select, socket, sys, termios, time

BAUDS = {1200: termios.B1200, 2400: termios.B2400, 4800: termios.B4800, 9600: termios.B9600,
         19200: termios.B19200, 38400: termios.B38400, 57600: termios.B57600, 115200: termios.B115200}


def log(*a):
    print(time.strftime("%Y-%m-%d %H:%M:%S"), *a, flush=True)


def find_port():
    if os.environ.get("RS485_PORT"):
        return os.environ["RS485_PORT"]
    found = sorted(glob.glob("/dev/cu.usbserial-*") + glob.glob("/dev/ttyUSB*"))
    return found[0] if found else None


def open_serial(path, baud):
    fd = os.open(path, os.O_RDWR | os.O_NOCTTY | os.O_NONBLOCK)
    attrs = termios.tcgetattr(fd)
    attrs[0] = 0                                                   # iflag: raw
    attrs[1] = 0                                                   # oflag: raw
    attrs[2] = termios.CS8 | termios.CREAD | termios.CLOCAL        # 8N1, no flow control
    attrs[3] = 0                                                   # lflag: raw
    attrs[4] = attrs[5] = BAUDS[baud]
    attrs[6][termios.VMIN] = 0
    attrs[6][termios.VTIME] = 0
    termios.tcsetattr(fd, termios.TCSANOW, attrs)
    termios.tcflush(fd, termios.TCIOFLUSH)
    return fd


def main():
    baud = int(os.environ.get("RS485_BAUD", "9600"))
    listen = os.environ.get("RS485_LISTEN", "0.0.0.0")
    tcp_port = int(os.environ.get("RS485_TCP_PORT", "7020"))
    srv = socket.socket(socket.AF_INET, socket.SOCK_STREAM)
    srv.setsockopt(socket.SOL_SOCKET, socket.SO_REUSEADDR, 1)
    srv.bind((listen, tcp_port))
    srv.listen(4)
    log(f"listening on {listen}:{tcp_port}, {baud} baud")
    ser = None
    client = None
    while True:
        if ser is None:
            path = find_port()
            try:
                if not path:
                    raise OSError("no USB serial adapter found")
                ser = open_serial(path, baud)
                log("serial open", path)
            except OSError as e:
                log("serial unavailable:", e)
                ser = None
        socks = [srv] + ([client] if client else []) + ([ser] if ser is not None else [])
        try:
            ready, _, _ = select.select(socks, [], [], 5 if ser is None else 1)
        except (OSError, ValueError):
            ready = []
        if srv in ready:
            conn, addr = srv.accept()
            conn.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
            if client:
                client.close()
            client = conn
            log("client", addr[0])
            if ser is None:
                client.close()  # nothing to talk to: let the caller see it at once
                client = None
                continue
            termios.tcflush(ser, termios.TCIFLUSH)
        if client and client in ready:
            try:
                data = client.recv(4096)
            except OSError:
                data = b""
            if not data:
                client.close()
                client = None
            elif ser is not None:
                try:
                    os.write(ser, data)
                except OSError as e:
                    log("serial write failed:", e)
                    os.close(ser)
                    ser = None
        if ser is not None and ser in ready:
            try:
                data = os.read(ser, 4096)
            except OSError as e:
                log("serial read failed:", e)
                os.close(ser)
                ser = None
                data = b""
            if ser is not None and not data:
                # readable but empty = the adapter went away (unplugged)
                log("serial closed by the device")
                os.close(ser)
                ser = None
            if data and client:
                try:
                    client.sendall(data)
                except OSError:
                    client.close()
                    client = None


if __name__ == "__main__":
    try:
        main()
    except KeyboardInterrupt:
        sys.exit(0)
