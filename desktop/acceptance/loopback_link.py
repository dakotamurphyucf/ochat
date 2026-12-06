"""An interruptible link to a test daemon on a literal loopback address."""

import asyncio
from concurrent.futures import Future
from contextlib import contextmanager
from threading import Thread
from urllib.parse import urlsplit


@contextmanager
def interruptible_link(endpoint, *, on_accept=None):
    """Observe new local connections before attempting the upstream relay."""
    destination = urlsplit(endpoint)
    if (destination.scheme, destination.hostname) != ("http", "127.0.0.1"):
        raise ValueError("The acceptance link requires a local HTTP fixture")
    ready = Future()
    online = True
    writers = set()

    async def pump(reader, writer):
        while block := await reader.read(65536):
            writer.write(block)
            await writer.drain()

    async def handle(reader, writer):
        writers.add(writer)
        upstream = None
        try:
            if on_accept is not None:
                on_accept()
            if not online:
                return
            source, upstream = await asyncio.open_connection(
                destination.hostname, destination.port
            )
            writers.add(upstream)
            if not online or writer.is_closing():
                return
            pumps = [
                asyncio.create_task(pump(reader, upstream)),
                asyncio.create_task(pump(source, writer)),
            ]
            try:
                await asyncio.wait(pumps, return_when=asyncio.FIRST_COMPLETED)
            finally:
                for task in pumps:
                    task.cancel()
                await asyncio.gather(*pumps, return_exceptions=True)
        except OSError:
            pass
        finally:
            for stream in (writer, upstream):
                if stream is not None:
                    writers.remove(stream)
                    stream.transport.abort()

    async def change_link(value):
        nonlocal online
        online = value
        if not online:
            for writer in writers:
                writer.transport.abort()

    async def serve():
        stop = asyncio.Event()
        async with await asyncio.start_server(handle, "127.0.0.1", 0) as server:
            ready.set_result((asyncio.get_running_loop(), stop, server.sockets[0].getsockname()[1]))
            await stop.wait()
            await change_link(False)

    def worker():
        try:
            asyncio.run(serve())
        except Exception as error:
            if not ready.done():
                ready.set_exception(error)
            else:
                raise

    thread = Thread(target=worker, name="borrowed-daemon-link")
    thread.start()
    loop, stop, port = ready.result(timeout=5)

    def set_online(value):
        asyncio.run_coroutine_threadsafe(change_link(value), loop).result(timeout=5)

    try:
        yield f"http://127.0.0.1:{port}", set_online
    finally:
        loop.call_soon_threadsafe(stop.set)
        thread.join(timeout=5)
        if thread.is_alive():
            raise RuntimeError("The owned loopback link did not close")
