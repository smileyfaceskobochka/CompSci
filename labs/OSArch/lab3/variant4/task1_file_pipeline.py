"""Задача 1 варианта 4: блокирующие переменные и обмен через файл.

Поток-писатель вычисляет ``Y = ln(x) / 3`` для ``x = 1..15`` и дописывает
строки ``x;Y`` в файл ``values.txt``. Поток-читатель берёт очередную строку и
накапливает сумму в ``Z``.

Доступ к файлу защищён самодельной блокирующей переменной
:class:`sync_utils.BlockingFlag`: пока один поток находится в критической
секции, второй активно ждёт освобождения флага.
"""

from __future__ import annotations

import math
import threading
from pathlib import Path

from sync_utils import BlockingFlag, PauseGate, StopRequested, UiBus


class Task1FilePipeline:
    TOTAL = 15

    def __init__(self, data_dir: Path, ui: UiBus) -> None:
        self.data_dir = Path(data_dir)
        self.file_path = self.data_dir / "values.txt"
        self.ui = ui

        self.flag = BlockingFlag()
        self.state_lock = threading.Lock()

        self.written = 0
        self.read = 0
        self.z = 0.0
        self.writer_done = threading.Event()

        self.writer_thread: threading.Thread | None = None
        self.reader_thread: threading.Thread | None = None
        self.writer_gate: PauseGate | None = None
        self.reader_gate: PauseGate | None = None

        # Задержки в секундах; меняются ползунками скорости в интерфейсе.
        self.writer_delay = 0.25
        self.reader_delay = 0.25

        self.data_dir.mkdir(parents=True, exist_ok=True)
        if self.file_path.exists():
            self.file_path.unlink()

    # ------------------------------------------------------------------
    # Управление потоками
    # ------------------------------------------------------------------
    def _threads_alive(self) -> bool:
        return bool(
            (self.writer_thread and self.writer_thread.is_alive())
            or (self.reader_thread and self.reader_thread.is_alive())
        )

    def start_writer(self) -> bool:
        if self.writer_thread and self.writer_thread.is_alive():
            return False
        with self.state_lock:
            if self.written >= self.TOTAL:
                return False
        self.data_dir.mkdir(parents=True, exist_ok=True)
        self.writer_done.clear()
        self.writer_gate = PauseGate()
        self.writer_thread = threading.Thread(
            target=self._writer_loop, name="task1-writer", daemon=True
        )
        self.writer_thread.start()
        self.ui.put("writer_started")
        return True

    def stop_writer(self) -> None:
        if self.writer_gate:
            self.writer_gate.stop()
            self.ui.put("writer_stop_requested")

    def pause_writer(self) -> None:
        if self.writer_gate and self.writer_thread and self.writer_thread.is_alive():
            self.writer_gate.pause()
            self.ui.put("writer_paused")

    def resume_writer(self) -> None:
        if self.writer_gate:
            self.writer_gate.resume()
            self.ui.put("writer_resumed")

    def start_reader(self) -> bool:
        if self.reader_thread and self.reader_thread.is_alive():
            return False
        with self.state_lock:
            if self.read >= self.TOTAL:
                return False
        self.reader_gate = PauseGate()
        self.reader_thread = threading.Thread(
            target=self._reader_loop, name="task1-reader", daemon=True
        )
        self.reader_thread.start()
        self.ui.put("reader_started")
        return True

    def stop_reader(self) -> None:
        if self.reader_gate:
            self.reader_gate.stop()
            self.ui.put("reader_stop_requested")

    def pause_reader(self) -> None:
        if self.reader_gate and self.reader_thread and self.reader_thread.is_alive():
            self.reader_gate.pause()
            self.ui.put("reader_paused")

    def resume_reader(self) -> None:
        if self.reader_gate:
            self.reader_gate.resume()
            self.ui.put("reader_resumed")

    def reset(self) -> bool:
        if self._threads_alive():
            return False
        with self.state_lock:
            self.written = 0
            self.read = 0
            self.z = 0.0
            self.flag = BlockingFlag()
            if self.file_path.exists():
                self.file_path.unlink()
        self.writer_done.clear()
        self.writer_thread = None
        self.reader_thread = None
        self.writer_gate = None
        self.reader_gate = None
        self.ui.put("reset")
        return True

    # ------------------------------------------------------------------
    # Рабочие циклы
    # ------------------------------------------------------------------
    def _writer_loop(self) -> None:
        gate = self.writer_gate
        assert gate is not None
        try:
            with self.state_lock:
                start_x = self.written + 1
            for x in range(start_x, self.TOTAL + 1):
                gate.checkpoint()
                y = math.log(x) / 3.0

                # Критическая секция: файл и счётчик written.
                self.flag.enter()
                try:
                    self.data_dir.mkdir(parents=True, exist_ok=True)
                    with open(self.file_path, "a", encoding="utf-8", newline="\n") as f:
                        # В файл пишем с запасом точности, в интерфейсе показываем 6 знаков.
                        f.write(f"{x};{y:.9f}\n")
                        f.flush()
                    with self.state_lock:
                        self.written += 1
                finally:
                    self.flag.leave()

                self.ui.put("writer_value", x=x, y=y)
                gate.sleep(self.writer_delay)
        except StopRequested:
            pass
        except Exception as exc:  # noqa: BLE001 - сообщаем в UI
            self.ui.put("error", where="Поток-писатель", message=str(exc))
        finally:
            self.writer_done.set()
            with self.state_lock:
                written = self.written
            self.ui.put("writer_finished", written=written, total=self.TOTAL)

    def _reader_loop(self) -> None:
        gate = self.reader_gate
        assert gate is not None
        try:
            while True:
                gate.checkpoint()
                with self.state_lock:
                    written = self.written
                    read = self.read
                    writer_done = self.writer_done.is_set()

                if read >= written:
                    if writer_done and read >= written:
                        break
                    # Данных пока нет — ждём писателя.
                    gate.sleep(min(0.05, max(0.005, self.reader_delay / 5.0)))
                    continue

                # Критическая секция: читаем файл и двигаем read.
                self.flag.enter()
                try:
                    with self.state_lock:
                        written = self.written
                        read = self.read
                    if read < written:
                        try:
                            lines = self.file_path.read_text(encoding="utf-8").splitlines()
                        except OSError:
                            lines = []
                        if read < len(lines):
                            parts = lines[read].split(";")
                            if len(parts) == 2:
                                x = int(parts[0])
                                y = float(parts[1])
                                with self.state_lock:
                                    self.read += 1
                                    self.z += y
                                    read_now = self.read
                                    z_now = self.z
                                self.ui.put(
                                    "reader_value",
                                    x=x,
                                    y=y,
                                    z=z_now,
                                    read=read_now,
                                )
                finally:
                    self.flag.leave()

                gate.sleep(self.reader_delay)
        except StopRequested:
            pass
        except Exception as exc:  # noqa: BLE001 - сообщаем в UI
            self.ui.put("error", where="Поток-читатель", message=str(exc))
        finally:
            with self.state_lock:
                read = self.read
                z = self.z
            self.ui.put("reader_finished", read=read, z=z)

    # ------------------------------------------------------------------
    # Состояние для интерфейса
    # ------------------------------------------------------------------
    def snapshot(self) -> dict:
        with self.state_lock:
            written = self.written
            read = self.read
            z = self.z
        return {
            "written": written,
            "read": read,
            "z": z,
            "total": self.TOTAL,
            "writer_alive": bool(self.writer_thread and self.writer_thread.is_alive()),
            "reader_alive": bool(self.reader_thread and self.reader_thread.is_alive()),
            "writer_paused": bool(self.writer_gate and self.writer_gate.paused),
            "reader_paused": bool(self.reader_gate and self.reader_gate.paused),
            "writer_done": self.writer_done.is_set(),
            "flag_busy": self.flag.busy,
            "flag_waiters": self.flag.waiters,
        }
