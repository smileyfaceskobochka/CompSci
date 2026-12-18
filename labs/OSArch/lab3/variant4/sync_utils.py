"""Вспомогательные примитивы синхронизации и обмена с интерфейсом.

В модуле собраны:

* :class:`BlockingFlag` — блокирующая переменная с активным ожиданием;
* :class:`PauseGate` — пауза/остановка рабочего потока;
* :class:`UiBus` — потокобезопасная очередь событий для tkinter.
"""

from __future__ import annotations

import queue
import threading
import time


class StopRequested(Exception):
    """Сигнал потоку: нужно завершить работу."""


class BlockingFlag:
    """Блокирующая переменная (активное ожидание).

    В Python нет отдельной аппаратной инструкции ``test-and-set``, поэтому
    атомарность операции «проверить и установить» обеспечивается коротким
    захватом :class:`threading.Lock`. Сам флаг ``_busy`` и ожидание в цикле
    реализованы вручную — это и есть программная блокирующая переменная.

    Поток, которому флаг нужен, вызывает :meth:`enter` и крутится в цикле,
    пока флаг занят. Это активное ожидание (busy waiting), а не пассивная
    блокировка.
    """

    def __init__(self) -> None:
        self._busy = False
        self._guard = threading.Lock()
        self._waiters = 0

    def try_enter(self) -> bool:
        """Одна атомарная попытка занять флаг."""
        with self._guard:
            if self._busy:
                return False
            self._busy = True
            return True

    def enter(self) -> None:
        """Занять флаг, активно ожидая освобождения."""
        delay = 0.0005
        while not self.try_enter():
            with self._guard:
                self._waiters += 1
            try:
                time.sleep(delay)
            finally:
                with self._guard:
                    self._waiters -= 1
            if delay < 0.01:
                delay *= 1.5

    def leave(self) -> None:
        """Освободить флаг."""
        with self._guard:
            self._busy = False

    @property
    def busy(self) -> bool:
        with self._guard:
            return self._busy

    @property
    def waiters(self) -> int:
        with self._guard:
            return self._waiters

    def __enter__(self) -> "BlockingFlag":
        self.enter()
        return self

    def __exit__(self, exc_type, exc, tb) -> None:
        self.leave()


class PauseGate:
    """Управление паузой и остановкой одного рабочего потока.

    ``checkpoint`` вызывается в начале каждой итерации цикла. Если поток
    поставлен на паузу, вызов не возвращается, пока пауза не снята. Если
    запрошена остановка — выбрасывается :class:`StopRequested`.
    """

    def __init__(self) -> None:
        self._stop = threading.Event()
        self._resume = threading.Event()
        self._resume.set()

    def stop(self) -> None:
        self._stop.set()
        self._resume.set()

    def pause(self) -> None:
        self._resume.clear()

    def resume(self) -> None:
        self._resume.set()

    @property
    def stopped(self) -> bool:
        return self._stop.is_set()

    @property
    def paused(self) -> bool:
        return not self._resume.is_set()

    def checkpoint(self) -> None:
        """Подождать снятия паузы или выбросить StopRequested."""
        while not self._resume.wait(0.05):
            if self._stop.is_set():
                raise StopRequested
        if self._stop.is_set():
            raise StopRequested

    def sleep(self, seconds: float) -> None:
        """Задержка, которая «замирает» на паузе и прерывается остановкой."""
        remaining = max(0.0, seconds)
        while remaining > 0:
            self.checkpoint()
            step = min(remaining, 0.05)
            time.sleep(step)
            remaining -= step


class UiBus:
    """Очередь событий «поток → главный поток tkinter»."""

    def __init__(self) -> None:
        self._queue: queue.Queue[tuple[str, dict]] = queue.Queue()

    def put(self, kind: str, **data) -> None:
        self._queue.put((kind, data))

    def drain(self) -> list[tuple[str, dict]]:
        items: list[tuple[str, dict]] = []
        while True:
            try:
                items.append(self._queue.get_nowait())
            except queue.Empty:
                break
        return items
