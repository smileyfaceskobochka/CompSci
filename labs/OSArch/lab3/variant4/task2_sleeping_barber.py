"""Задача 2 варианта 4: спящий парикмахер на семафорных примитивах.

Классическая схема:

* ``customers`` — семафор «есть клиенты» (парикмахер спит на нём);
* ``barbers``   — семафор «парикмахер готов» (клиент ждёт его);
* ``mutex``     — защита счётчика ожидающих клиентов.

В зале ``CHAIRS`` кресел для ожидания. Если все кресла заняты, клиент уходит
необслуженным.
"""

from __future__ import annotations

import threading

from sync_utils import PauseGate, StopRequested, UiBus


class Task2SleepingBarber:
    CHAIRS = 3

    def __init__(self, ui: UiBus) -> None:
        self.ui = ui

        self.mutex = threading.Lock()
        self.customers = threading.Semaphore(0)
        self.barbers = threading.Semaphore(0)

        self.waiting = 0
        self.generated = 0
        self.served = 0
        self.rejected = 0
        self.barber_state = "спит"

        self.barber_thread: threading.Thread | None = None
        self.generator_thread: threading.Thread | None = None
        self.barber_gate: PauseGate | None = None
        self.generator_gate: PauseGate | None = None

        self.barber_delay = 0.8       # длительность стрижки, с
        self.customer_interval = 0.5  # интервал прихода клиентов, с

        self._generation = 0
        self._customer_threads: list[threading.Thread] = []

    # ------------------------------------------------------------------
    # Управление потоками
    # ------------------------------------------------------------------
    def _threads_alive(self) -> bool:
        return bool(
            (self.barber_thread and self.barber_thread.is_alive())
            or (self.generator_thread and self.generator_thread.is_alive())
        )

    def start_barber(self) -> bool:
        if self.barber_thread and self.barber_thread.is_alive():
            return False
        self.barber_gate = PauseGate()
        generation = self._generation
        customers = self.customers
        barbers = self.barbers
        self.barber_thread = threading.Thread(
            target=self._barber_loop,
            args=(generation, customers, barbers, self.barber_gate),
            name="task2-barber",
            daemon=True,
        )
        self.barber_thread.start()
        self.ui.put("barber_started_thread")
        return True

    def stop_barber(self) -> None:
        if self.barber_gate:
            self.barber_gate.stop()
            self.ui.put("barber_stop_requested")

    def pause_barber(self) -> None:
        if self.barber_gate and self.barber_thread and self.barber_thread.is_alive():
            self.barber_gate.pause()
            self.ui.put("barber_paused")

    def resume_barber(self) -> None:
        if self.barber_gate:
            self.barber_gate.resume()
            self.ui.put("barber_resumed")

    def start_generator(self) -> bool:
        if self.generator_thread and self.generator_thread.is_alive():
            return False
        self.generator_gate = PauseGate()
        generation = self._generation
        self.generator_thread = threading.Thread(
            target=self._generator_loop,
            args=(generation, self.generator_gate),
            name="task2-generator",
            daemon=True,
        )
        self.generator_thread.start()
        self.ui.put("generator_started")
        return True

    def stop_generator(self) -> None:
        if self.generator_gate:
            self.generator_gate.stop()
            self.ui.put("generator_stop_requested")

    def pause_generator(self) -> None:
        if (
            self.generator_gate
            and self.generator_thread
            and self.generator_thread.is_alive()
        ):
            self.generator_gate.pause()
            self.ui.put("generator_paused")

    def resume_generator(self) -> None:
        if self.generator_gate:
            self.generator_gate.resume()
            self.ui.put("generator_resumed")

    def reset(self) -> bool:
        if self._threads_alive():
            return False
        with self.mutex:
            self._generation += 1
            self.customers = threading.Semaphore(0)
            self.barbers = threading.Semaphore(0)
            self.waiting = 0
            self.generated = 0
            self.served = 0
            self.rejected = 0
            self.barber_state = "спит"
        self.barber_thread = None
        self.generator_thread = None
        self.barber_gate = None
        self.generator_gate = None
        self._customer_threads.clear()
        self.ui.put("reset")
        return True

    # ------------------------------------------------------------------
    # Рабочие циклы
    # ------------------------------------------------------------------
    def _barber_loop(
        self,
        generation: int,
        customers: threading.Semaphore,
        barbers: threading.Semaphore,
        gate: PauseGate,
    ) -> None:
        try:
            while generation == self._generation:
                gate.checkpoint()
                if not customers.acquire(timeout=0.1):
                    continue
                if generation != self._generation:
                    return

                with self.mutex:
                    if self.waiting > 0:
                        self.waiting -= 1
                    self.barber_state = "стрижёт"
                    waiting = self.waiting

                # Сообщаем клиенту: парикмахер свободен и принял его.
                barbers.release()
                self.ui.put("barber_started", waiting=waiting)

                gate.sleep(self.barber_delay)

                with self.mutex:
                    self.served += 1
                    self.barber_state = "спит" if self.waiting == 0 else "готов"
                    served = self.served
                    waiting = self.waiting
                self.ui.put("barber_done", served=served, waiting=waiting)
        except StopRequested:
            pass
        except Exception as exc:  # noqa: BLE001 - сообщаем в UI
            self.ui.put("error", where="Парикмахер", message=str(exc))
        finally:
            with self.mutex:
                self.barber_state = "остановлен"
                waiting = self.waiting
                served = self.served
            self.ui.put("barber_finished", waiting=waiting, served=served)

    def _generator_loop(self, generation: int, gate: PauseGate) -> None:
        try:
            while generation == self._generation:
                gate.checkpoint()
                gate.sleep(self.customer_interval)

                with self.mutex:
                    self.generated += 1
                    if self.waiting < self.CHAIRS:
                        self.waiting += 1
                        accepted = True
                        self.customers.release()
                    else:
                        self.rejected += 1
                        accepted = False
                    waiting = self.waiting
                    generated = self.generated
                    rejected = self.rejected

                self.ui.put(
                    "customer_arrived",
                    accepted=accepted,
                    waiting=waiting,
                    generated=generated,
                    rejected=rejected,
                )

                if accepted:
                    barbers = self.barbers
                    t = threading.Thread(
                        target=self._customer_wait,
                        args=(barbers, generation),
                        daemon=True,
                    )
                    self._customer_threads.append(t)
                    t.start()
        except StopRequested:
            pass
        except Exception as exc:  # noqa: BLE001 - сообщаем в UI
            self.ui.put("error", where="Поток клиентов", message=str(exc))
        finally:
            with self.mutex:
                generated = self.generated
                served = self.served
                rejected = self.rejected
                waiting = self.waiting
            self.ui.put(
                "generator_finished",
                generated=generated,
                served=served,
                rejected=rejected,
                waiting=waiting,
            )

    def _customer_wait(
        self, barbers: threading.Semaphore, generation: int
    ) -> None:
        """Клиент ждёт, пока парикмахер освободится, и садится в кресло."""
        while generation == self._generation:
            if barbers.acquire(timeout=0.1):
                if generation == self._generation:
                    self.ui.put("customer_in_chair")
                return

    # ------------------------------------------------------------------
    # Состояние для интерфейса
    # ------------------------------------------------------------------
    def snapshot(self) -> dict:
        with self.mutex:
            waiting = self.waiting
            generated = self.generated
            served = self.served
            rejected = self.rejected
            barber_state = self.barber_state
        return {
            "waiting": waiting,
            "generated": generated,
            "served": served,
            "rejected": rejected,
            "barber_state": barber_state,
            "barber_alive": bool(
                self.barber_thread and self.barber_thread.is_alive()
            ),
            "generator_alive": bool(
                self.generator_thread and self.generator_thread.is_alive()
            ),
            "barber_paused": bool(self.barber_gate and self.barber_gate.paused),
            "generator_paused": bool(
                self.generator_gate and self.generator_gate.paused
            ),
            "chairs": self.CHAIRS,
        }
