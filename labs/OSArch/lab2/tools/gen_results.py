#!/usr/bin/env python3
"""Превращает вывод labsolver в файл данных Typst для отчёта.

Вход : solved.json  — вывод ./labsolver <файл задания>
Выход: results.typ  — файл с определением `#let tasks = (...)`

Использование:
    ./build/labsolver ~/.local/share/dispatcher.json /tmp/solved.json
    python3 tools/gen_results.py /tmp/solved.json results.typ
"""

import json
import sys

PAGE = 4096
TOTAL_PAGES = 256

STRATEGY_RU = {
    "FIRST_APPROPRIATE": "первый подходящий (First Fit)",
    "MOST_APPROPRIATE": "наиболее подходящий (Best Fit)",
    "LEAST_APPROPRIATE": "наименее подходящий (Worst Fit)",
    "FCFS": "FCFS (First Come First Serve)",
    "SJN": "SJN (Shortest Job Next)",
    "SRT": "SRT (Shortest Remaining Time)",
    "ROUNDROBIN": "RR (Round-Robin)",
    "WINNT": "Windows NT",
    "UNIX": "UNIX",
    "LINUXO1": "Linux O(1)",
}

STATE_RU = {
    "ACTIVE": "готов",
    "EXECUTING": "выполняется",
    "WAITING": "ожидает",
}


def pages(nbytes):
    return (nbytes + PAGE - 1) // PAGE


def pages_word(n):
    """Согласование существительного: 1 параграф, 2 параграфа, 5 параграфов."""
    if n % 100 in (11, 12, 13, 14):
        tail = "параграфов"
    elif n % 10 == 1:
        tail = "параграф"
    elif n % 10 in (2, 3, 4):
        tail = "параграфа"
    else:
        tail = "параграфов"
    return f"{n} {tail}"


def describe_request(r, kind):
    t = r["type"]
    if t == "CREATE_PROCESS":
        if kind == "MEMORY_TASK":
            return (
                f"создать процесс PID = {r['pid']}, {r['bytes']} Б "
                f"({pages_word(pages(r['bytes']))})"
            )
        return (
            f"создать процесс PID = {r['pid']}, PPID = {r['ppid']}, "
            f"приоритет {r['priority']}, базовый {r['basePriority']}"
        )
    if t == "TERMINATE_PROCESS":
        return f"завершить процесс PID = {r['pid']}"
    if t == "ALLOCATE_MEMORY":
        return f"выделить PID = {r['pid']}, {r['bytes']} Б ({pages_word(pages(r['bytes']))})"
    if t == "FREE_MEMORY":
        return f"освободить блок с адреса {r['address']} у PID = {r['pid']}"
    if t == "INIT_IO":
        return f"запрос ввода-вывода от PID = {r['pid']}"
    if t == "TERMINATE_IO":
        return f"завершение ввода-вывода PID = {r['pid']}, надбавка +{r['augment']}"
    if t == "TRANSFER_CONTROL":
        return f"передача управления ОС от PID = {r['pid']}"
    if t == "TIME_QUANTUM_EXPIRED":
        return "истёк квант времени"
    return t


def memory_map(blocks):
    """Компактная карта памяти: диапазоны страниц с владельцем."""
    parts = []
    for b in blocks:
        end = b["address"] + b["size"] - 1
        owner = "свободно" if b["pid"] == -1 else f"P{b['pid']}"
        parts.append(f"{b['address']}–{end}:{owner}")
    return ", ".join(parts) if parts else "—"


def memory_task(t):
    steps = []
    # начальное состояние памяти: один свободный блок 0/256
    prev = [{"pid": -1, "address": 0, "size": TOTAL_PAGES}]
    for i, s in enumerate(t["steps"], start=1):
        st = s["state"]
        free = ", ".join(f"{b['address']}/{b['size']}" for b in st["free_blocks"])
        changed = prev != st["blocks"]
        prev = st["blocks"]
        steps.append(
            "(n: {n}, req: {req}, chg: {chg}, map: {mp}, free: {fr})".format(
                n=i,
                req=json.dumps(describe_request(s["request"], "MEMORY_TASK"), ensure_ascii=False),
                chg="true" if changed else "false",
                mp=json.dumps(memory_map(st["blocks"]), ensure_ascii=False),
                fr=json.dumps(free if free else "—", ensure_ascii=False),
            )
        )
    return (
        "(kind: {kind}, code: {code}, strategy: {st}, steps: ({steps},))".format(
            kind=json.dumps("MEMORY_TASK"),
            code=json.dumps(t["strategy"]),
            st=json.dumps(STRATEGY_RU.get(t["strategy"], t["strategy"]), ensure_ascii=False),
            steps=",\n      ".join(steps),
        )
    )


def processes_task(t):
    steps = []
    final = None
    # начальное состояние: нет процессов, все очереди пусты
    prev = ([], [[] for _ in range(16)])
    for i, s in enumerate(t["steps"], start=1):
        st = s["state"]
        active = next(
            (p["pid"] for p in st["processes"] if p["state"] == "EXECUTING"), None
        )
        queues = [
            f"Q{i}: " + ", ".join(str(x) for x in q)
            for i, q in enumerate(st["queues"])
            if q
        ]
        snapshot = (st["processes"], st["queues"])
        changed = prev != snapshot
        prev = snapshot
        final = st
        steps.append(
            "(n: {n}, req: {req}, chg: {chg}, active: {act}, queues: {q})".format(
                n=i,
                req=json.dumps(describe_request(s["request"], "PROCESSES_TASK"), ensure_ascii=False),
                chg="true" if changed else "false",
                act=json.dumps("—" if active is None else str(active)),
                q=json.dumps("; ".join(queues) if queues else "—", ensure_ascii=False),
            )
        )

    procs = []
    if final:
        for p in final["processes"]:
            procs.append(
                "(pid: {pid}, ppid: {ppid}, state: {st}, pr: {pr}, base: {b}, t: {t}, "
                "work: {w}, left: {l})".format(
                    pid=p["pid"],
                    ppid=p["ppid"],
                    st=json.dumps(STATE_RU.get(p["state"], p["state"]), ensure_ascii=False),
                    pr=p["priority"],
                    b=p["basePriority"],
                    t=p["timer"],
                    w=p["workTime"],
                    l=p["workTime"] - p["timer"],
                )
            )

    return (
        "(kind: {kind}, code: {code}, strategy: {st}, steps: ({steps},), "
        "final: ({fin},))".format(
            kind=json.dumps("PROCESSES_TASK"),
            code=json.dumps(t["strategy"]),
            st=json.dumps(STRATEGY_RU.get(t["strategy"], t["strategy"]), ensure_ascii=False),
            steps=",\n      ".join(steps),
            fin=",\n      ".join(procs) if procs else "",
        )
    )


def main():
    if len(sys.argv) < 3:
        print("usage: gen_results.py <solved.json> <out.typ>", file=sys.stderr)
        return 2
    data = json.load(open(sys.argv[1], encoding="utf-8"))

    tasks = []
    for t in data:
        if t["type"] == "MEMORY_TASK":
            tasks.append(memory_task(t))
        else:
            tasks.append(processes_task(t))

    with open(sys.argv[2], "w", encoding="utf-8") as f:
        f.write("// ФАЙЛ СГЕНЕРИРОВАН АВТОМАТИЧЕСКИ.\n")
        f.write("// Источник: tools/gen_results.py + build/labsolver.\n")
        f.write("// После генерации нового задания в программной модели\n")
        f.write("// файл нужно пересоздать заново, руками не править.\n")
        f.write("\n#let tasks = (\n  ")
        f.write(",\n  ".join(tasks))
        f.write(",\n)\n")

    print(f"wrote {sys.argv[2]}: {len(tasks)} tasks")
    return 0


if __name__ == "__main__":
    sys.exit(main())
