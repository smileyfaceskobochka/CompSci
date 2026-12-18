"""Главное окно программы: две вкладки — две задачи варианта 4."""

from __future__ import annotations

import ctypes
import random
import time
import tkinter as tk
from pathlib import Path
from tkinter import ttk

from sync_utils import UiBus
from task1_file_pipeline import Task1FilePipeline
from task2_sleeping_barber import Task2SleepingBarber

# Делаем процесс DPI-aware до создания окна Tk. Иначе Windows растягивает
# готовый bitmap окна при масштабе 125/150 %, и правый край интерфейса
# обрезается.
try:
    ctypes.windll.shcore.SetProcessDpiAwareness(1)  # PROCESS_SYSTEM_DPI_AWARE
except Exception:  # noqa: BLE001 - на старых Windows shcore может отсутствовать
    try:
        ctypes.windll.user32.SetProcessDPIAware()
    except Exception:  # noqa: BLE001 - не критично для работы программы
        pass

# Новогодняя палитра: снег, хвоя, золото и красные шары.
BG = "#f3fbf6"
CARD = "#ffffff"
DARK_GREEN = "#064d2a"
GREEN = "#0b6b3a"
LIGHT_GREEN = "#d9f2e3"
RED = "#c62828"
GOLD = "#e0a800"
GOLD_LIGHT = "#fff3cd"
TEXT = "#163a2a"
SNOW = "#ffffff"


class MainWindow(tk.Tk):
    def __init__(self, demo: bool = False) -> None:
        super().__init__()
        # Масштаб интерфейса. Раньше здесь принудительно стояло tk scaling 1.0,
        # из-за чего на экранах с масштабом Windows 125–200 % шрифты получались
        # примерно в два раза мельче нужного. Теперь Tk использует реальный DPI,
        # а пиксельные размеры (отступы, высота строк, шапка) масштабируются
        # отдельно через self.ui_scale.
        dpi = self.winfo_fpixels("1i")
        self.ui_scale = max(1.0, dpi / 96.0)
        try:
            self.tk.call("tk", "scaling", dpi / 72.0)
        except tk.TclError:
            pass

        self.demo = demo
        self.base_dir = Path(__file__).resolve().parent
        self.data_dir = self.base_dir / "data"
        self.images_dir = self.base_dir / "images"
        self.data_dir.mkdir(parents=True, exist_ok=True)
        self.images_dir.mkdir(parents=True, exist_ok=True)

        scale = self.ui_scale
        screen_w = self.winfo_screenwidth()
        screen_h = self.winfo_screenheight()
        self.win_w = min(int(1500 * scale), max(1100, screen_w - int(40 * scale)))
        self.win_h = min(int(980 * scale), max(760, screen_h - int(60 * scale)))
        pos_x = max(0, (screen_w - self.win_w) // 2)
        pos_y = max(0, (screen_h - self.win_h) // 2 - int(20 * scale))

        self.title("Лабораторная работа №3 — Синхронизация процессов — Вариант 4")
        self.geometry(f"{self.win_w}x{self.win_h}+{pos_x}+{pos_y}")
        self.minsize(
            min(int(1100 * scale), self.win_w),
            min(int(760 * scale), self.win_h),
        )

        self.bus1 = UiBus()
        self.bus2 = UiBus()
        self.task1 = Task1FilePipeline(self.data_dir, self.bus1)
        self.task2 = Task2SleepingBarber(self.bus2)

        self.last_writer = ("—", "—")
        self.last_reader = ("—", "—")
        self._poll_id: str | None = None
        self._snow_id: str | None = None

        self._configure_style()
        self._build_ui()
        self._poll_id = self.after(100, self._poll)
        self.protocol("WM_DELETE_WINDOW", self._on_close)

        if demo:
            self.attributes("-topmost", True)
            self.after(600, self._start_demo)

    # ------------------------------------------------------------------
    # Построение интерфейса
    # ------------------------------------------------------------------
    def _configure_style(self) -> None:
        style = ttk.Style(self)
        # clam позволяет нормально перекрашивать ttk-виджеты
        try:
            style.theme_use("clam")
        except tk.TclError:
            pass

        s = self.ui_scale
        button_pad = (int(14 * s), int(7 * s))

        self.configure(bg=BG)
        style.configure(".", background=CARD, foreground=TEXT, font=("Segoe UI", 12))
        style.configure("TFrame", background=CARD)
        style.configure("TLabel", background=CARD, foreground=TEXT)
        style.configure("TLabelframe", background=CARD, bordercolor=GREEN, relief="groove")
        style.configure(
            "TLabelframe.Label",
            background=CARD,
            foreground=DARK_GREEN,
            font=("Segoe UI", 13, "bold"),
        )
        style.configure(
            "TButton",
            background=SNOW,
            foreground=DARK_GREEN,
            bordercolor=GREEN,
            padding=button_pad,
        )
        style.map(
            "TButton",
            background=[("active", LIGHT_GREEN), ("disabled", "#edf3ee")],
            foreground=[("disabled", "#8aa295")],
        )
        style.configure(
            "Accent.TButton",
            background=GREEN,
            foreground=SNOW,
            bordercolor=DARK_GREEN,
            padding=button_pad,
        )
        style.map(
            "Accent.TButton",
            background=[("active", DARK_GREEN), ("disabled", "#b7d8c4")],
            foreground=[("disabled", "#f0f7f2")],
        )
        style.configure(
            "Gold.TButton",
            background=GOLD,
            foreground="#3b2a00",
            bordercolor="#a97b00",
            padding=button_pad,
        )
        style.map(
            "Gold.TButton",
            background=[("active", "#c99700"), ("disabled", "#efe3bd")],
        )
        style.configure(
            "Red.TButton",
            background=RED,
            foreground=SNOW,
            bordercolor="#8e1b1b",
            padding=button_pad,
        )
        style.map(
            "Red.TButton",
            background=[("active", "#9f1f1f"), ("disabled", "#e7c1c1")],
        )
        style.configure("TNotebook", background=BG, borderwidth=0)
        style.configure(
            "TNotebook.Tab",
            background=LIGHT_GREEN,
            foreground=DARK_GREEN,
            padding=(int(20 * s), int(10 * s)),
            font=("Segoe UI", 12, "bold"),
        )
        style.map(
            "TNotebook.Tab",
            background=[("selected", GOLD), ("active", "#c8ead5")],
            foreground=[("selected", "#3b2a00")],
        )
        style.configure(
            "Treeview",
            background=SNOW,
            fieldbackground=SNOW,
            foreground=TEXT,
            rowheight=int(30 * s),
            font=("Segoe UI", 12),
        )
        style.configure(
            "Treeview.Heading",
            background=GREEN,
            foreground=SNOW,
            font=("Segoe UI", 12, "bold"),
        )
        style.map(
            "Treeview",
            background=[("selected", GOLD)],
            foreground=[("selected", "#3b2a00")],
        )
        style.configure(
            "NewYear.Horizontal.TProgressbar",
            background=RED,
            troughcolor="#e4f2e9",
            bordercolor=GREEN,
            lightcolor=RED,
            darkcolor="#8e1b1b",
            thickness=int(18 * s),
        )
        style.configure(
            "NewYear.Horizontal.TScale",
            background=CARD,
            troughcolor="#cfe8d6",
        )
        style.configure(
            "TScrollbar",
            background=LIGHT_GREEN,
            troughcolor=BG,
            arrowsize=int(14 * s),
        )

        style.configure("Header.TLabel", font=("Segoe UI", 16, "bold"))
        style.configure(
            "Big.TLabel", font=("Segoe UI", 26, "bold"), foreground=DARK_GREEN
        )
        style.configure(
            "State.TLabel", font=("Segoe UI", 14, "bold"), foreground=GREEN
        )

    def _build_ui(self) -> None:
        s = self.ui_scale

        def X(value: float) -> int:
            return int(round(value * s))

        def Y(value: float) -> int:
            return int(round(value * s))

        self.header_height = Y(120)
        self.header = tk.Canvas(
            self, height=self.header_height, bg=DARK_GREEN, highlightthickness=0
        )
        self.header.pack(fill="x")
        self.header.create_text(
            X(24),
            Y(32),
            anchor="w",
            text="❄  Лабораторная работа №3",
            fill=GOLD,
            font=("Segoe UI", 13, "bold"),
        )
        self.header.create_text(
            X(24),
            Y(68),
            anchor="w",
            text="Синхронизация процессов — Вариант 4",
            fill=SNOW,
            font=("Segoe UI", 23, "bold"),
        )
        self.header.create_text(
            X(24),
            Y(102),
            anchor="w",
            text="Блокирующие переменные  •  спящий парикмахер  •  Python / tkinter",
            fill="#c8e6c9",
            font=("Segoe UI", 12),
        )
        self.header.create_text(
            self.win_w - X(150),
            Y(68),
            anchor="e",
            text="❄  Семафоры под ёлкой  ❄",
            fill=GOLD_LIGHT,
            font=("Segoe UI", 17, "bold"),
        )
        # Гирлянда из «лампочек» по нижнему краю шапки.
        colors = ("#ff5252", "#ffd54f", "#69f0ae")
        step = max(12, X(26))
        bulb = max(6, X(8))
        garland_y = self.header_height - Y(10)
        for i, x in enumerate(range(0, self.win_w + step, step)):
            color = colors[i % len(colors)]
            self.header.create_oval(
                x, garland_y, x + bulb, garland_y + bulb, fill=color, outline=""
            )
            self.header.create_line(
                x + bulb,
                garland_y + bulb // 2,
                x + bulb + X(10),
                garland_y + bulb // 2,
                fill="#1b5e20",
                width=max(1, X(1)),
            )

        # Ёлочка с игрушками и подарками. Координаты заданы в базовых
        # пикселях и масштабируются вместе с интерфейсом.
        tree_x = self.win_w - X(58)
        shift = Y(12)

        def TY(value: float) -> int:
            return Y(value) + shift

        self.header.create_rectangle(
            tree_x - X(5), TY(78), tree_x + X(5), TY(92),
            fill="#8d5524", outline=""
        )
        self.header.create_polygon(
            tree_x - X(26), TY(82), tree_x + X(26), TY(82), tree_x, TY(44),
            fill="#2e7d32", outline="#1b5e20"
        )
        self.header.create_polygon(
            tree_x - X(20), TY(66), tree_x + X(20), TY(66), tree_x, TY(34),
            fill="#388e3c", outline="#1b5e20"
        )
        self.header.create_polygon(
            tree_x - X(14), TY(50), tree_x + X(14), TY(50), tree_x, TY(24),
            fill="#43a047", outline="#1b5e20"
        )
        self.header.create_text(
            tree_x, TY(16), text="★", fill=GOLD_LIGHT,
            font=("Segoe UI", 15, "bold")
        )
        for ox, oy, color in (
            (-11, 72, "#ff5252"),
            (9, 64, "#ffd54f"),
            (-5, 56, "#81d4fa"),
            (8, 75, "#ffd54f"),
            (0, 43, "#ff5252"),
        ):
            self.header.create_oval(
                tree_x + X(ox - 2), TY(oy - 2),
                tree_x + X(ox + 2), TY(oy + 2),
                fill=color, outline=""
            )
        self.header.create_rectangle(
            tree_x - X(24), TY(82), tree_x - X(12), TY(92),
            fill="#c62828", outline="#8e1b1b"
        )
        self.header.create_rectangle(
            tree_x - X(9), TY(84), tree_x + X(3), TY(92),
            fill="#1565c0", outline="#0d47a1"
        )
        self.header.create_rectangle(
            tree_x + X(6), TY(81), tree_x + X(18), TY(92),
            fill="#f9a825", outline="#a97b00"
        )

        self._snow_items: list[tuple[int, float]] = []
        self._snow_id = self.after(250, self._init_snow)

        footer = tk.Label(
            self,
            text="❄  Пусть потоки не гоняются, а семафоры не зависают.  ❄",
            bg=BG,
            fg=GREEN,
            font=("Segoe UI", 12, "italic"),
        )
        footer.pack(side="bottom", fill="x", pady=(0, Y(6)))

        self.notebook = ttk.Notebook(self)
        self.notebook.pack(
            fill="both", expand=True, padx=X(12), pady=Y(10)
        )

        self._build_task1_tab()
        self._build_task2_tab()

    # ---------------------- вкладка 1 --------------------------------
    def _build_task1_tab(self) -> None:
        s = self.ui_scale
        tab = ttk.Frame(self.notebook, padding=int(10 * s))
        self.notebook.add(tab, text="Задача 1 — блокирующие переменные")
        tab.columnconfigure(0, weight=1)
        tab.rowconfigure(1, weight=1)

        top = ttk.Frame(tab)
        top.grid(row=0, column=0, sticky="ew")
        top.columnconfigure(0, weight=1)
        top.columnconfigure(1, weight=1)

        writer = ttk.LabelFrame(
            top, text="❄ Поток 1 — писатель: Y = ln(x)/3", padding=int(10 * s)
        )
        writer.grid(row=0, column=0, sticky="nsew", padx=(0, int(6 * s)))
        reader = ttk.LabelFrame(
            top, text="❄ Поток 2 — читатель: сумма Z", padding=int(10 * s)
        )
        reader.grid(row=0, column=1, sticky="nsew", padx=(int(6 * s), 0))

        self.writer_state_var = tk.StringVar(value="остановлен")
        self.writer_current_var = tk.StringVar(value="x = —, Y = —")
        ttk.Label(writer, textvariable=self.writer_state_var, style="State.TLabel").pack(anchor="w")
        ttk.Label(writer, textvariable=self.writer_current_var).pack(anchor="w", pady=(2, 4))

        self.writer_speed_var = tk.DoubleVar(value=self.task1.writer_delay)
        self.writer_speed_label = ttk.Label(writer, text=f"{self.task1.writer_delay:.2f} с")
        self._make_speed(
            writer,
            caption="Задержка:",
            variable=self.writer_speed_var,
            from_=0.01,
            to=1.0,
            value_label=self.writer_speed_label,
            command=self._on_writer_speed,
        )
        (
            self.btn_writer_start,
            self.btn_writer_pause,
            self.btn_writer_resume,
            self.btn_writer_stop,
        ) = self._make_buttons(
            writer,
            self._start_writer,
            self._pause_writer,
            self._resume_writer,
            self._stop_writer,
        )

        self.reader_state_var = tk.StringVar(value="остановлен")
        self.reader_current_var = tk.StringVar(value="x = —, Y = —")
        ttk.Label(reader, textvariable=self.reader_state_var, style="State.TLabel").pack(anchor="w")
        ttk.Label(reader, textvariable=self.reader_current_var).pack(anchor="w", pady=(2, 4))

        self.reader_speed_var = tk.DoubleVar(value=self.task1.reader_delay)
        self.reader_speed_label = ttk.Label(reader, text=f"{self.task1.reader_delay:.2f} с")
        self._make_speed(
            reader,
            caption="Задержка:",
            variable=self.reader_speed_var,
            from_=0.01,
            to=1.0,
            value_label=self.reader_speed_label,
            command=self._on_reader_speed,
        )
        (
            self.btn_reader_start,
            self.btn_reader_pause,
            self.btn_reader_resume,
            self.btn_reader_stop,
        ) = self._make_buttons(
            reader,
            self._start_reader,
            self._pause_reader,
            self._resume_reader,
            self._stop_reader,
        )

        mid = ttk.Frame(tab)
        mid.grid(row=1, column=0, sticky="nsew", pady=int(8 * s))
        mid.columnconfigure(0, weight=3)
        mid.columnconfigure(1, weight=1)
        mid.rowconfigure(0, weight=1)

        tree_box = ttk.LabelFrame(
            mid, text="❄ Содержимое файла values.txt", padding=int(6 * s)
        )
        tree_box.grid(row=0, column=0, sticky="nsew", padx=(0, int(6 * s)))
        tree_box.columnconfigure(0, weight=1)
        tree_box.rowconfigure(0, weight=1)

        self.tree1 = ttk.Treeview(
            tree_box, columns=("x", "y", "status"), show="headings", height=10
        )
        self.tree1.heading("x", text="x")
        self.tree1.heading("y", text="Y = ln(x)/3")
        self.tree1.heading("status", text="Состояние")
        self.tree1.column("x", width=int(70 * s), anchor="center", stretch=False)
        self.tree1.column("y", width=int(150 * s), anchor="center", stretch=False)
        self.tree1.column("status", width=int(160 * s), anchor="center")
        self.tree1.tag_configure("read", background="#e2f0d9")
        self.tree1.grid(row=0, column=0, sticky="nsew")

        tree_scroll = ttk.Scrollbar(tree_box, orient="vertical", command=self.tree1.yview)
        tree_scroll.grid(row=0, column=1, sticky="ns")
        self.tree1.configure(yscrollcommand=tree_scroll.set)

        stats = ttk.LabelFrame(mid, text="❄ Итоги", padding=int(10 * s))
        stats.grid(row=0, column=1, sticky="nsew")
        self.z_var = tk.StringVar(value="Z = 0.000000")
        self.flag_var = tk.StringVar(value="Флаг: свободен")
        self.counters_var = tk.StringVar(value="Записано: 0 / 15\nПрочитано: 0 / 15")
        ttk.Label(stats, textvariable=self.z_var, style="Big.TLabel").pack(
            anchor="w", pady=(0, int(8 * s))
        )
        ttk.Label(stats, textvariable=self.counters_var, justify="left").pack(anchor="w")
        ttk.Label(stats, textvariable=self.flag_var, justify="left").pack(
            anchor="w", pady=(int(6 * s), int(8 * s))
        )

        self.progress1 = ttk.Progressbar(
            stats,
            maximum=self.task1.TOTAL,
            style="NewYear.Horizontal.TProgressbar",
        )
        self.progress1.pack(fill="x", pady=(0, int(8 * s)))

        self.btn_task1_reset = ttk.Button(
            stats, text="Сброс", command=self._reset_task1, style="Gold.TButton"
        )
        self.btn_task1_reset.pack(anchor="w", pady=(int(4 * s), 0))

        log_box = ttk.LabelFrame(
            tab, text="❄ Журнал задачи 1", padding=int(6 * s)
        )
        log_box.grid(row=2, column=0, sticky="ew")
        log_box.columnconfigure(0, weight=1)
        self.log1 = tk.Text(
            log_box,
            height=7,
            state="disabled",
            wrap="word",
            bg="#fffdf5",
            fg=TEXT,
            insertbackground=TEXT,
            relief="groove",
            borderwidth=1,
            font=("Consolas", 12),
        )
        self.log1.grid(row=0, column=0, sticky="nsew")
        log_scroll = ttk.Scrollbar(log_box, orient="vertical", command=self.log1.yview)
        log_scroll.grid(row=0, column=1, sticky="ns")
        self.log1.configure(yscrollcommand=log_scroll.set)

    # ---------------------- вкладка 2 --------------------------------
    def _build_task2_tab(self) -> None:
        s = self.ui_scale
        tab = ttk.Frame(self.notebook, padding=int(10 * s))
        self.notebook.add(tab, text="Задача 2 — спящий парикмахер")
        tab.columnconfigure(0, weight=1)
        tab.rowconfigure(1, weight=1)

        top = ttk.Frame(tab)
        top.grid(row=0, column=0, sticky="ew")
        top.columnconfigure(0, weight=1)
        top.columnconfigure(1, weight=1)

        barber = ttk.LabelFrame(top, text="❄ Поток-парикмахер", padding=int(10 * s))
        barber.grid(row=0, column=0, sticky="nsew", padx=(0, int(6 * s)))
        customers = ttk.LabelFrame(top, text="❄ Поток клиентов", padding=int(10 * s))
        customers.grid(row=0, column=1, sticky="nsew", padx=(int(6 * s), 0))

        self.barber_state_var = tk.StringVar(value="остановлен")
        ttk.Label(barber, textvariable=self.barber_state_var, style="State.TLabel").pack(anchor="w")
        ttk.Label(
            barber,
            text="Стрижка занимает время; парикмахер спит, когда очередь пуста.",
            wraplength=int(430 * s),
            justify="left",
        ).pack(anchor="w", pady=(int(2 * s), int(4 * s)))

        self.barber_speed_var = tk.DoubleVar(value=self.task2.barber_delay)
        self.barber_speed_label = ttk.Label(barber, text=f"{self.task2.barber_delay:.2f} с")
        self._make_speed(
            barber,
            caption="Стрижка:",
            variable=self.barber_speed_var,
            from_=0.1,
            to=3.0,
            value_label=self.barber_speed_label,
            command=self._on_barber_speed,
        )
        (
            self.btn_barber_start,
            self.btn_barber_pause,
            self.btn_barber_resume,
            self.btn_barber_stop,
        ) = self._make_buttons(
            barber,
            self._start_barber,
            self._pause_barber,
            self._resume_barber,
            self._stop_barber,
        )

        self.generator_state_var = tk.StringVar(value="остановлен")
        ttk.Label(customers, textvariable=self.generator_state_var, style="State.TLabel").pack(anchor="w")
        ttk.Label(
            customers,
            text="Если все 3 кресла заняты, клиент уходит необслуженным.",
            wraplength=int(430 * s),
            justify="left",
        ).pack(anchor="w", pady=(int(2 * s), int(4 * s)))

        self.generator_speed_var = tk.DoubleVar(value=self.task2.customer_interval)
        self.generator_speed_label = ttk.Label(customers, text=f"{self.task2.customer_interval:.2f} с")
        self._make_speed(
            customers,
            caption="Интервал:",
            variable=self.generator_speed_var,
            from_=0.1,
            to=3.0,
            value_label=self.generator_speed_label,
            command=self._on_generator_speed,
        )
        (
            self.btn_generator_start,
            self.btn_generator_pause,
            self.btn_generator_resume,
            self.btn_generator_stop,
        ) = self._make_buttons(
            customers,
            self._start_generator,
            self._pause_generator,
            self._resume_generator,
            self._stop_generator,
        )

        mid = ttk.Frame(tab)
        mid.grid(row=1, column=0, sticky="nsew", pady=int(8 * s))
        mid.columnconfigure(0, weight=1)
        mid.columnconfigure(1, weight=1)
        mid.rowconfigure(0, weight=1)

        visual = ttk.LabelFrame(
            mid, text="❄ Парикмахерская", padding=int(12 * s)
        )
        visual.grid(row=0, column=0, sticky="nsew", padx=(0, int(6 * s)))

        self.barber_big_var = tk.StringVar(value="Парикмахер: остановлен")
        ttk.Label(visual, textvariable=self.barber_big_var, style="Big.TLabel").pack(anchor="w")
        self.barber_chair_var = tk.StringVar(value="Кресло парикмахера: свободно")
        ttk.Label(visual, textvariable=self.barber_chair_var).pack(
            anchor="w", pady=(int(6 * s), int(10 * s))
        )

        chairs_title = ttk.Label(visual, text="Кресла для ожидания:")
        chairs_title.pack(anchor="w")
        self.chair_frame = ttk.Frame(visual)
        self.chair_frame.pack(anchor="w", pady=(int(4 * s), int(10 * s)))
        self.chair_labels: list[tk.Label] = []
        for i in range(self.task2.CHAIRS):
            lbl = tk.Label(
                self.chair_frame,
                text=f"❄ Кресло {i + 1}\nсвободно",
                width=13,
                height=3,
                relief="groove",
                bg="#e2f0d9",
                fg="#1e4620",
                font=("Segoe UI", 12),
            )
            lbl.grid(row=0, column=i, padx=int(4 * s))
            self.chair_labels.append(lbl)

        self.queue_var = tk.StringVar(value="Ожидают: 0")
        ttk.Label(visual, textvariable=self.queue_var, style="State.TLabel").pack(anchor="w")

        stats = ttk.LabelFrame(mid, text="❄ Счётчики", padding=int(12 * s))
        stats.grid(row=0, column=1, sticky="nsew")
        self.stats2_var = tk.StringVar(
            value="Создано клиентов: 0\nОбслужено: 0\nОтказано: 0\nОжидают: 0"
        )
        ttk.Label(stats, textvariable=self.stats2_var, justify="left").pack(anchor="w")
        self.btn_task2_reset = ttk.Button(
            stats, text="Сброс", command=self._reset_task2, style="Gold.TButton"
        )
        self.btn_task2_reset.pack(anchor="w", pady=(int(16 * s), 0))

        log_box = ttk.LabelFrame(
            tab, text="❄ Журнал задачи 2", padding=int(6 * s)
        )
        log_box.grid(row=2, column=0, sticky="ew")
        log_box.columnconfigure(0, weight=1)
        self.log2 = tk.Text(
            log_box,
            height=9,
            state="disabled",
            wrap="word",
            bg="#fffdf5",
            fg=TEXT,
            insertbackground=TEXT,
            relief="groove",
            borderwidth=1,
            font=("Consolas", 12),
        )
        self.log2.grid(row=0, column=0, sticky="nsew")
        log_scroll = ttk.Scrollbar(log_box, orient="vertical", command=self.log2.yview)
        log_scroll.grid(row=0, column=1, sticky="ns")
        self.log2.configure(yscrollcommand=log_scroll.set)

    # ------------------------------------------------------------------
    # Вспомогательные элементы
    # ------------------------------------------------------------------
    def _make_speed(
        self,
        parent: ttk.Widget,
        caption: str,
        variable: tk.DoubleVar,
        from_: float,
        to: float,
        value_label: ttk.Label,
        command,
    ) -> ttk.Scale:
        s = self.ui_scale
        row = ttk.Frame(parent)
        row.pack(fill="x", pady=(int(2 * s), 0))
        ttk.Label(row, text=caption).pack(side="left")
        scale = ttk.Scale(
            row,
            from_=from_,
            to=to,
            variable=variable,
            command=command,
            style="NewYear.Horizontal.TScale",
        )
        scale.pack(side="left", fill="x", expand=True, padx=int(6 * s))
        value_label.pack(side="right")
        return scale

    def _make_buttons(self, parent, start, pause, resume, stop):
        s = self.ui_scale
        row = ttk.Frame(parent)
        row.pack(fill="x", pady=(int(8 * s), 0))
        buttons = []
        button_styles = {
            "Запуск": "Accent.TButton",
            "Пауза": "Gold.TButton",
            "Продолжить": "Accent.TButton",
            "Останов": "Red.TButton",
        }
        for text, command in (
            ("Запуск", start),
            ("Пауза", pause),
            ("Продолжить", resume),
            ("Останов", stop),
        ):
            btn = ttk.Button(
                row,
                text=text,
                command=command,
                style=button_styles[text],
            )
            btn.pack(side="left", padx=(0, int(4 * s)))
            buttons.append(btn)
        return tuple(buttons)

    # ------------------------------------------------------------------
    # Обработчики кнопок и ползунков
    # ------------------------------------------------------------------
    def _start_writer(self) -> None:
        if not self.task1.start_writer():
            self._log(self.log1, "Писатель уже работает или уже завершил запись")

    def _pause_writer(self) -> None:
        self.task1.pause_writer()

    def _resume_writer(self) -> None:
        self.task1.resume_writer()

    def _stop_writer(self) -> None:
        self.task1.stop_writer()

    def _start_reader(self) -> None:
        if not self.task1.start_reader():
            self._log(self.log1, "Читатель уже работает или уже прочитал всё")

    def _pause_reader(self) -> None:
        self.task1.pause_reader()

    def _resume_reader(self) -> None:
        self.task1.resume_reader()

    def _stop_reader(self) -> None:
        self.task1.stop_reader()

    def _reset_task1(self) -> None:
        if not self.task1.reset():
            self._log(self.log1, "Сначала остановите оба потока")
            return
        self.last_writer = ("—", "—")
        self.last_reader = ("—", "—")
        self.tree1.delete(*self.tree1.get_children())
        self.z_var.set("Z = 0.000000")
        self._log(self.log1, "Задача 1 сброшена")

    def _start_barber(self) -> None:
        if not self.task2.start_barber():
            self._log(self.log2, "Парикмахер уже работает")

    def _pause_barber(self) -> None:
        self.task2.pause_barber()

    def _resume_barber(self) -> None:
        self.task2.resume_barber()

    def _stop_barber(self) -> None:
        self.task2.stop_barber()

    def _start_generator(self) -> None:
        if not self.task2.start_generator():
            self._log(self.log2, "Поток клиентов уже работает")

    def _pause_generator(self) -> None:
        self.task2.pause_generator()

    def _resume_generator(self) -> None:
        self.task2.resume_generator()

    def _stop_generator(self) -> None:
        self.task2.stop_generator()

    def _reset_task2(self) -> None:
        if not self.task2.reset():
            self._log(self.log2, "Сначала остановите парикмахера и поток клиентов")
            return
        self._log(self.log2, "Задача 2 сброшена")

    def _on_writer_speed(self, value: str) -> None:
        self.task1.writer_delay = float(value)
        self.writer_speed_label.config(text=f"{self.task1.writer_delay:.2f} с")

    def _on_reader_speed(self, value: str) -> None:
        self.task1.reader_delay = float(value)
        self.reader_speed_label.config(text=f"{self.task1.reader_delay:.2f} с")

    def _on_barber_speed(self, value: str) -> None:
        self.task2.barber_delay = float(value)
        self.barber_speed_label.config(text=f"{self.task2.barber_delay:.2f} с")

    def _on_generator_speed(self, value: str) -> None:
        self.task2.customer_interval = float(value)
        self.generator_speed_label.config(text=f"{self.task2.customer_interval:.2f} с")

    # ------------------------------------------------------------------
    # Периодическое обновление интерфейса
    # ------------------------------------------------------------------
    def _poll(self) -> None:
        if not self.winfo_exists():
            return
        for kind, data in self.bus1.drain():
            self._handle_task1(kind, data)
        for kind, data in self.bus2.drain():
            self._handle_task2(kind, data)
        self._refresh_task1()
        self._refresh_task2()
        self._poll_id = self.after(100, self._poll)

    def _handle_task1(self, kind: str, data: dict) -> None:
        if kind == "writer_value":
            x = data["x"]
            y = data["y"]
            self.last_writer = (x, y)
            iid = f"w{x}"
            values = (x, f"{y:.6f}", "записано")
            if self.tree1.exists(iid):
                self.tree1.item(iid, values=values)
            else:
                self.tree1.insert("", "end", iid=iid, values=values)
            self._log(self.log1, f"Писатель: x = {x}, Y = {y:.6f}")
        elif kind == "reader_value":
            x = data["x"]
            y = data["y"]
            z = data["z"]
            self.last_reader = (x, y)
            iid = f"w{x}"
            values = (x, f"{y:.6f}", "прочитано")
            if self.tree1.exists(iid):
                self.tree1.item(iid, values=values, tags=("read",))
            self.z_var.set(f"Z = {z:.6f}")
            self._log(
                self.log1,
                f"Читатель: x = {x}, Y = {y:.6f}, Z = {z:.6f}",
            )
        elif kind == "writer_started":
            self._log(self.log1, "Поток-писатель запущен")
        elif kind == "reader_started":
            self._log(self.log1, "Поток-читатель запущен")
        elif kind == "writer_paused":
            self._log(self.log1, "Поток-писатель поставлен на паузу")
        elif kind == "reader_paused":
            self._log(self.log1, "Поток-читатель поставлен на паузу")
        elif kind == "writer_resumed":
            self._log(self.log1, "Поток-писатель продолжает работу")
        elif kind == "reader_resumed":
            self._log(self.log1, "Поток-читатель продолжает работу")
        elif kind == "writer_stop_requested":
            self._log(self.log1, "Поток-писатель останавливается…")
        elif kind == "reader_stop_requested":
            self._log(self.log1, "Поток-читатель останавливается…")
        elif kind == "writer_finished":
            self._log(
                self.log1,
                f"Писатель завершил работу: записано {data['written']} из {data['total']}",
            )
        elif kind == "reader_finished":
            self._log(
                self.log1,
                f"Читатель завершил работу: прочитано {data['read']}, Z = {data['z']:.6f}",
            )
        elif kind == "reset":
            self._log(self.log1, "Сброс задачи 1")
        elif kind == "error":
            self._log(self.log1, f"Ошибка ({data['where']}): {data['message']}")

    def _handle_task2(self, kind: str, data: dict) -> None:
        if kind == "customer_arrived":
            if data["accepted"]:
                self._log(
                    self.log2,
                    f"Клиент пришёл и сел в очередь (ожидают: {data['waiting']})",
                )
            else:
                self._log(
                    self.log2,
                    f"Клиент ушёл: все {self.task2.CHAIRS} кресла заняты",
                )
        elif kind == "barber_started":
            self._log(
                self.log2,
                f"Парикмахер начал стрижку (ожидают: {data['waiting']})",
            )
        elif kind == "barber_done":
            self._log(
                self.log2,
                f"Стрижка окончена. Обслужено: {data['served']}",
            )
        elif kind == "customer_in_chair":
            self._log(self.log2, "Клиент сел в кресло парикмахера")
        elif kind == "barber_started_thread":
            self._log(self.log2, "Поток-парикмахер запущен")
        elif kind == "generator_started":
            self._log(self.log2, "Поток клиентов запущен")
        elif kind == "barber_paused":
            self._log(self.log2, "Парикмахер поставлен на паузу")
        elif kind == "generator_paused":
            self._log(self.log2, "Поток клиентов поставлен на паузу")
        elif kind == "barber_resumed":
            self._log(self.log2, "Парикмахер продолжает работу")
        elif kind == "generator_resumed":
            self._log(self.log2, "Поток клиентов продолжает работу")
        elif kind == "barber_stop_requested":
            self._log(self.log2, "Парикмахер останавливается…")
        elif kind == "generator_stop_requested":
            self._log(self.log2, "Поток клиентов останавливается…")
        elif kind == "barber_finished":
            self._log(
                self.log2,
                f"Парикмахер остановлен: обслужено {data['served']}, ожидают {data['waiting']}",
            )
        elif kind == "generator_finished":
            self._log(
                self.log2,
                f"Поток клиентов остановлен: создано {data['generated']}, "
                f"обслужено {data['served']}, отказано {data['rejected']}",
            )
        elif kind == "reset":
            self._log(self.log2, "Сброс задачи 2")
        elif kind == "error":
            self._log(self.log2, f"Ошибка ({data['where']}): {data['message']}")

    def _refresh_task1(self) -> None:
        snap = self.task1.snapshot()

        if snap["writer_alive"]:
            writer_state = "пауза" if snap["writer_paused"] else "работает"
        elif snap["writer_done"] and snap["written"] >= snap["total"]:
            writer_state = "завершён"
        else:
            writer_state = "остановлен"
        self.writer_state_var.set(f"Состояние: {writer_state}")

        if snap["reader_alive"]:
            reader_state = "пауза" if snap["reader_paused"] else "работает"
        elif snap["read"] >= snap["total"]:
            reader_state = "завершён"
        else:
            reader_state = "остановлен"
        self.reader_state_var.set(f"Состояние: {reader_state}")

        x, y = self.last_writer
        if x == "—":
            self.writer_current_var.set("x = —, Y = —")
        else:
            self.writer_current_var.set(f"x = {x}, Y = {y:.6f}")
        x, y = self.last_reader
        if x == "—":
            self.reader_current_var.set("x = —, Y = —")
        else:
            self.reader_current_var.set(f"x = {x}, Y = {y:.6f}")

        self.counters_var.set(
            f"Записано: {snap['written']} / {snap['total']}\n"
            f"Прочитано: {snap['read']} / {snap['total']}"
        )
        if snap["flag_busy"]:
            self.flag_var.set(
                f"Флаг: занят (ожидают: {snap['flag_waiters']})"
            )
        else:
            self.flag_var.set("Флаг: свободен")
        self.progress1.configure(value=snap["read"])

        self.btn_writer_start.configure(
            state="disabled"
            if snap["writer_alive"] or snap["written"] >= snap["total"]
            else "normal"
        )
        self.btn_writer_pause.configure(
            state="normal" if snap["writer_alive"] and not snap["writer_paused"] else "disabled"
        )
        self.btn_writer_resume.configure(
            state="normal" if snap["writer_alive"] and snap["writer_paused"] else "disabled"
        )
        self.btn_writer_stop.configure(
            state="normal" if snap["writer_alive"] else "disabled"
        )

        self.btn_reader_start.configure(
            state="disabled"
            if snap["reader_alive"] or snap["read"] >= snap["total"]
            else "normal"
        )
        self.btn_reader_pause.configure(
            state="normal" if snap["reader_alive"] and not snap["reader_paused"] else "disabled"
        )
        self.btn_reader_resume.configure(
            state="normal" if snap["reader_alive"] and snap["reader_paused"] else "disabled"
        )
        self.btn_reader_stop.configure(
            state="normal" if snap["reader_alive"] else "disabled"
        )

        any_alive = snap["writer_alive"] or snap["reader_alive"]
        self.btn_task1_reset.configure(state="disabled" if any_alive else "normal")

    def _refresh_task2(self) -> None:
        snap = self.task2.snapshot()

        if snap["barber_alive"]:
            barber_state = "пауза" if snap["barber_paused"] else snap["barber_state"]
        else:
            barber_state = snap["barber_state"]
        self.barber_state_var.set(f"Состояние: {barber_state}")
        self.barber_big_var.set(f"Парикмахер: {barber_state}")
        if snap["barber_state"] == "стрижёт":
            self.barber_chair_var.set("Кресло парикмахера: занято (стрижка)")
        else:
            self.barber_chair_var.set("Кресло парикмахера: свободно")

        if snap["generator_alive"]:
            generator_state = "пауза" if snap["generator_paused"] else "работает"
        else:
            generator_state = "остановлен"
        self.generator_state_var.set(f"Состояние: {generator_state}")

        for i, lbl in enumerate(self.chair_labels):
            if i < snap["waiting"]:
                lbl.configure(
                    text=f"❄ Кресло {i + 1}\nзанято",
                    bg="#f4cccc",
                    fg="#7f0000",
                )
            else:
                lbl.configure(
                    text=f"❄ Кресло {i + 1}\nсвободно",
                    bg="#e2f0d9",
                    fg="#1e4620",
                )

        self.queue_var.set(f"Ожидают: {snap['waiting']} из {snap['chairs']}")
        self.stats2_var.set(
            f"Создано клиентов: {snap['generated']}\n"
            f"Обслужено: {snap['served']}\n"
            f"Отказано: {snap['rejected']}\n"
            f"Ожидают: {snap['waiting']}"
        )

        self.btn_barber_start.configure(
            state="disabled" if snap["barber_alive"] else "normal"
        )
        self.btn_barber_pause.configure(
            state="normal" if snap["barber_alive"] and not snap["barber_paused"] else "disabled"
        )
        self.btn_barber_resume.configure(
            state="normal" if snap["barber_alive"] and snap["barber_paused"] else "disabled"
        )
        self.btn_barber_stop.configure(
            state="normal" if snap["barber_alive"] else "disabled"
        )

        self.btn_generator_start.configure(
            state="disabled" if snap["generator_alive"] else "normal"
        )
        self.btn_generator_pause.configure(
            state="normal" if snap["generator_alive"] and not snap["generator_paused"] else "disabled"
        )
        self.btn_generator_resume.configure(
            state="normal" if snap["generator_alive"] and snap["generator_paused"] else "disabled"
        )
        self.btn_generator_stop.configure(
            state="normal" if snap["generator_alive"] else "disabled"
        )

        any_alive = snap["barber_alive"] or snap["generator_alive"]
        self.btn_task2_reset.configure(state="disabled" if any_alive else "normal")

    # ------------------------------------------------------------------
    # Журнал и демонстрационный режим
    # ------------------------------------------------------------------
    def _log(self, widget: tk.Text, message: str) -> None:
        widget.configure(state="normal")
        widget.insert("end", f"[{time.strftime('%H:%M:%S')}] {message}\n")
        line_count = int(widget.index("end-1c").split(".")[0])
        if line_count > 400:
            widget.delete("1.0", "80.0")
        widget.see("end")
        widget.configure(state="disabled")

    def _init_snow(self) -> None:
        width = max(self.header.winfo_width(), 600)
        s = self.ui_scale
        for _ in range(28):
            x = random.randint(0, width)
            y = random.randint(-10, self.header_height - 4)
            size = random.choice((8, 9, 10, 11))
            item = self.header.create_text(
                x,
                y,
                text="❄",
                fill="#e3f2fd",
                font=("Segoe UI", max(8, int(size * s))),
            )
            self._snow_items.append((item, random.uniform(0.7, 1.8) * s))
        self._animate_snow()

    def _animate_snow(self) -> None:
        if not self.winfo_exists():
            return
        width = max(self.header.winfo_width(), 600)
        for item, speed in self._snow_items:
            coords = self.header.coords(item)
            if not coords:
                continue
            x, y = coords
            y += speed
            if y > self.header_height:
                y = -6
                x = random.randint(0, width)
            self.header.coords(item, x, y)
        self._snow_id = self.after(70, self._animate_snow)

    def _on_close(self) -> None:
        for after_id in (self._poll_id, self._snow_id):
            if after_id:
                try:
                    self.after_cancel(after_id)
                except tk.TclError:
                    pass
        self._poll_id = None
        self._snow_id = None
        self.destroy()

    def _start_demo(self) -> None:
        self.task1.writer_delay = 0.2
        self.task1.reader_delay = 0.45
        self.writer_speed_var.set(0.2)
        self.reader_speed_var.set(0.45)
        self.writer_speed_label.config(text="0.20 с")
        self.reader_speed_label.config(text="0.45 с")
        self.task1.start_writer()
        self.task1.start_reader()

        self.task2.barber_delay = 1.0
        self.task2.customer_interval = 0.7
        self.barber_speed_var.set(1.0)
        self.generator_speed_var.set(0.7)
        self.barber_speed_label.config(text="1.00 с")
        self.generator_speed_label.config(text="0.70 с")
        self.task2.start_barber()
        self.task2.start_generator()

        self.after(8000, lambda: self.notebook.select(0))
        self.after(8400, lambda: self._capture("task1"))
        self.after(8800, lambda: self.notebook.select(1))
        self.after(12400, lambda: self._capture("task2"))
        self.after(13200, self._on_close)

    def _capture(self, name: str) -> None:
        self.update_idletasks()
        self.update()
        try:
            from PIL import ImageGrab

            x = self.winfo_rootx()
            y = self.winfo_rooty()
            w = self.winfo_width()
            h = self.winfo_height()
            image = ImageGrab.grab(bbox=(x - 8, y - 40, x + w + 8, y + h + 8))
            path = self.images_dir / f"{name}.png"
            image.save(path)
            self._log(self.log1 if name == "task1" else self.log2, f"Скриншот сохранён: {path}")
        except Exception as exc:  # noqa: BLE001 - демо-режим не должен падать
            self._log(self.log1, f"Не удалось сделать скриншот: {exc}")
