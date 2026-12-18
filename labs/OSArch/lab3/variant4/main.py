"""Точка входа программы по лабораторной работе №3, вариант 4.

Обычный запуск::

    python main.py

Демонстрационный режим (сам запускает задачи, делает скриншоты и закрывается)::

    python main.py --demo
"""

from __future__ import annotations

import argparse

from main_window import MainWindow


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Лабораторная работа №3, вариант 4: блокирующие переменные "
        "и спящий парикмахер."
    )
    parser.add_argument(
        "--demo",
        action="store_true",
        help="автоматически запустить задачи, сохранить скриншоты и закрыться",
    )
    args = parser.parse_args()

    app = MainWindow(demo=args.demo)
    app.mainloop()


if __name__ == "__main__":
    main()
