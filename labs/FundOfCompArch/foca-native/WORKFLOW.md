# Workflow parity with the VGU manual / original `muu.exe`

The manual «Организация ЭВМ и систем» describes the device-control unit in
these steps. The native app keeps the same sequence.

| Manual / original action | Native `foca-muu` |
|---|---|
| `Файл → Открыть...` | `Файл → Открыть...` or CLI argument |
| `Файл → Сохранить / Сохранить как...` | same labels |
| `Файл → Создать отчет по ЛР...` | `Файл → Создать отчет по ЛР...` (UTF-8 text report) |
| `Режим → Ввода микрокоманд` | opens the «Микропрограмма УУ» window with all 64 rows |
| `Режим → Выполнения микрокоманд` | run view with current command and before/after state |
| double click on the current microcommand | toggles edit/run mode |
| `Выполнить → Микрокоманду` | step with automatic transition |
| `Выполнить → Микрокоманду без перехода` | step without automatic transition |
| `Выполнить → Микропрограмму` | continuous run |
| `Выполнить → Остановку выполнения` | pause |
| `Выполнить → Точка останова` | toggle breakpoint at current row |
| `Выполнить → Сброс` | reset PC/stack/RA-SC/Y |
| `Скорость → Высокая/Средняя/Низкая` | same three modes |
| flags `Z`, `F3`, `OVR`, `C4` | editable checkboxes |
| before/after panels | `Шина D`, `Шина Y`, `Состояние`, `РСМК`, `РА/СЦ`, `^PE ^ME ^VE ^FL`, stack 1..5 |
| debug trace | `Справка → Трасса выполнения`, F11 |

## Editing the microprogram

The original uses a memo/table of 64 rows. The native edit window shows the
same fields:

```text
D11-D0  I3-I0  A1 A0  U  CCE  C0  RLD  OE  | Z F3 OVR C4
```

Rows are edited with octal `D`, a microinstruction dropdown (`JZ`…`TWB`), the
condition dropdown (`Z`, `F3`, `OVR`, `C4`), and checkboxes for `U`, `CCE`,
`C0`, `RLD`, `OE` and the four condition inputs. This is the same information
the manual tells the student to type, just with validation and without manual
binary formatting.

## Legacy files

Old `.muu` files are migrated once:

1. original renamed to `<name>_legacy.muu`;
2. CP1251 text decoded to UTF-8;
3. new UTF-8 file written at the original path;
4. it is opened automatically.

The app never writes CP1251.
