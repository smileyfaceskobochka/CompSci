# `mou.exe` — форма `TVOPROS`

Восстановлено из RCDATA `TVOPROS` (бинарный DFM) и таблицы полей RTTI.

| Свойство | Значение |
|---|---|
| `Caption` | Вопросы |
| `ClientWidth` | 476 |
| `ClientHeight` | 192 |
| `Position` | poScreenCenter |
| `Color` | clBtnFace |
| `Font.Name` | MS Sans Serif |
| `Font.Height` | -11 |
| `Font.Charset` | DEFAULT_CHARSET |
| `OnCreate` | FormCreate |
| `OnShow` | FormShow |

## Компоненты

| # | Путь | Класс | L,T | Размер | Caption/Text | Hint | Tab | ShortCut | События |
|---|---|---|---|---|---|---|---|---|---|
| 1 | `Vopros` | `TVopros` | 211,136 | 476×192 | Вопросы |  |  |  | OnCreate→FormCreate, OnShow→FormShow |
| 2 | `Vopros/Memo1` | `TMemo` | 24,75 | 433×65 |  |  | 0 |  |  |
| 3 | `Vopros/Comments` | `TMemo` | 24,8 | 433×65 |  |  | 1 |  |  |
| 4 | `Vopros/Button3` | `TBitBtn` | 384,152 | 75×25 | OK |  | 2 |  | OnClick→Button3Click |
| 5 | `Vopros/Button1` | `TBitBtn` | 384,152 | 75×25 | Next |  | 3 |  | OnClick→Button1Click |
| 6 | `Vopros/Button2` | `TBitBtn` | 296,152 | 75×25 | Prev |  | 4 |  | OnClick→Button2Click |
