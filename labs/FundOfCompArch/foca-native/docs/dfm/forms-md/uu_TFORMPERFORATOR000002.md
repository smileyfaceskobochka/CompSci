# `muu.exe` — форма `TFORMPERFORATOR000002`

Восстановлено из RCDATA `TFORMPERFORATOR000002` (бинарный DFM) и таблицы полей RTTI.

| Свойство | Значение |
|---|---|
| `Caption` | Имитатор устройства управления |
| `ClientWidth` | 632 |
| `ClientHeight` | 434 |
| `Position` | poScreenCenter |
| `Color` | clBtnFace |
| `Font.Name` | MS Sans Serif |
| `Font.Height` | -11 |
| `Font.Charset` | DEFAULT_CHARSET |
| `Menu` | MainMenu1 |
| `OnCreate` | FormCreate |
| `OnClose` | FormClose |
| `OnResize` | FormResize |

## Компоненты

| # | Путь | Класс | L,T | Размер | Caption/Text | Hint | Tab | ShortCut | События |
|---|---|---|---|---|---|---|---|---|---|
| 1 | `FormPerforator000002` | `TFormPerforator000002` | 204,118 | 632×434 | Имитатор устройства управления |  |  |  | OnClose→FormClose, OnCreate→FormCreate, OnResize→FormResize |
| 2 | `FormPerforator000002/Bevel1` | `TBevel` | 0,0 | 632×9 |  |  |  |  |  |
| 3 | `FormPerforator000002/SBOpen` | `TSpeedButton` | 2,8 | 25×25 |  | Открыть файл с микропрограммой\|Чтение микропрограммы из файла в окно редактирования |  |  | OnClick→SBOpenClick |
| 4 | `FormPerforator000002/SBCopy` | `TSpeedButton` | 31,8 | 25×25 |  | Копировать в буфер\|Копировать выделенной части микропрограммы в буфер |  |  | OnClick→SBCopyClick |
| 5 | `FormPerforator000002/SBSave` | `TSpeedButton` | 2,33 | 25×25 |  | Сохранить микропрограмму\|Записать микропрограмму из окна редактирования в файл |  |  | OnClick→SBSaveClick |
| 6 | `FormPerforator000002/SBPaste` | `TSpeedButton` | 56,8 | 25×25 |  | Вставить из буфера\|Вставка части микропрограммы из буфера в текущую позицию |  |  | OnClick→SBPasteClick |
| 7 | `FormPerforator000002/SBCut` | `TSpeedButton` | 31,33 | 25×25 |  | Вырезать в буфер\|Вырезать выделенную часть микропрограммы в буфер |  |  | OnClick→SBCutClick |
| 8 | `FormPerforator000002/SBClear` | `TSpeedButton` | 56,33 | 25×25 |  | Очистить выделенное\|Обнулить выделенную часть микропрограммы |  |  | OnClick→SBClearClick |
| 9 | `FormPerforator000002/SBPlay` | `TSpeedButton` | 85,8 | 25×25 |  | Выполнить микропрограмму |  |  | OnClick→SBPlayClick |
| 10 | `FormPerforator000002/SBPause` | `TSpeedButton` | 110,8 | 25×25 |  | Остановить выполнение микропрограммы |  |  | OnClick→SBPauseClick |
| 11 | `FormPerforator000002/SBBreakPoint` | `TSpeedButton` | 85,58 | 25×25 |  | Точка останова\|Поставить точку останова в текущей позиции |  |  | OnClick→SBBreakPointClick |
| 12 | `FormPerforator000002/SBStep` | `TSpeedButton` | 85,33 | 25×25 |  | Выполнить микрокоманду\|Выполнить микрокоманду с автоматическим переходом к следующей |  |  | OnClick→SBStepClick |
| 13 | `FormPerforator000002/SpeedButton1` | `TSpeedButton` | 110,58 | 25×25 |  | Сброс\|Сброс |  |  | OnClick→SpeedButton1Click |
| 14 | `FormPerforator000002/SBStop` | `TSpeedButton` | 110,33 | 25×25 |  | Выполнить микрокоманду без перехода к следующей\|Выполнить микрокоманду без автоматического перехода к следующей |  |  | OnClick→SBStopClick |
| 15 | `FormPerforator000002/MKMemo1` | `TMKMemo` | 139,40 | 490×25 |  | Щелкните здесь два раза\|Микропрограмма УУ | 0 |  | OnDblClick→MKMemo1DblClick |
| 16 | `FormPerforator000002/StatusBar1` | `TStatusBar` | 0,415 | 632×19 |  |  |  |  |  |
| 17 | `FormPerforator000002/HeaderControl1` | `THeaderControl` | 139,8 | 489×17 |  |  |  |  |  |
| 18 | `FormPerforator000002/HeaderControl2` | `THeaderControl` | 139,24 | 489×17 |  |  |  |  | OnSectionClick→HeaderControl2SectionClick, OnMouseMove→HeaderControl2MouseMove |
| 19 | `FormPerforator000002/Panel1` | `TPanel` | 0,109 | 630×307 |  |  | 4 |  |  |
| 20 | `FormPerforator000002/Panel1/Bevel3` | `TBevel` | 312,20 | 17×286 |  |  |  |  |  |
| 21 | `FormPerforator000002/Panel1/Label1` | `TLabel` | 36,69 | 40×13 | Шина Y: |  |  |  |  |
| 22 | `FormPerforator000002/Panel1/Label2` | `TLabel` | 19,113 | 57×13 | Состояние: |  |  |  |  |
| 23 | `FormPerforator000002/Panel1/Label3` | `TLabel` | 77,95 | 20×13 | ^PE |  |  |  |  |
| 24 | `FormPerforator000002/Panel1/Label4` | `TLabel` | 124,95 | 22×13 | ^ME |  |  |  |  |
| 25 | `FormPerforator000002/Panel1/Label5` | `TLabel` | 173,95 | 20×13 | ^VE |  |  |  |  |
| 26 | `FormPerforator000002/Panel1/Label6` | `TLabel` | 216,95 | 18×13 | ^FL |  |  |  |  |
| 27 | `FormPerforator000002/Panel1/Label7` | `TLabel` | 43,148 | 33×13 | РСМК: |  |  |  |  |
| 28 | `FormPerforator000002/Panel1/Label9` | `TLabel` | 39,172 | 37×13 | РА/СЦ: |  |  |  |  |
| 29 | `FormPerforator000002/Panel1/Label10` | `TLabel` | 144,195 | 24×13 | Стек |  |  |  |  |
| 30 | `FormPerforator000002/Panel1/Label16` | `TLabel` | 356,69 | 40×13 | Шина Y: |  |  |  |  |
| 31 | `FormPerforator000002/Panel1/Label17` | `TLabel` | 339,113 | 57×13 | Состояние: |  |  |  |  |
| 32 | `FormPerforator000002/Panel1/Label18` | `TLabel` | 397,95 | 20×13 | ^PE |  |  |  |  |
| 33 | `FormPerforator000002/Panel1/Label19` | `TLabel` | 444,95 | 22×13 | ^ME |  |  |  |  |
| 34 | `FormPerforator000002/Panel1/Label20` | `TLabel` | 493,95 | 20×13 | ^VE |  |  |  |  |
| 35 | `FormPerforator000002/Panel1/Label21` | `TLabel` | 536,95 | 18×13 | ^FL |  |  |  |  |
| 36 | `FormPerforator000002/Panel1/Label22` | `TLabel` | 363,148 | 33×13 | РСМК: |  |  |  |  |
| 37 | `FormPerforator000002/Panel1/Label23` | `TLabel` | 359,172 | 37×13 | РА/СЦ: |  |  |  |  |
| 38 | `FormPerforator000002/Panel1/Label24` | `TLabel` | 464,195 | 24×13 | Стек |  |  |  |  |
| 39 | `FormPerforator000002/Panel1/Label11` | `TLabel` | 36,45 | 41×13 | Шина D: |  |  |  |  |
| 40 | `FormPerforator000002/Panel1/Label12` | `TLabel` | 356,45 | 41×13 | Шина D: |  |  |  |  |
| 41 | `FormPerforator000002/Panel1/Panel3` | `TPanel` | 2,18 | 308×17 | До выполнения микрокоманды | Состояние регистров и шин УУ до выполнения микрокоманды | 0 |  |  |
| 42 | `FormPerforator000002/Panel1/Panel4` | `TPanel` | 315,18 | 313×17 | После выполнения микрокоманды | Состояние регистров и шин УУ после выполнения микрокоманды | 1 |  |  |
| 43 | `FormPerforator000002/Panel1/Panel2` | `TPanel` | 2,0 | 626×17 |  | Выполненная микрокоманда | 2 |  |  |
| 44 | `FormPerforator000002/Panel1/Panel2/Label8` | `TLabel` | 44,2 | 91×13 | Выполненная МК: |  |  |  |  |
| 45 | `FormPerforator000002/Panel1/Panel2/lMKExec` | `TLabel` | 140,1 | 56×16 | lMKExec |  |  |  |  |
| 46 | `FormPerforator000002/Panel1/pRSMK1` | `TPanel` | 80,144 | 153×24 | ............  0... | Регистр счетчика микрокоманд | 3 |  |  |
| 47 | `FormPerforator000002/Panel1/pRASC1` | `TPanel` | 80,168 | 153×24 | ............  0... | Регистр адреса/счетчик циклов | 4 |  |  |
| 48 | `FormPerforator000002/Panel1/pStack1` | `TPanel` | 80,211 | 153×89 |  |  | 5 |  |  |
| 49 | `FormPerforator000002/Panel1/pPE1` | `TPanel` | 80,109 | 15×24 | 0 | Разрешение выходов РМК | 6 |  |  |
| 50 | `FormPerforator000002/Panel1/pME1` | `TPanel` | 128,109 | 15×24 | 0 | Разрешение выходов ПНА | 7 |  |  |
| 51 | `FormPerforator000002/Panel1/pVE1` | `TPanel` | 176,109 | 15×24 | 0 | Разрешение выходов ПВА | 8 |  |  |
| 52 | `FormPerforator000002/Panel1/pFL1` | `TPanel` | 218,109 | 15×24 | 0 | Признак переполнения стека | 9 |  |  |
| 53 | `FormPerforator000002/Panel1/pRSMK2` | `TPanel` | 400,144 | 153×24 | ............  0... | Регистр счетчика микрокоманд | 10 |  |  |
| 54 | `FormPerforator000002/Panel1/pRASC2` | `TPanel` | 400,168 | 153×24 | ............  0... | Регистр адреса/счетчик циклов | 11 |  |  |
| 55 | `FormPerforator000002/Panel1/pStack2` | `TPanel` | 400,211 | 153×89 |  |  | 12 |  |  |
| 56 | `FormPerforator000002/Panel1/pPE2` | `TPanel` | 400,109 | 15×24 | 0 | Разрешение выходов РМК | 13 |  |  |
| 57 | `FormPerforator000002/Panel1/pME2` | `TPanel` | 448,109 | 15×24 | 0 | Разрешение выходов ПНА | 14 |  |  |
| 58 | `FormPerforator000002/Panel1/pVE2` | `TPanel` | 496,109 | 15×24 | 0 | Разрешение выходов ПВА | 15 |  |  |
| 59 | `FormPerforator000002/Panel1/pFL2` | `TPanel` | 538,109 | 15×24 | 0 | Признак переполнения стека | 16 |  |  |
| 60 | `FormPerforator000002/Panel1/pBusY2` | `TPanel` | 400,65 | 153×24 | ............  0... | Выходная шина адреса | 17 |  |  |
| 61 | `FormPerforator000002/Panel1/pBusY1` | `TPanel` | 80,65 | 153×24 | ............  0... | Выходная шина адреса | 18 |  |  |
| 62 | `FormPerforator000002/Panel1/pBusD1` | `TPanel` | 80,41 | 153×24 | ............  0... | Входная шина адреса | 19 |  |  |
| 63 | `FormPerforator000002/Panel1/pBusD2` | `TPanel` | 400,41 | 153×24 | ............  0... | Входная шина адреса  | 20 |  |  |
| 64 | `FormPerforator000002/pHelp` | `TPanel` | 139,86 | 490×21 |  |  | 5 |  |  |
| 65 | `FormPerforator000002/pHelp/Bevel2` | `TBevel` | 164,0 | 7×21 |  |  |  |  |  |
| 66 | `FormPerforator000002/pHelp/Bevel4` | `TBevel` | 269,0 | 7×21 |  |  |  |  |  |
| 67 | `FormPerforator000002/pHelp/lDecHelp1` | `TLabel` | 7,4 | 50×13 | lDecHelp1 |  |  |  |  |
| 68 | `FormPerforator000002/pHelp/lDecHelp2` | `TLabel` | 169,4 | 96×13 | lDecHelp2 |  |  |  |  |
| 69 | `FormPerforator000002/pHelp/lDecHelp3` | `TLabel` | 276,4 | 50×13 | lDecHelp3 |  |  |  |  |
| 70 | `FormPerforator000002/Edit1` | `TEdit` | 139,65 | 490×21 |  | Комментарии к микрокоманде | 6 |  | OnEnter→Edit1Enter, OnExit→Edit1Exit, OnKeyDown→Edit1KeyDown, OnKeyUp→Edit1KeyUp, OnMouseDown→Edit1MouseDown, OnMouseUp→Edit1MouseUp |
| 71 | `FormPerforator000002/Panel7` | `TPanel` | 214,37 | 91×164 |  |  | 7 |  | OnDblClick→Panel7DblClick |
| 72 | `FormPerforator000002/Panel7/L1` | `TLabel` | 2,1 | 177×13 |   Микрокод                     Вид сдвига |  |  |  | OnDblClick→L1DblClick |
| 73 | `FormPerforator000002/Panel7/L11` | `TLabel` | 8,13 | 76×13 | I8 I7 SC1 SC0    |  |  |  | OnDblClick→L11DblClick |
| 74 | `FormPerforator000002/Panel7/ListBox1` | `TListBox` | 3,64 | 85×97 |  |  | 0 |  | OnDblClick→ListBox1DblClick, OnKeyPress→ListBox1KeyPress |
| 75 | `FormPerforator000002/Panel7/ComboBox1` | `TComboBox` | 8,32 | 73×21 | 00: |  | 1 |  | OnDblClick→ComboBox1DblClick, OnKeyPress→ComboBox1KeyPress |
| 76 | `FormPerforator000002/MainMenu1` | `TMainMenu` | 96,96 |  |  |  |  |  |  |
| 77 | `FormPerforator000002/MainMenu1/N1` | `TMenuItem` | , |  | &Файл | Работа с файлами и выход из программы |  |  |  |
| 78 | `FormPerforator000002/MainMenu1/N1/MenuOpen` | `TMenuItem` | , |  | &Открыть... | Чтение микропрограммы из файла в окно редактирования |  | Ctrl+O | OnClick→MenuOpenClick |
| 79 | `FormPerforator000002/MainMenu1/N1/MenuSave` | `TMenuItem` | , |  | &Сохранить | Записать микропрограмму из окна редактирования в файл |  | Ctrl+S | OnClick→MenuSaveClick |
| 80 | `FormPerforator000002/MainMenu1/N1/MenuSaveAs` | `TMenuItem` | , |  | Сохранить &как... | Записать микропрограмму в файл с новым именем |  |  | OnClick→MenuSaveAsClick |
| 81 | `FormPerforator000002/MainMenu1/N1/N8` | `TMenuItem` | , |  | - |  |  |  |  |
| 82 | `FormPerforator000002/MainMenu1/N1/MenuReport` | `TMenuItem` | , |  | Создать отчет по ЛР... | Создать отчет по лабораторной работе |  |  | OnClick→MenuReportClick |
| 83 | `FormPerforator000002/MainMenu1/N1/N5` | `TMenuItem` | , |  | - |  |  |  |  |
| 84 | `FormPerforator000002/MainMenu1/N1/MenuExit` | `TMenuItem` | , |  | Вы&xод | Выход из программы-имитатора |  |  | OnClick→MenuExitClick |
| 85 | `FormPerforator000002/MainMenu1/N6` | `TMenuItem` | , |  | &Р&едактирование | Работа с окном редактирования микропрограммы |  |  |  |
| 86 | `FormPerforator000002/MainMenu1/N6/MenuCut` | `TMenuItem` | , |  | &Вырезать | Вырезать выделенную часть микропрограммы в буфер |  | Ctrl+X | OnClick→MenuCutClick |
| 87 | `FormPerforator000002/MainMenu1/N6/MenuCopy` | `TMenuItem` | , |  | &Копировать | Копировать выделенную часть микропрограммы  в буфер |  | Ctrl+C | OnClick→MenuCopyClick |
| 88 | `FormPerforator000002/MainMenu1/N6/MenuPaste` | `TMenuItem` | , |  | Вст&авить | Вставить фрагмент микропрограммы из буфера |  | Ctrl+V | OnClick→MenuPasteClick |
| 89 | `FormPerforator000002/MainMenu1/N6/MenuClear` | `TMenuItem` | , |  | &Очистить | Обнулить выделенную часть микропрограммы |  | Delete | OnClick→MenuClearClick |
| 90 | `FormPerforator000002/MainMenu1/N6/N4` | `TMenuItem` | , |  | - |  |  |  |  |
| 91 | `FormPerforator000002/MainMenu1/N6/MenuDelLine` | `TMenuItem` | , |  | &Удалить строку | Удалить текущую микрокоманду |  | Ctrl+Y | OnClick→MenuDelLineClick |
| 92 | `FormPerforator000002/MainMenu1/N6/MenuInsLine` | `TMenuItem` | , |  | Вставить &пустую строку | Вставить пустую микрокоманду на место текущей |  | Ctrl+Enter | OnClick→MenuInsLineClick |
| 93 | `FormPerforator000002/MainMenu1/N9` | `TMenuItem` | , |  | &Режим | Переключение режима работы имитатора (двойной щелчок по МП) |  |  |  |
| 94 | `FormPerforator000002/MainMenu1/N9/MenuEnterMK` | `TMenuItem` | , |  | &Ввода микрокоманд | Режим удобного редактирования микропрограммы |  | Alt+1 | OnClick→MenuEnterMKClick |
| 95 | `FormPerforator000002/MainMenu1/N9/MenuExecMK` | `TMenuItem` | , |  | Выполнения &микрокоманд | Режим выполнения микрокоманд |  | Alt+2 | OnClick→MenuExecMKClick |
| 96 | `FormPerforator000002/MainMenu1/N9/N7` | `TMenuItem` | , |  | - |  |  |  |  |
| 97 | `FormPerforator000002/MainMenu1/N9/SwitchMode` | `TMenuItem` | , |  | &Переключить |  |  | Ctrl+Tab | OnClick→SwitchModeClick |
| 98 | `FormPerforator000002/MainMenu1/N12` | `TMenuItem` | , |  | &Выполнить | Выполнение микрокоманд, задание точек останова и сброс УУ |  |  |  |
| 99 | `FormPerforator000002/MainMenu1/N12/MenuExecMKAndStep` | `TMenuItem` | , |  | &Микрокоманду | Выполнить микрокоманду с автоматическим переходом к следующей |  | F8 | OnClick→MenuExecMKAndStepClick |
| 100 | `FormPerforator000002/MainMenu1/N12/MenuExecMP` | `TMenuItem` | , |  | Микро&программу | Выполнить микропрограмму |  | Ctrl+F9 | OnClick→MenuExecMPClick |
| 101 | `FormPerforator000002/MainMenu1/N12/MenuProgramReset` | `TMenuItem` | , |  | &Остановку выполнения | Остановить выполнение микропрограммы |  | Ctrl+F2 | OnClick→MenuProgramResetClick |
| 102 | `FormPerforator000002/MainMenu1/N12/N2` | `TMenuItem` | , |  | - |  |  |  |  |
| 103 | `FormPerforator000002/MainMenu1/N12/MenuSetBreakpoint` | `TMenuItem` | , |  | &Точка останова | Задать точку останова |  | Ctrl+F8 | OnClick→MenuSetBreakpointClick |
| 104 | `FormPerforator000002/MainMenu1/N12/N22` | `TMenuItem` | , |  | - |  |  |  |  |
| 105 | `FormPerforator000002/MainMenu1/N12/MenuReset` | `TMenuItem` | , |  | &Сброс | Выполнить сброс УУ |  | Ctrl+R | OnClick→MenuResetClick |
| 106 | `FormPerforator000002/MainMenu1/N3` | `TMenuItem` | , |  | С&корость | Задание скорости выполнения микропрограммы |  |  |  |
| 107 | `FormPerforator000002/MainMenu1/N3/MenuHiSpeed` | `TMenuItem` | , |  | &Высокая | Высокая скорость выполнения |  |  | OnClick→MenuHiSpeedClick |
| 108 | `FormPerforator000002/MainMenu1/N3/MenuMedSpeed` | `TMenuItem` | , |  | &Средняя | Средняя скорость выполнения |  |  | OnClick→MenuMedSpeedClick |
| 109 | `FormPerforator000002/MainMenu1/N3/MenuLoSpeed` | `TMenuItem` | , |  | &Низкая | Низкая скорость выполнения |  |  | OnClick→MenuLoSpeedClick |
| 110 | `FormPerforator000002/MainMenu1/N15` | `TMenuItem` | , |  | &? |  |  |  |  |
| 111 | `FormPerforator000002/MainMenu1/N15/N16` | `TMenuItem` | , |  | Содержание |  |  | F1 | OnClick→N16Click |
| 112 | `FormPerforator000002/MainMenu1/N15/N17` | `TMenuItem` | , |  | Вариант задания |  |  |  | OnClick→N17Click |
| 113 | `FormPerforator000002/MainMenu1/N15/N10` | `TMenuItem` | , |  | Вопросы |  |  |  | OnClick→N10Click |
| 114 | `FormPerforator000002/MainMenu1/N15/N19` | `TMenuItem` | , |  | - |  |  |  |  |
| 115 | `FormPerforator000002/MainMenu1/N15/MenuAbout` | `TMenuItem` | , |  | О программе... |  |  |  | OnClick→MenuAboutClick |
| 116 | `FormPerforator000002/OpenDialog1` | `TOpenDialog` | 72,88 |  |  |  |  |  |  |
| 117 | `FormPerforator000002/SaveDialog1` | `TSaveDialog` | 56,64 |  |  |  |  |  |  |
| 118 | `FormPerforator000002/Timer1` | `TTimer` | 48,88 |  |  |  |  |  | OnTimer→Timer1Timer |
| 119 | `FormPerforator000002/ReportDialog` | `TSaveDialog` | 32,64 |  |  |  |  |  |  |
| 120 | `FormPerforator000002/PopupMenu1` | `TPopupMenu` | 4,63 |  |  |  |  |  |  |
| 121 | `FormPerforator000002/PopupMenu1/PopupCut` | `TMenuItem` | , |  | &Вырезать |  |  |  | OnClick→PopupCutClick |
| 122 | `FormPerforator000002/PopupMenu1/PopupCopy` | `TMenuItem` | , |  | &Копировать |  |  |  | OnClick→PopupCopyClick |
| 123 | `FormPerforator000002/PopupMenu1/PopupPaste` | `TMenuItem` | , |  | Вст&авить |  |  |  | OnClick→PopupPasteClick |
| 124 | `FormPerforator000002/PopupMenu1/PopupClear` | `TMenuItem` | , |  | &Очистить |  |  |  | OnClick→PopupClearClick |
| 125 | `FormPerforator000002/ActionList1` | `TActionList` | 8,96 |  |  |  |  |  |  |
| 126 | `FormPerforator000002/ActionList1/Action1` | `TAction` | , |  | Action1 |  |  |  | OnExecute→Action1Execute |

### `StatusBar1` — панели статуса

| Текст | Ширина | Выравнивание |
|---|---|---|
|  | 380 |  |
|  | 170 | taCenter |
|  | 50 | taCenter |

### `HeaderControl1` — секции

| Текст | Ширина | Выравнивание |
|---|---|---|
| № | 30 | taCenter |
| Шина данных | 80 | taCenter |
| Код МИ | 55 | taCenter |
| Упр. признаками | 105 | taCenter |
| Упр. сигналы | 105 | taCenter |
| Признаки | 114 | taCenter |

### `HeaderControl2` — секции

| Текст | Ширина | Выравнивание |
|---|---|---|
| МК | 30 | taCenter |
| D11 - D0 | 80 | taCenter |
| I3 - I0 | 55 | taCenter |
| A1 A0 | 45 | taCenter |
| U | 20 | taCenter |
| ^CCE | 40 | taCenter |
| C0 | 25 | taCenter |
| ^RLD | 45 |  |
| ^OE | 35 |  |
| Z | 20 | taCenter |
| F3 | 25 | taCenter |
| OVR | 35 | taCenter |
| C4 | 34 | taCenter |

### `ListBox1` — элементы

- `  R0`
- `  R1  `
- `  R2`
- `  R3`
- `  R4`
- `  R5  `
- `  R6`
- `  R7`
- `  R8`
- `  R9  `
- `  R10`
- `  R11`
- `  R12`
- `  R13`
- `  R14`
- `  R15`

### `ComboBox1` — элементы

- `00:`
- `01:`
- `02:`
- `03:`
- `04:`
- `06:`
- `07:`
- `10:`
- `11:`
- `12:`
- `13:`
- `14:`
- `15:`
- `16:`
- `17:`
- `20:`
- `21:`
- `22:`
- `23:`
- `24:`
- `25:`
- `26:`
- `27:`
- `30:`
- `31:`
- `32:`
- `33:`
- `34:`
- `35:`
- `36:`
- `37:`
- `40:`
- `41:`
- `42:`
- `43:`
- `44:`
- `45:`
- `46:`
- `47:`
- `50:`
- `51:`
- `52:`
- `53:`
- `54:`
- `55:`
- `56:`
- `57:`
- `60:`
- `61:`
- `62:`
- `63:`
- `64:`
- `65:`
- `66:`
- `67:`
- `70:`
- `71:`
- `72:`
- `73:`
- `74:`
- `75:`
- `76:`
- `77:`

### `MainMenu1` — меню

- ``
  - `&Файл` — Работа с файлами и выход из программы
    - `&Открыть...` `Ctrl+O` → `MenuOpenClick` — Чтение микропрограммы из файла в окно редактирования
    - `&Сохранить` `Ctrl+S` → `MenuSaveClick` — Записать микропрограмму из окна редактирования в файл
    - `Сохранить &как...` → `MenuSaveAsClick` — Записать микропрограмму в файл с новым именем
    ---
    - `Создать отчет по ЛР...` → `MenuReportClick` — Создать отчет по лабораторной работе
    ---
    - `Вы&xод` → `MenuExitClick` — Выход из программы-имитатора
  - `&Р&едактирование` — Работа с окном редактирования микропрограммы
    - `&Вырезать` `Ctrl+X` → `MenuCutClick` (disabled) — Вырезать выделенную часть микропрограммы в буфер
    - `&Копировать` `Ctrl+C` → `MenuCopyClick` (disabled) — Копировать выделенную часть микропрограммы  в буфер
    - `Вст&авить` `Ctrl+V` → `MenuPasteClick` (disabled) — Вставить фрагмент микропрограммы из буфера
    - `&Очистить` `Delete` → `MenuClearClick` — Обнулить выделенную часть микропрограммы
    ---
    - `&Удалить строку` `Ctrl+Y` → `MenuDelLineClick` — Удалить текущую микрокоманду
    - `Вставить &пустую строку` `Ctrl+Enter` → `MenuInsLineClick` — Вставить пустую микрокоманду на место текущей
  - `&Режим` — Переключение режима работы имитатора (двойной щелчок по МП)
    - `&Ввода микрокоманд` `Alt+1` → `MenuEnterMKClick` — Режим удобного редактирования микропрограммы
    - `Выполнения &микрокоманд` `Alt+2` → `MenuExecMKClick` (checked) — Режим выполнения микрокоманд
    ---
    - `&Переключить` `Ctrl+Tab` → `SwitchModeClick`
  - `&Выполнить` — Выполнение микрокоманд, задание точек останова и сброс УУ
    - `&Микрокоманду` `F8` → `MenuExecMKAndStepClick` — Выполнить микрокоманду с автоматическим переходом к следующей
    - `Микро&программу` `Ctrl+F9` → `MenuExecMPClick` — Выполнить микропрограмму
    - `&Остановку выполнения` `Ctrl+F2` → `MenuProgramResetClick` (disabled) — Остановить выполнение микропрограммы
    ---
    - `&Точка останова` `Ctrl+F8` → `MenuSetBreakpointClick` — Задать точку останова
    ---
    - `&Сброс` `Ctrl+R` → `MenuResetClick` — Выполнить сброс УУ
  - `С&корость` — Задание скорости выполнения микропрограммы
    - `&Высокая` → `MenuHiSpeedClick` — Высокая скорость выполнения
    - `&Средняя` → `MenuMedSpeedClick` (checked) — Средняя скорость выполнения
    - `&Низкая` → `MenuLoSpeedClick` — Низкая скорость выполнения
  - `&?`
    - `Содержание` `F1` → `N16Click`
    - `Вариант задания` → `N17Click`
    - `Вопросы` → `N10Click`
    ---
    - `О программе...` → `MenuAboutClick`

### `PopupMenu1` — меню

- ``
  - `&Вырезать` → `PopupCutClick` (disabled)
  - `&Копировать` → `PopupCopyClick` (disabled)
  - `Вст&авить` → `PopupPasteClick` (disabled)
  - `&Очистить` → `PopupClearClick`
