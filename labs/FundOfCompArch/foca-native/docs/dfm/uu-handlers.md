# `muu.exe` — полная декомпиляция UI-обработчиков

Декомпиляция всех обработчиков событий формы, восстановленных из DFM и RTTI. Псевдокод — Hex-Rays (IDA Pro 9.3), имена компонентов подставлены из DFM, строковые литералы раскодированы из CP1251.

- Бинарник: `muu.exe`
- SHA-256: `e17b5fac7587fa128e1666874f5ec83523f8d8f4f9aef4862e1683b80f361e02`
- Image base: `0x400000`
- Обработчиков: **79**

## Формы

| Форма | Caption | ClientWidth×ClientHeight | Шрифт | Компонентов |
|---|---|---|---|---|
| `TFormPerforator000002` | Имитатор устройства управления | 632×434 | MS Sans Serif -11 | 126 |
| `TVopros` | Вопросы | 476×192 | MS Sans Serif -11 | 6 |
| `TWaitForm` | Подождите... | 279×65 | MS Sans Serif -11 | 3 |
| `Tprovform` | Проверка | 276×227 | MS Sans Serif -11 | 13 |

## Индекс

| # | Обработчик | Класс | Адрес | Привязан к |
|---|---|---|---|---|
| 1 | `ComboBox1Change` | `Tprovform` | `0x4749ec` | `ComboBox1.OnChange` |
| 2 | `Button1Click` | `Tprovform` | `0x475844` | `Button1.OnClick` |
| 3 | `Button2Click` | `Tprovform` | `0x475dfc` | — |
| 4 | `FormCreate` | `Tprovform` | `0x476058` | `provform.OnCreate` |
| 5 | `SpeedButton1Click` | `Tprovform` | `0x476064` | `SpeedButton1.OnClick` |
| 6 | `FormCreate` | `TVopros` | `0x476720` | `Vopros.OnCreate` |
| 7 | `Button1Click` | `TVopros` | `0x4770f8` | `Button1.OnClick` |
| 8 | `Button2Click` | `TVopros` | `0x47726c` | `Button2.OnClick` |
| 9 | `Button3Click` | `TVopros` | `0x477330` | `Button3.OnClick` |
| 10 | `FormShow` | `TVopros` | `0x4773a8` | `Vopros.OnShow` |
| 11 | `FormCreate` | `TFormPerforator000002` | `0x478368` | `FormPerforator000002.OnCreate` |
| 12 | `ShowHint` | `TFormPerforator000002` | `0x478e10` | — |
| 13 | `DoShowHint` | `TFormPerforator000002` | `0x478e38` | — |
| 14 | `MenuEnterMKClick` | `TFormPerforator000002` | `0x479adc` | `MenuEnterMK.OnClick` |
| 15 | `MenuExecMKClick` | `TFormPerforator000002` | `0x479c04` | `MenuExecMK.OnClick` |
| 16 | `MenuExitClick` | `TFormPerforator000002` | `0x479d60` | `MenuExit.OnClick` |
| 17 | `LoadAll` | `TFormPerforator000002` | `0x479d68` | — |
| 18 | `MenuOpenClick` | `TFormPerforator000002` | `0x479e78` | `MenuOpen.OnClick` |
| 19 | `SaveAll` | `TFormPerforator000002` | `0x47a170` | — |
| 20 | `MenuSaveAsClick` | `TFormPerforator000002` | `0x47a2c4` | `MenuSaveAs.OnClick` |
| 21 | `MenuSaveClick` | `TFormPerforator000002` | `0x47a4fc` | `MenuSave.OnClick` |
| 22 | `MenuAboutClick` | `TFormPerforator000002` | `0x47a5c4` | `MenuAbout.OnClick` |
| 23 | `MenuResetClick` | `TFormPerforator000002` | `0x47a670` | `MenuReset.OnClick` |
| 24 | `FormClose` | `TFormPerforator000002` | `0x47ab70` | `FormPerforator000002.OnClose` |
| 25 | `MenuExecMKAndStepClick` | `TFormPerforator000002` | `0x47ac28` | `MenuExecMKAndStep.OnClick` |
| 26 | `Model` | `TFormPerforator000002` | `0x47b674` | — |
| 27 | `MenuCutClick` | `TFormPerforator000002` | `0x47c440` | `MenuCut.OnClick` |
| 28 | `MenuCopyClick` | `TFormPerforator000002` | `0x47c4dc` | `MenuCopy.OnClick` |
| 29 | `MenuPasteClick` | `TFormPerforator000002` | `0x47c528` | `MenuPaste.OnClick` |
| 30 | `MenuClearClick` | `TFormPerforator000002` | `0x47c5d4` | `MenuClear.OnClick` |
| 31 | `MenuDelLineClick` | `TFormPerforator000002` | `0x47c698` | `MenuDelLine.OnClick` |
| 32 | `MenuInsLineClick` | `TFormPerforator000002` | `0x47c710` | `MenuInsLine.OnClick` |
| 33 | `MenuSetBreakpointClick` | `TFormPerforator000002` | `0x47c788` | `MenuSetBreakpoint.OnClick` |
| 34 | `MenuExecMPClick` | `TFormPerforator000002` | `0x47c794` | `MenuExecMP.OnClick` |
| 35 | `Timer1Timer` | `TFormPerforator000002` | `0x47c96c` | `Timer1.OnTimer` |
| 36 | `MenuProgramResetClick` | `TFormPerforator000002` | `0x47c9b4` | `MenuProgramReset.OnClick` |
| 37 | `MenuHiSpeedClick` | `TFormPerforator000002` | `0x47cb4c` | `MenuHiSpeed.OnClick` |
| 38 | `MenuMedSpeedClick` | `TFormPerforator000002` | `0x47cbb0` | `MenuMedSpeed.OnClick` |
| 39 | `MenuLoSpeedClick` | `TFormPerforator000002` | `0x47cc14` | `MenuLoSpeed.OnClick` |
| 40 | `SBOpenClick` | `TFormPerforator000002` | `0x47cc78` | `SBOpen.OnClick` |
| 41 | `SBSaveClick` | `TFormPerforator000002` | `0x47cc80` | `SBSave.OnClick` |
| 42 | `SBCopyClick` | `TFormPerforator000002` | `0x47cc88` | `SBCopy.OnClick` |
| 43 | `SBPasteClick` | `TFormPerforator000002` | `0x47cc90` | `SBPaste.OnClick` |
| 44 | `SBCutClick` | `TFormPerforator000002` | `0x47cc98` | `SBCut.OnClick` |
| 45 | `SBClearClick` | `TFormPerforator000002` | `0x47cca0` | `SBClear.OnClick` |
| 46 | `SBPlayClick` | `TFormPerforator000002` | `0x47cca8` | `SBPlay.OnClick` |
| 47 | `SBStepClick` | `TFormPerforator000002` | `0x47ccb0` | `SBStep.OnClick` |
| 48 | `SBPauseClick` | `TFormPerforator000002` | `0x47ccb8` | `SBPause.OnClick` |
| 49 | `SBBreakPointClick` | `TFormPerforator000002` | `0x47ccc0` | `SBBreakPoint.OnClick` |
| 50 | `MKMemo1DblClick` | `TFormPerforator000002` | `0x47ccc8` | `MKMemo1.OnDblClick` |
| 51 | `SwitchModeClick` | `TFormPerforator000002` | `0x47ccf0` | `SwitchMode.OnClick` |
| 52 | `FormResize` | `TFormPerforator000002` | `0x47ccf8` | `FormPerforator000002.OnResize` |
| 53 | `MenuReportClick` | `TFormPerforator000002` | `0x47cd94` | `MenuReport.OnClick` |
| 54 | `PopupCutClick` | `TFormPerforator000002` | `0x47cee4` | `PopupCut.OnClick` |
| 55 | `PopupCopyClick` | `TFormPerforator000002` | `0x47ceec` | `PopupCopy.OnClick` |
| 56 | `PopupPasteClick` | `TFormPerforator000002` | `0x47cef4` | `PopupPaste.OnClick` |
| 57 | `PopupClearClick` | `TFormPerforator000002` | `0x47cefc` | `PopupClear.OnClick` |
| 58 | `CheckEdit1` | `TFormPerforator000002` | `0x47cf04` | — |
| 59 | `Edit1Enter` | `TFormPerforator000002` | `0x47cfa8` | `Edit1.OnEnter` |
| 60 | `Edit1KeyUp` | `TFormPerforator000002` | `0x47d008` | `Edit1.OnKeyUp` |
| 61 | `Edit1MouseDown` | `TFormPerforator000002` | `0x47d014` | `Edit1.OnMouseDown` |
| 62 | `Edit1MouseUp` | `TFormPerforator000002` | `0x47d020` | `Edit1.OnMouseUp` |
| 63 | `Edit1KeyDown` | `TFormPerforator000002` | `0x47d178` | `Edit1.OnKeyDown` |
| 64 | `Edit1Exit` | `TFormPerforator000002` | `0x47d4a8` | `Edit1.OnExit` |
| 65 | `HeaderControl2SectionClick` | `TFormPerforator000002` | `0x47d5a0` | `HeaderControl2.OnSectionClick` |
| 66 | `ComboBox1KeyPress` | `TFormPerforator000002` | `0x47e078` | `ComboBox1.OnKeyPress` |
| 67 | `ComboBox1DblClick` | `TFormPerforator000002` | `0x47e088` | `ComboBox1.OnDblClick` |
| 68 | `ListBox1KeyPress` | `TFormPerforator000002` | `0x47e138` | `ListBox1.OnKeyPress` |
| 69 | `ListBox1DblClick` | `TFormPerforator000002` | `0x47e148` | `ListBox1.OnDblClick` |
| 70 | `Panel7DblClick` | `TFormPerforator000002` | `0x47e218` | `Panel7.OnDblClick` |
| 71 | `L1DblClick` | `TFormPerforator000002` | `0x47e23c` | `L1.OnDblClick` |
| 72 | `L11DblClick` | `TFormPerforator000002` | `0x47e260` | `L11.OnDblClick` |
| 73 | `HeaderControl2MouseMove` | `TFormPerforator000002` | `0x47e284` | `HeaderControl2.OnMouseMove` |
| 74 | `Action1Execute` | `TFormPerforator000002` | `0x47e3d8` | `Action1.OnExecute` |
| 75 | `N17Click` | `TFormPerforator000002` | `0x4807dc` | `N17.OnClick` |
| 76 | `SBStopClick` | `TFormPerforator000002` | `0x4807ec` | `SBStop.OnClick` |
| 77 | `SpeedButton1Click` | `TFormPerforator000002` | `0x4807f4` | `SpeedButton1.OnClick` |
| 78 | `N16Click` | `TFormPerforator000002` | `0x4807fc` | `N16.OnClick` |
| 79 | `N10Click` | `TFormPerforator000002` | `0x48082c` | `N10.OnClick` |

## `ComboBox1Change` — `Tprovform` @ `0x4749ec`

- Привязан: `provform/ComboBox1` (TComboBox) → `OnChange`
- Компоненты: `ComboBox1`, `Comments`, `Label1`, `Label2`, `Label3`, `Edit1`, `Edit2`
- Строки:
  - `Определить остаток от деления числа X на число Y (X и Y - целые числа от 0 до 255)`
  - `X=`
  - `Y=`
  - `Z=`
  - `Вычислить: Y равный сумме i  при изменении i от 1 до N, где N может принимать значения от 1 до 22`
  - `N=`
  - `Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная с младшего (нулевого) разряда, цифра "1". Число X представлено 8-разрядным двоичным кодом`
  - `Выполнить умножение: Z=XY (X и Y - целые числа от 0 до 255) путем Y-кратного суммирования множимого X`
  - `Подсчитать число N комбинаций цифр "01" в 8-разрядном двоичном коде, начиная со старших разрядов`
  - `Выполнить преобразование двоично-десятичного кода (8421) целого числа в диапазоне от 0 до 99 в двоичный код`
  - `Подсчитать число N единиц в 8-разрядном двоичном коде X`
  - `Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону младших разрядов (сдвиг логический)`
  - `Выполнить умножение положительных чисел с фиксированной запятой методом "младшими разрядами вперед". Произведение представлено 16-разрядным, а множители 8-разрядными двоичными числами`
  - `Подсчитать число одинаковых цифр, расположенных в одноименных разрядах xi  и yi 8-разрядных двоичных чисел X и Y`
  - `Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг арифметический)`
  - `Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная со старшего (седьмого) разряда, цифра "0"`
  - `Подсчитать число N комбинаций цифр "11" в 8-разрядном двоичном коде, начиная с младших разрядов`
  - `Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг логический)`
  - `Выполнить умножение положительных чисел с фиксированной запятой методом "старшими разрядами вперед". Произведение представлено 16-разрядным, а множители - 8-разрядными двоичными числами`

```c
int __fastcall ComboBox1Change(int this)
{
  int result; // eax

  result = (*(int (__fastcall **)(_DWORD))(*this->ComboBox1 + 204))(this->ComboBox1);
  switch ( result )
  {
    case 0:
      Controls::TControl::SetText(this->Comments, (const int)"Определить остаток от деления числа X на число Y (X и Y - целые числа от 0 до 255)");
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      Controls::TControl::SetText(this->Label2, (const int)"Y=");
      Controls::TControl::SetText(this->Label3, (const int)"Z=");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 1);
      result = Controls::TControl::SetVisible(this->Edit2, 1);
      break;
    case 1:
      Controls::TControl::SetText(this->Comments, (const int)"Вычислить: Y равный сумме i  при изменении i от 1 до N, где N может принимать значения от 1 до 22");
      Controls::TControl::SetText(this->Label1, (const int)"N=");
      Controls::TControl::SetText(this->Label3, (const int)"Y=");
      Controls::TControl::SetVisible(this->Label2, 0);
      result = Controls::TControl::SetVisible(this->Edit2, 0);
      break;
    case 2:
      Controls::TControl::SetText(this->Comments, (const int)"Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная с младшего (нулевого) разряда, цифра \"1\". Число X представлено 8-разрядным двоичным кодом");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 0);
      Controls::TControl::SetVisible(this->Edit2, 0);
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      result = Controls::TControl::SetText(this->Label3, (const int)"N=");
      break;
    case 3:
      Controls::TControl::SetText(this->Comments, (const int)"Выполнить умножение: Z=XY (X и Y - целые числа от 0 до 255) путем Y-кратного суммирования множимого X");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 1);
      Controls::TControl::SetVisible(this->Edit2, 1);
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      Controls::TControl::SetText(this->Label2, (const int)"Y=");
      result = Controls::TControl::SetText(this->Label3, (const int)"Z=");
      break;
    case 4:
      Controls::TControl::SetText(this->Comments, (const int)"Подсчитать число N комбинаций цифр \"01\" в 8-разрядном двоичном коде, начиная со старших разрядов");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 0);
      Controls::TControl::SetVisible(this->Edit2, 0);
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      result = Controls::TControl::SetText(this->Label3, (const int)"N=");
      break;
    case 5:
      Controls::TControl::SetText(this->Comments, (const int)"Выполнить преобразование двоично-десятичного кода (8421) целого числа в диапазоне от 0 до 99 в двоичный код");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 0);
      Controls::TControl::SetVisible(this->Edit2, 0);
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      result = Controls::TControl::SetText(this->Label3, (const int)"Z=");
      break;
    case 6:
      Controls::TControl::SetText(this->Comments, (const int)"Подсчитать число N единиц в 8-разрядном двоичном коде X");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 0);
      Controls::TControl::SetVisible(this->Edit2, 0);
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      result = Controls::TControl::SetText(this->Label3, (const int)"N=");
      break;
    case 7:
      Controls::TControl::SetText(this->Comments, (const int)"Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону младших разрядов (сдвиг логический)");
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      Controls::TControl::SetText(this->Label2, (const int)"N=");
      Controls::TControl::SetText(this->Label3, (const int)"Z=");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 1);
      result = Controls::TControl::SetVisible(this->Edit2, 1);
      break;
    case 8:
      Controls::TControl::SetText(this->Comments, (const int)"Выполнить умножение положительных чисел с фиксированной запятой методом \"младшими разрядами вперед\". Произведение представлено 16-разрядным, а множители 8-разрядными двоичными числами");
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      Controls::TControl::SetText(this->Label2, (const int)"Y=");
      Controls::TControl::SetText(this->Label3, (const int)"Z=");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 1);
      result = Controls::TControl::SetVisible(this->Edit2, 1);
      break;
    case 9:
      Controls::TControl::SetText(this->Comments, (const int)"Подсчитать число одинаковых цифр, расположенных в одноименных разрядах xi  и yi 8-разрядных двоичных чисел X и Y");
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      Controls::TControl::SetText(this->Label2, (const int)"Y=");
      Controls::TControl::SetText(this->Label3, (const int)"N=");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 1);
      result = Controls::TControl::SetVisible(this->Edit2, 1);
      break;
    case 10:
      Controls::TControl::SetText(this->Comments, (const int)"Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг арифметический)");
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      Controls::TControl::SetText(this->Label2, (const int)"N=");
      Controls::TControl::SetText(this->Label3, (const int)"Z=");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 1);
      result = Controls::TControl::SetVisible(this->Edit2, 1);
      break;
    case 11:
      Controls::TControl::SetText(this->Comments, (const int)"Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная со старшего (седьмого) разряда, цифра \"0\"");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 0);
      Controls::TControl::SetVisible(this->Edit2, 0);
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      result = Controls::TControl::SetText(this->Label3, (const int)"N=");
      break;
    case 12:
      Controls::TControl::SetText(this->Comments, (const int)"Подсчитать число N комбинаций цифр \"11\" в 8-разрядном двоичном коде, начиная с младших разрядов");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 0);
      Controls::TControl::SetVisible(this->Edit2, 0);
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      result = Controls::TControl::SetText(this->Label3, (const int)"N=");
      break;
    case 13:
      Controls::TControl::SetText(this->Comments, (const int)"Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг логический)");
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      Controls::TControl::SetText(this->Label2, (const int)"N=");
      Controls::TControl::SetText(this->Label3, (const int)"Z=");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 1);
      result = Controls::TControl::SetVisible(this->Edit2, 1);
      break;
    case 14:
      Controls::TControl::SetText(this->Comments, (const int)"Выполнить умножение положительных чисел с фиксированной запятой методом \"старшими разрядами вперед\". Произведение представлено 16-разрядным, а множители - 8-разрядными двоичными числами");
      Controls::TControl::SetText(this->Label1, (const int)"X=");
      Controls::TControl::SetText(this->Label2, (const int)"Y=");
      Controls::TControl::SetText(this->Label3, (const int)"Z=");
      Controls::TControl::SetVisible(this->Label1, 1);
      Controls::TControl::SetVisible(this->Edit1, 1);
      Controls::TControl::SetVisible(this->Label2, 1);
      result = Controls::TControl::SetVisible(this->Edit2, 1);
      break;
    default:
      return result;
  }
  return result;
}
```

## `Button1Click` — `Tprovform` @ `0x475844`

- Привязан: `provform/Button1` (TButton) → `OnClick` — Caption: `Вычислить`
- Компоненты: `Edit1`, `Edit2`, `ComboBox1`, `Edit3`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `1`
  - `01`
  - `00000000`
  - `0`
  - `11`

```c
int __usercall Button1Click@<eax>(int this@<eax>, int a2@<edi>)
{
  int v3; // ebx
  int v4; // eax
  int v5; // eax
  int v6; // ebx
  int i; // ebx
  char v8; // zf
  int v9; // edi
  int j; // ebx
  int v11; // eax
  int v12; // eax
  int v13; // ebx
  int k; // ebx
  int m; // ebx
  int n; // ebx
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-Ch] [ebp-7Ch] BYREF
  void *v19; // [esp-8h] [ebp-78h]
  int *v20; // [esp-4h] [ebp-74h]
  void *v21; // [esp+0h] [ebp-70h]
  int v22; // [esp+Ch] [ebp-64h] BYREF
  void *v23; // [esp+10h] [ebp-60h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v24; // [esp+14h] [ebp-5Ch] BYREF
  int v25; // [esp+18h] [ebp-58h] BYREF
  int v26; // [esp+1Ch] [ebp-54h] BYREF
  void *v27; // [esp+20h] [ebp-50h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v28; // [esp+24h] [ebp-4Ch] BYREF
  int v29; // [esp+28h] [ebp-48h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v30; // [esp+2Ch] [ebp-44h] BYREF
  void *v31; // [esp+30h] [ebp-40h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v32; // [esp+34h] [ebp-3Ch] BYREF
  int v33; // [esp+38h] [ebp-38h] BYREF
  void *v34[2]; // [esp+3Ch] [ebp-34h] BYREF
  _DWORD v35[2]; // [esp+44h] [ebp-2Ch] BYREF
  int v36; // [esp+4Ch] [ebp-24h] BYREF
  int v37; // [esp+50h] [ebp-20h] BYREF
  int v38[2]; // [esp+54h] [ebp-1Ch] BYREF
  int v39; // [esp+5Ch] [ebp-14h] BYREF
  int v40; // [esp+60h] [ebp-10h] BYREF
  int v41; // [esp+64h] [ebp-Ch] BYREF
  int v42; // [esp+68h] [ebp-8h] BYREF
  int v43; // [esp+6Ch] [ebp-4h]
  int savedregs; // [esp+70h] [ebp+0h] BYREF

  v20 = &savedregs;
  v19 = &loc_475DAA;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    Controls::TControl::GetText(this->Edit1);
    Controls::TControl::GetText(this->Edit2);
    v43 = sub_46E20C(v42);
    v3 = sub_46E20C(v41);
  }
  else
  {
    Controls::TControl::GetText(this->Edit1);
    v43 = Sysutils::StrToInt(v38[1]);
    Controls::TControl::GetText(this->Edit2);
    v4 = Sysutils::StrToInt(v38[0]);
    v3 = v4;
    LOWORD(v4) = v43;
    sub_46E350(v4, 8, &v42, v20, v19, ExceptionList);
    sub_46E350(v3, 8, &v41, v20, v19, ExceptionList);
  }
  switch ( (*(int (__fastcall **)(_DWORD, _DWORD))(*this->ComboBox1 + 204))(
             this->ComboBox1,
             *this->ComboBox1) )
  {
    case 0:
      a2 = v43 % v3;
      sub_46E350(v43 % v3, 8, &v40, v21, v20, v19);
      break;
    case 1:
      a2 = 0;
      v5 = v43;
      if ( v43 > 0 )
      {
        v6 = 1;
        do
        {
          a2 += v6++;
          --v5;
        }
        while ( v5 );
      }
      sub_46E350(a2, 8, &v40, v21, v20, v19);
      break;
    case 2:
      for ( i = 0; i != 8; ++i )
      {
        System::__linkproc__ LStrCopy(&v37);
        System::__linkproc__ LStrCmp(v37, "1");
        if ( v8 )
          break;
      }
      goto LABEL_13;
    case 3:
      a2 = v3 * v43;
      sub_46E350(v3 * v43, 8, &v40, v21, v20, v19);
      break;
    case 4:
      v9 = 0;
      for ( j = 1; j != 9; ++j )
      {
        System::__linkproc__ LStrCopy(&v36);
        System::__linkproc__ LStrCmp(v36, "01");
        if ( v8 )
          ++v9;
      }
      goto LABEL_41;
    case 5:
      System::__linkproc__ LStrCopy(v35);
      v11 = sub_46E20C(v35[0]);
      Sysutils::IntToStr(v11);
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v35[1];
      System::__linkproc__ LStrCopy(v34);
      v12 = sub_46E20C(v34[0]);
      Sysutils::IntToStr(v12);
      System::__linkproc__ LStrCat3((int)&v39, v34[1], ExceptionList);
      v13 = Sysutils::StrToInt(v39);
      sub_46E350(v13, 8, &v40, v21, v20, v19);
      a2 = sub_46E20C(v40);
      break;
    case 6:
      v9 = 0;
      for ( k = 1; k != 9; ++k )
      {
        System::__linkproc__ LStrCopy(&v33);
        System::__linkproc__ LStrCmp(v33, "1");
        if ( v8 )
          ++v9;
      }
      goto LABEL_41;
    case 7:
      System::__linkproc__ LStrLAsg(&v39, "00000000");
      System::__linkproc__ LStrCopy(&v32);
      ExceptionList = v32;
      System::__linkproc__ LStrCopy(&v31);
      System::__linkproc__ LStrCat3((int)&v40, v31, ExceptionList);
      a2 = sub_46E20C(v40);
      break;
    case 8:
    case 14:
      a2 = v3 * v43;
      sub_46E350(v3 * v43, 16, &v40, v21, v20, v19);
      break;
    case 9:
      v9 = 0;
      for ( m = 1; m != 9; ++m )
      {
        System::__linkproc__ LStrCopy(&v30);
        ExceptionList = v30;
        System::__linkproc__ LStrCopy(&v29);
        System::__linkproc__ LStrCmp(ExceptionList, v29);
        if ( v8 )
          ++v9;
      }
      goto LABEL_41;
    case 10:
      System::__linkproc__ LStrLAsg(&v39, "00000000");
      System::__linkproc__ LStrCopy(&v28);
      ExceptionList = v28;
      System::__linkproc__ LStrCopy(&v27);
      System::__linkproc__ LStrCat3((int)&v40, v27, ExceptionList);
      a2 = sub_46E20C(v40);
      break;
    case 11:
      for ( i = 7; i != -1; --i )
      {
        System::__linkproc__ LStrCopy(&v26);
        System::__linkproc__ LStrCmp(v26, "0");
        if ( v8 )
          break;
      }
LABEL_13:
      sub_46E350(i, 8, &v40, v21, v20, v19);
      a2 = sub_46E20C(v40);
      break;
    case 12:
      v9 = 0;
      for ( n = 1; n != 9; ++n )
      {
        System::__linkproc__ LStrCopy(&v25);
        System::__linkproc__ LStrCmp(v25, "11");
        if ( v8 )
          ++v9;
      }
LABEL_41:
      sub_46E350(v9, 8, &v40, v21, v20, v19);
      a2 = sub_46E20C(v40);
      break;
    case 13:
      System::__linkproc__ LStrLAsg(&v39, "00000000");
      System::__linkproc__ LStrCopy(&v24);
      ExceptionList = v24;
      System::__linkproc__ LStrCopy(&v23);
      System::__linkproc__ LStrCat3((int)&v40, v23, ExceptionList);
      a2 = sub_46E20C(v40);
      break;
    default:
      break;
  }
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    Controls::TControl::SetText(this->Edit3, v40);
  }
  else
  {
    Sysutils::IntToStr(a2);
    Controls::TControl::SetText(this->Edit3, v22);
  }
  __writefsdword(0, (unsigned int)v19);
  v21 = &loc_475DB1;
  System::__linkproc__ LStrArrayClr(&v22, 18);
  System::__linkproc__ LStrArrayClr(v38, 2);
  return System::__linkproc__ LStrArrayClr(&v39, 4);
}
```

## `Button2Click` — `Tprovform` @ `0x475dfc`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall Button2Click(_DWORD *this)
{
  Controls::TControl *v1; // ebx
  int v2; // eax
  Controls::TControl *v3; // ebx
  int v4; // eax
  Controls::TControl *v5; // ebx
  int v6; // eax
  Controls::TControl *v7; // ebx
  int v8; // eax
  Controls::TControl *v9; // ebx
  int v10; // eax
  Controls::TControl *v11; // ebx
  int v12; // eax
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-18h] [ebp-58h] BYREF
  void *v15; // [esp-14h] [ebp-54h]
  int *v16; // [esp-10h] [ebp-50h]
  unsigned int v17[2]; // [esp-Ch] [ebp-4Ch] BYREF
  int *v18; // [esp-4h] [ebp-44h]
  int v19; // [esp+Ch] [ebp-34h] BYREF
  int v20; // [esp+10h] [ebp-30h] BYREF
  int v21; // [esp+14h] [ebp-2Ch] BYREF
  int v22; // [esp+18h] [ebp-28h] BYREF
  int v23; // [esp+1Ch] [ebp-24h] BYREF
  int v24; // [esp+20h] [ebp-20h] BYREF
  int v25; // [esp+24h] [ebp-1Ch] BYREF
  int v26; // [esp+28h] [ebp-18h] BYREF
  int v27; // [esp+2Ch] [ebp-14h] BYREF
  int v28; // [esp+30h] [ebp-10h] BYREF
  int v29; // [esp+34h] [ebp-Ch] BYREF
  int v30; // [esp+38h] [ebp-8h] BYREF
  _DWORD *v31; // [esp+3Ch] [ebp-4h]
  int savedregs; // [esp+40h] [ebp+0h] BYREF

  v31 = this;
  v18 = &savedregs;
  v17[1] = (unsigned int)&loc_47602C;
  v17[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v17);
  v16 = &savedregs;
  v15 = &loc_475F7B;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 10;
    v1 = (Controls::TControl *)v31[194];
    Controls::TControl::GetText(v1);
    v2 = sub_46E20C(v29);
    Sysutils::IntToStr(v2);
    Controls::TControl::SetText(v1, v30);
    v3 = (Controls::TControl *)v31[193];
    Controls::TControl::GetText(v3);
    v4 = sub_46E20C(v27);
    Sysutils::IntToStr(v4);
    Controls::TControl::SetText(v3, v28);
    v5 = (Controls::TControl *)v31[197];
    Controls::TControl::GetText(v5);
    v6 = sub_46E20C(v25);
    Sysutils::IntToStr(v6);
    Controls::TControl::SetText(v5, v26);
  }
  else
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 2;
    v7 = (Controls::TControl *)v31[194];
    Controls::TControl::GetText(v7);
    v8 = Sysutils::StrToInt(v23);
    sub_46E350(v8, 8, &v24, v16, v15, ExceptionList);
    Controls::TControl::SetText(v7, v24);
    v9 = (Controls::TControl *)v31[193];
    Controls::TControl::GetText(v9);
    v10 = Sysutils::StrToInt(v21);
    sub_46E350(v10, 8, &v22, v16, v15, ExceptionList);
    Controls::TControl::SetText(v9, v22);
    v11 = (Controls::TControl *)v31[197];
    Controls::TControl::GetText(v11);
    v12 = Sysutils::StrToInt(v19);
    sub_46E350(v12, 8, &v20, v16, v15, ExceptionList);
    Controls::TControl::SetText(v11, v20);
  }
  __writefsdword(0, (unsigned int)ExceptionList);
  __writefsdword(0, v17[0]);
  v18 = (int *)&loc_476033;
  System::__linkproc__ LStrClr(&v19);
  System::__linkproc__ LStrClr(&v20);
  System::__linkproc__ LStrClr(&v21);
  System::__linkproc__ LStrClr(&v22);
  System::__linkproc__ LStrClr(&v23);
  System::__linkproc__ LStrClr(&v24);
  System::__linkproc__ LStrClr(&v25);
  System::__linkproc__ LStrClr(&v26);
  System::__linkproc__ LStrClr(&v27);
  System::__linkproc__ LStrClr(&v28);
  System::__linkproc__ LStrClr(&v29);
  return System::__linkproc__ LStrClr(&v30);
}
```

## `FormCreate` — `Tprovform` @ `0x476058`

- Привязан: `provform` (Tprovform) → `OnCreate` — Caption: `Проверка`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
void FormCreate()
{
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 10;
}
```

## `SpeedButton1Click` — `Tprovform` @ `0x476064`

- Привязан: `provform/SpeedButton1` (TSpeedButton) → `OnClick`
- Компоненты: `ComboBox1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall SpeedButton1Click(int this)
{
  int v1; // ebx
  Controls::TControl *v2; // ebx
  int v3; // eax
  Controls::TControl *v4; // ebx
  int v5; // eax
  Controls::TControl *v6; // ebx
  int v7; // eax
  Controls::TControl *v8; // esi
  int v9; // eax
  Controls::TControl *v10; // esi
  int v11; // eax
  Controls::TControl *v12; // esi
  int v13; // eax
  struct _EXCEPTION_REGISTRATION_RECORD *v15; // [esp-14h] [ebp-54h] BYREF
  void *v16; // [esp-10h] [ebp-50h]
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-Ch] [ebp-4Ch] BYREF
  void *v18; // [esp-8h] [ebp-48h]
  int *v19; // [esp-4h] [ebp-44h]
  void *v20; // [esp+0h] [ebp-40h]
  int v21; // [esp+Ch] [ebp-34h] BYREF
  int v22; // [esp+10h] [ebp-30h] BYREF
  int v23; // [esp+14h] [ebp-2Ch] BYREF
  int v24; // [esp+18h] [ebp-28h] BYREF
  int v25; // [esp+1Ch] [ebp-24h] BYREF
  int v26; // [esp+20h] [ebp-20h] BYREF
  int v27; // [esp+24h] [ebp-1Ch] BYREF
  int v28; // [esp+28h] [ebp-18h] BYREF
  int v29; // [esp+2Ch] [ebp-14h] BYREF
  int v30; // [esp+30h] [ebp-10h] BYREF
  int v31; // [esp+34h] [ebp-Ch] BYREF
  int v32; // [esp+38h] [ebp-8h] BYREF
  int v33; // [esp+3Ch] [ebp-4h]
  int savedregs; // [esp+40h] [ebp+0h] BYREF

  v33 = this;
  v19 = &savedregs;
  v18 = &loc_4762C9;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  if ( (*(int (__fastcall **)(_DWORD, _DWORD))(*this->ComboBox1 + 204))(
         this->ComboBox1,
         *this->ComboBox1) == 8
    || (*(int (__fastcall **)(_DWORD))(**(_DWORD **)(v33 + 760) + 204))(*(_DWORD *)(v33 + 760)) == 14 )
  {
    v1 = 16;
  }
  else
  {
    v1 = 8;
  }
  ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)&savedregs;
  v16 = &loc_476218;
  v15 = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&v15);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 10;
    v2 = *(Controls::TControl **)(v33 + 776);
    Controls::TControl::GetText(v2);
    v3 = sub_46E20C(v31);
    Sysutils::IntToStr(v3);
    Controls::TControl::SetText(v2, v32);
    v4 = *(Controls::TControl **)(v33 + 772);
    Controls::TControl::GetText(v4);
    v5 = sub_46E20C(v29);
    Sysutils::IntToStr(v5);
    Controls::TControl::SetText(v4, v30);
    v6 = *(Controls::TControl **)(v33 + 788);
    Controls::TControl::GetText(v6);
    v7 = sub_46E20C(v27);
    Sysutils::IntToStr(v7);
    Controls::TControl::SetText(v6, v28);
  }
  else
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 2;
    v8 = *(Controls::TControl **)(v33 + 776);
    Controls::TControl::GetText(v8);
    v9 = Sysutils::StrToInt(v25);
    sub_46E350(v9, 8, &v26, ExceptionList, v16, v15);
    Controls::TControl::SetText(v8, v26);
    v10 = *(Controls::TControl **)(v33 + 772);
    Controls::TControl::GetText(v10);
    v11 = Sysutils::StrToInt(v23);
    sub_46E350(v11, 8, &v24, ExceptionList, v16, v15);
    Controls::TControl::SetText(v10, v24);
    v12 = *(Controls::TControl **)(v33 + 788);
    Controls::TControl::GetText(v12);
    v13 = Sysutils::StrToInt(v21);
    sub_46E350(v13, v1, &v22, ExceptionList, v16, v15);
    Controls::TControl::SetText(v12, v22);
  }
  __writefsdword(0, (unsigned int)v15);
  __writefsdword(0, (unsigned int)v18);
  v20 = &loc_4762D0;
  System::__linkproc__ LStrClr(&v21);
  System::__linkproc__ LStrClr(&v22);
  System::__linkproc__ LStrClr(&v23);
  System::__linkproc__ LStrClr(&v24);
  System::__linkproc__ LStrClr(&v25);
  System::__linkproc__ LStrClr(&v26);
  System::__linkproc__ LStrClr(&v27);
  System::__linkproc__ LStrClr(&v28);
  System::__linkproc__ LStrClr(&v29);
  System::__linkproc__ LStrClr(&v30);
  System::__linkproc__ LStrClr(&v31);
  return System::__linkproc__ LStrClr(&v32);
}
```

## `FormCreate` — `TVopros` @ `0x476720`

- Привязан: `Vopros` (TVopros) → `OnCreate` — Caption: `Вопросы`
- Компоненты: `Memo1`, `Comments`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `1. Перечислите одноместные и двухместные операции, выполняемые в операционном устройстве (ОУ).`
  - `2. Что может выступать в качестве источника операнда для АЛУ?`
  - `3. Приведите пример операции, в которой источниками операндов являются два различных регистра, а результат записывается в третий регистр.`
  - `4. Как обнулить какой-либо регистр РЗУ?`
  - `5. При сдвиге содержимого регистра РЗУ признаки логических условий формируются для результата или исходного операнда?`
  - `6. Приведите пример микрокоманды, в которой содержимое регистра РЗУ вначале выдается на выходную шину, а затем увеличивается на единицу.`
  - `7. Как проверить равно ли содержимое регистра Q нулю?`
  - `8. В чем состоит различие признаков C8 и OVR?`
  - `9. К чему приведёт сигнал "Лог. 1" на входе ^OE?`
  - `1. Перечислите источники адреса микрокоманды в УУ.`
  - `2. Из каких шагов складывается рабочий цикл устройства управления (УУ)? `
  - `3. Какие микроинструкции можно использовать при кодировании: а) линейных, б) разветвленных, в) циклических микропрограмм?`
  - `4. Как в УУ осуществляется переход по коду операции?`
  - `5. С какой целью в УУ предусмотрена возможность инвертирования кода логического условия?`
  - `6. Как в УУ выполняется обращение к подмикропрограммам?`
  - `7. В чем состоит преимущество включения в состав УУ счетчика циклов микропрограмм?`
  - `8. Как в УУ любая микрокоманда условного перехода может быть превращена в микрокоманду безусловного перехода?`
  - `9. Какие преимущества и недостатки имеют устройства управления с "программируемой" логикой по сравнению с устройствами управления на основе "жесткой" логики?`
  - `1. Как осуществляется маскирование запросов прерываний на аппаратном уровне?`
  - `2. Как осуществляется выбор запроса с наивысшим приоритетом?`
  - `3. Куда поступает код прерывания в модели виртуальной ЭВМ?`
  - `4. Как реализуется обработка прерываний в устройстве управления?`
  - `5. Как сохраняются параметры прерываний программы?`

```c
int __fastcall TVopros_FormCreate(int this)
{
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 2;
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 1;
  do
  {
    System::__linkproc__ LStrClr("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
    ++"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя";
  }
  while ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" != 10 );
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", "1. Перечислите одноместные и двухместные операции, выполняемые в операционном устройстве (ОУ).");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[1], "2. Что может выступать в качестве источника операнда для АЛУ?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[2], "3. Приведите пример операции, в которой источниками операндов являются два различных регистра, а результат записывается в третий регистр.");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[3], "4. Как обнулить какой-либо регистр РЗУ?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[4], "5. При сдвиге содержимого регистра РЗУ признаки логических условий формируются для результата или исходного операнда?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[5], "6. Приведите пример микрокоманды, в которой содержимое регистра РЗУ вначале выдается на выходную шину, а затем увеличивается на единицу.");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[6], "7. Как проверить равно ли содержимое регистра Q нулю?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[7], "8. В чем состоит различие признаков C8 и OVR?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[8], "9. К чему приведёт сигнал \"Лог. 1\" на входе ^OE?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10], "1. Перечислите источники адреса микрокоманды в УУ.");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[11], "2. Из каких шагов складывается рабочий цикл устройства управления (УУ)? ");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[12], "3. Какие микроинструкции можно использовать при кодировании: а) линейных, б) разветвленных, в) циклических микропрограмм?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[13], "4. Как в УУ осуществляется переход по коду операции?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[14], "5. С какой целью в УУ предусмотрена возможность инвертирования кода логического условия?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[15], "6. Как в УУ выполняется обращение к подмикропрограммам?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[16], "7. В чем состоит преимущество включения в состав УУ счетчика циклов микропрограмм?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[17], "8. Как в УУ любая микрокоманда условного перехода может быть превращена в микрокоманду безусловного перехода?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[18], "9. Какие преимущества и недостатки имеют устройства управления с \"программируемой\" логикой по сравнению с устройствами управления на основе \"жесткой\" логики?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[30], "1. Как осуществляется маскирование запросов прерываний на аппаратном уровне?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[31], "2. Как осуществляется выбор запроса с наивысшим приоритетом?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[32], "3. Куда поступает код прерывания в модели виртуальной ЭВМ?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[33], "4. Как реализуется обработка прерываний в устройстве управления?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[34], "5. Как сохраняются параметры прерываний программы?");
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 1;
  (*(void (__fastcall **)(_DWORD))(*this->Memo1 + 224))(this->Memo1);
  (*(void (__fastcall **)(_DWORD))(*this->Comments + 224))(this->Comments);
  return (*(int (__fastcall **)(_DWORD, int))(**(_DWORD **)(this->Comments + 544) + 44))(
           *(_DWORD *)(this->Comments + 544),
           "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
}
```

## `Button1Click` — `TVopros` @ `0x4770f8`

- Привязан: `Vopros/Button1` (TBitBtn) → `OnClick` — Caption: `Next`
- Компоненты: `Memo1`, `Button2`, `Button1`, `Button3`, `Comments`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
// bad sp value at call has been detected, the output may be wrong!
int __fastcall TVopros_Button1Click(int this, int a2, int a3)
{
  _DWORD v5[5]; // [esp-14h] [ebp-18h] BYREF
  int v6; // [esp+0h] [ebp-4h] BYREF
  void *savedregs; // [esp+4h] [ebp+0h] BYREF

  v6 = 0;
  v5[2] = &savedregs;
  v5[1] = &loc_47725D;
  v5[0] = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v5);
  (*(void (__fastcall **)(_DWORD, _DWORD, int, void *, _DWORD))(*this->Memo1 + 196))(
    this->Memo1,
    *this->Memo1,
    a3,
    &loc_47725D,
    v5[0]);
  (*(void (__fastcall **)(_DWORD, int *))(**(_DWORD **)(this->Memo1 + 544) + 28))(
    *(_DWORD *)(this->Memo1 + 544),
    &v6);
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"], v6);
  Controls::TControl::SetVisible(this->Button2, 1);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 1 || "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" != 9 )
      ++"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя";
  }
  else if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" != 5 )
  {
    ++"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя";
  }
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 1 || "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 9 )
      goto LABEL_12;
  }
  else if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 5 )
  {
LABEL_12:
    Controls::TControl::SetVisible(this->Button1, 0);
    Controls::TControl::SetVisible(this->Button3, 1);
  }
  (*(void (__fastcall **)(_DWORD))(*this->Comments + 224))(this->Comments);
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this->Comments + 544) + 44))(
    *(_DWORD *)(this->Comments + 544),
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
  (*(void (__fastcall **)(_DWORD))(*this->Memo1 + 224))(this->Memo1);
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this->Memo1 + 544) + 44))(
    *(_DWORD *)(this->Memo1 + 544),
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
  __writefsdword(0, v5[4]);
  savedregs = &loc_477264;
  return System::__linkproc__ LStrClr(&v6);
}
```

## `Button2Click` — `TVopros` @ `0x47726c`

- Привязан: `Vopros/Button2` (TBitBtn) → `OnClick` — Caption: `Prev`
- Компоненты: `Memo1`, `Button1`, `Button3`, `Button2`, `Comments`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall TVopros_Button2Click(int this)
{
  (*(void (__fastcall **)(_DWORD))(*this->Memo1 + 196))(this->Memo1);
  Controls::TControl::SetVisible(this->Button1, 1);
  Controls::TControl::SetVisible(this->Button3, 0);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" > 1 )
    --"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя";
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 1 )
    Controls::TControl::SetVisible(this->Button2, 0);
  (*(void (__fastcall **)(_DWORD))(*this->Comments + 224))(this->Comments);
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this->Comments + 544) + 44))(
    *(_DWORD *)(this->Comments + 544),
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
  (*(void (__fastcall **)(_DWORD))(*this->Memo1 + 224))(this->Memo1);
  return (*(int (__fastcall **)(_DWORD, int))(**(_DWORD **)(this->Memo1 + 544) + 44))(
           *(_DWORD *)(this->Memo1 + 544),
           "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
}
```

## `Button3Click` — `TVopros` @ `0x477330`

- Привязан: `Vopros/Button3` (TBitBtn) → `OnClick` — Caption: `OK`
- Компоненты: `Memo1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
// bad sp value at call has been detected, the output may be wrong!
int __fastcall Button3Click(int this)
{
  _DWORD v2[4]; // [esp-10h] [ebp-14h] BYREF
  int v3; // [esp+0h] [ebp-4h] BYREF
  void *savedregs; // [esp+4h] [ebp+0h] BYREF

  v3 = 0;
  v2[2] = &savedregs;
  v2[1] = &loc_47739B;
  v2[0] = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v2);
  (*(void (__fastcall **)(_DWORD, int *, _DWORD, void *, _DWORD))(**(_DWORD **)(this->Memo1 + 544) + 28))(
    *(_DWORD *)(this->Memo1 + 544),
    &v3,
    **(_DWORD **)(this->Memo1 + 544),
    &loc_47739B,
    v2[0]);
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"], v3);
  Forms::TCustomForm::Close("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  __writefsdword(0, v2[3]);
  savedregs = &loc_4773A2;
  return System::__linkproc__ LStrClr(&v3);
}
```

## `FormShow` — `TVopros` @ `0x4773a8`

- Привязан: `Vopros` (TVopros) → `OnShow` — Caption: `Вопросы`
- Компоненты: `Memo1`

```c
int __fastcall FormShow(int this)
{
  return (*(int (__fastcall **)(_DWORD))(*this->Memo1 + 196))(this->Memo1);
}
```

## `FormCreate` — `TFormPerforator000002` @ `0x478368`

- Привязан: `FormPerforator000002` (TFormPerforator000002) → `OnCreate` — Caption: `Имитатор устройства управления`
- Строки:
  - `Ѓ`
  - `ѕ`
  - `±`
  - `‚`
  - `’`
  - `Я`
  - `с`
  - `п`
  - `х`
  - `Ђ`
  - `џ`
  - `ў`
  - `¤`
  - `Ў`
  - `‹`
  - `н`
  - ` - Без имени`
  - `NN:   7777     1111   11   1  1   1    1    1 |1  1   1  1`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `label`
  - `:`
  - `Fixedsys`
  - `Arial Cyr`
  - ` - `
  - `" произошла ошибка. `
  - `Возможно у него неверный формат. `
  - `Ошибка`
  - `"`

```c
int __fastcall TFormPerforator000002_FormCreate(Controls::TControl *this, int a2)
{
  int v3; // edi
  int v4; // esi
  int SystemMetrics; // eax
  int v6; // eax
  int v7; // ecx
  int v8; // edx
  int i; // esi
  int v10; // eax
  int v11; // edi
  int j; // esi
  int v13; // eax
  int v14; // edx
  int v15; // edi
  int v16; // edx
  char v17; // zf
  Classes::TCollectionItem *v18; // eax
  Classes::TCollectionItem *v19; // eax
  int v20; // eax
  int v21; // eax
  int v22; // ecx
  int v23; // ecx
  const CHAR *v24; // eax
  int v25; // ecx
  const CHAR *v26; // eax
  int v28; // [esp-10h] [ebp-70h]
  unsigned int v29[2]; // [esp-Ch] [ebp-6Ch] BYREF
  int *v30; // [esp-4h] [ebp-64h]
  int v31; // [esp+Ch] [ebp-54h] BYREF
  int v32; // [esp+10h] [ebp-50h] BYREF
  int v33; // [esp+18h] [ebp-48h] BYREF
  int v34[3]; // [esp+1Ch] [ebp-44h] BYREF
  int v35; // [esp+28h] [ebp-38h] BYREF
  void *v36; // [esp+2Ch] [ebp-34h] BYREF
  int v37; // [esp+30h] [ebp-30h] BYREF
  int v38[2]; // [esp+34h] [ebp-2Ch] BYREF
  int v39; // [esp+3Ch] [ebp-24h] BYREF
  int v40[2]; // [esp+40h] [ebp-20h] BYREF
  int v41[2]; // [esp+48h] [ebp-18h] BYREF
  int v42; // [esp+50h] [ebp-10h] BYREF
  int v43[3]; // [esp+54h] [ebp-Ch] BYREF
  int savedregs; // [esp+60h] [ebp+0h] BYREF

  v43[2] = a2;
  v30 = &savedregs;
  v29[1] = (unsigned int)&loc_478BC6;
  v29[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v29);
  System::__linkproc__ LStrCat((int)this + 1396, "Ѓ");
  System::__linkproc__ LStrCat((int)this + 1396, "ѕ");
  System::__linkproc__ LStrCat((int)this + 1396, "±");
  System::__linkproc__ LStrCat((int)this + 1396, "‚");
  System::__linkproc__ LStrCat((int)this + 1396, "’");
  System::__linkproc__ LStrCat((int)this + 1396, "Я");
  System::__linkproc__ LStrCat((int)this + 1396, "с");
  System::__linkproc__ LStrCat((int)this + 1396, "п");
  System::__linkproc__ LStrCat((int)this + 1396, "п");
  System::__linkproc__ LStrCat((int)this + 1396, "х");
  System::__linkproc__ LStrCat((int)this + 1396, "Я");
  System::__linkproc__ LStrCat((int)this + 1396, "Я");
  System::__linkproc__ LStrCat((int)this + 1396, "Я");
  System::__linkproc__ LStrCat((int)this + 1396, "Я");
  System::__linkproc__ LStrCat((int)this + 1396, "Я");
  System::__linkproc__ LStrCat((int)this + 1396, "Ђ");
  System::__linkproc__ LStrCat((int)this + 1396, "џ");
  System::__linkproc__ LStrCat((int)this + 1396, "ў");
  System::__linkproc__ LStrCat((int)this + 1396, "џ");
  System::__linkproc__ LStrCat((int)this + 1396, "¤");
  System::__linkproc__ LStrCat((int)this + 1396, "Ў");
  System::__linkproc__ LStrCat((int)this + 1396, "џ");
  System::__linkproc__ LStrCat((int)this + 1396, "Я");
  System::__linkproc__ LStrCat((int)this + 1396, "‹");
  System::__linkproc__ LStrCat((int)this + 1396, "н");
  System::__linkproc__ LStrCat((int)this + 1396, "Ѓ");
  System::__linkproc__ LStrCat((int)this + 1396, "н");
  v3 = unknown_libname_83(*((_DWORD *)this + 349));
  if ( v3 > 0 )
  {
    v4 = 1;
    do
    {
      *(_BYTE *)(j_unknown_libname_84_0((char *)this + 1396) + v4 - 1) = *(_BYTE *)(*((_DWORD *)this + 349) + v4 - 1)
                                                                       + 65;
      ++v4;
      --v3;
    }
    while ( v3 );
  }
  System::__linkproc__ LStrClr((char *)this + 1260);
  Controls::TControl::GetText(this);
  System::__linkproc__ LStrAsg((char *)this + 1264, v43[1]);
  *((_BYTE *)this + 1269) = 1;
  Controls::TControl::GetText(this);
  System::__linkproc__ LStrCat((int)v43, " - Без имени");
  Controls::TControl::SetText(this, v43[0]);
  *((_DWORD *)this + 345) = 0;
  System::__linkproc__ LStrClr((char *)this + 1384);
  System::__linkproc__ LStrClr((char *)this + 1388);
  sub_46EB3C(
    *((Controls::TControl **)this + 190),
    (int)"NN:   7777     1111   11   1  1   1    1    1 |1  1   1  1",
    64,
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[0],
    (Controls::TWinControl *)1);
  v28 = Controls::TControl::GetClientHeight(this) - 390;
  SystemMetrics = GetSystemMetrics(3);
  v6 = sub_46E204(SystemMetrics + 20, v28);
  sub_46EA3C(*((Controls::TWinControl **)this + 190), v6);
  LOWORD(v7) = 2;
  LOWORD(v8) = 1;
  sub_4721C4(*((Controls::TControl **)this + 190), v8, v7, (int)sub_46E3E0);
  Controls::TControl::SetTop(
    *((Controls::TControl **)this + 299),
    *(_DWORD *)(*((_DWORD *)this + 190) + 76) + *(_DWORD *)(*((_DWORD *)this + 190) + 68));
  Controls::TControl::SetTop(
    *((Controls::TControl **)this + 293),
    *(_DWORD *)(*((_DWORD *)this + 299) + 76) + *(_DWORD *)(*((_DWORD *)this + 299) + 68));
  Controls::TControl::SetTop(
    *((Controls::TControl **)this + 220),
    *(_DWORD *)(*((_DWORD *)this + 293) + 76) + *(_DWORD *)(*((_DWORD *)this + 293) + 68));
  *((_DWORD *)this + 318) = cls_StdCtrls_TLabel;
  for ( i = 1; i != 6; ++i )
  {
    v10 = (*(int (**)(void))(*((_DWORD *)this + 318) + 44))();
    *((_DWORD *)this + i + 322) = v10;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v10 + 104))(v10, *((_DWORD *)this + 250));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + i + 322), 3);
    Controls::TControl::SetTop(*((Controls::TControl **)this + i + 322), 16 * i - 14);
    Sysutils::IntToStr(i);
    System::__linkproc__ LStrCat3((int)&v42, "label", (void *)v41[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + i + 322) + 24))(*((_DWORD *)this + i + 322), v42);
    unknown_libname_826(*((_DWORD *)this + i + 322), *(_DWORD *)(*((_DWORD *)this + 190) + 104));
    Controls::TControl::SetVisible(*((Controls::TControl **)this + i + 322), 1);
    v11 = (*(int (**)(void))(*((_DWORD *)this + 318) + 44))();
    *((_DWORD *)this + i + 327) = v11;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v11 + 104))(v11, *((_DWORD *)this + 266));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + i + 327), 3);
    Controls::TControl::SetTop(*((Controls::TControl **)this + i + 327), 16 * i - 14);
    Sysutils::IntToStr(i);
    System::__linkproc__ LStrCat3((int)v41, "label", (void *)v40[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + i + 327) + 24))(*((_DWORD *)this + i + 327), v41[0]);
    unknown_libname_826(*((_DWORD *)this + i + 327), *(_DWORD *)(*((_DWORD *)this + 190) + 104));
    Controls::TControl::SetVisible(*((Controls::TControl **)this + i + 327), 1);
  }
  for ( j = 0; j != 6; ++j )
  {
    v13 = (*(int (**)(void))(*((_DWORD *)this + 318) + 44))();
    *((_DWORD *)this + j + 333) = v13;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v13 + 104))(v13, *((_DWORD *)this + 220));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + j + 333), 40);
    Controls::TControl::SetWidth(*((Controls::TControl **)this + j + 333), 37);
    Controls::TControl::SetHeight(*((Controls::TControl **)this + j + 333), 13);
    Controls::TControl::SetTop(*((Controls::TControl **)this + j + 333), 16 * j + 200);
    LOBYTE(v14) = 1;
    Stdctrls::TCustomLabel::SetAlignment(*((_DWORD *)this + j + 333), v14);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + j + 333) + 92))(*((_DWORD *)this + j + 333), 0);
    Sysutils::IntToStr(j);
    System::__linkproc__ LStrCat((int)v40, ":");
    Controls::TControl::SetText(*((Controls::TControl **)this + j + 333), v40[0]);
    Sysutils::IntToStr(j + 1000);
    System::__linkproc__ LStrCat3((int)&v39, "label", (void *)v38[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + j + 333) + 24))(*((_DWORD *)this + j + 333), v39);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + j + 333), 1);
    v15 = (*(int (**)(void))(*((_DWORD *)this + 318) + 44))();
    *((_DWORD *)this + j + 339) = v15;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v15 + 104))(v15, *((_DWORD *)this + 220));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + j + 339), 360);
    Controls::TControl::SetWidth(*((Controls::TControl **)this + j + 339), 37);
    Controls::TControl::SetHeight(*((Controls::TControl **)this + j + 339), 13);
    Controls::TControl::SetTop(*((Controls::TControl **)this + j + 339), 16 * j + 200);
    LOBYTE(v16) = 1;
    Stdctrls::TCustomLabel::SetAlignment(*((_DWORD *)this + j + 339), v16);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + j + 339) + 92))(*((_DWORD *)this + j + 339), 0);
    Sysutils::IntToStr(j);
    System::__linkproc__ LStrCat((int)v38, ":");
    Controls::TControl::SetText(*((Controls::TControl **)this + j + 339), v38[0]);
    Sysutils::IntToStr(j + 1100);
    System::__linkproc__ LStrCat3((int)&v37, "label", v36);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + j + 339) + 24))(*((_DWORD *)this + j + 339), v37);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + j + 339), 1);
  }
  Graphics::TFont::GetName(*(Graphics::TFont **)(*((_DWORD *)this + 190) + 104));
  System::__linkproc__ LStrCmp(v35, "Fixedsys");
  if ( !v17 )
  {
    Graphics::TFont::SetName(*(Graphics::TFont **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 104), (const int)"Arial Cyr");
    Graphics::TFont::SetHeight(*(Graphics::TFont **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 104), -11);
  }
  MenuResetClick(this);
  v18 = (Classes::TCollectionItem *)sub_4386CC(*(Webcomp::TWebComponentList **)(*((_DWORD *)this + 215) + 520), 1);
  unknown_libname_617(v18);
  v19 = (Classes::TCollectionItem *)sub_4386CC(*(Webcomp::TWebComponentList **)(*((_DWORD *)this + 215) + 520), 2);
  unknown_libname_617(v19);
  v20 = *off_482434[0];
  *(_DWORD *)(v20 + 252) = this;
  *(_DWORD *)(v20 + 248) = ShowHint;
  v21 = *off_482434[0];
  *(_DWORD *)(v21 + 308) = this;
  *(_DWORD *)(v21 + 304) = DoShowHint;
  if ( (int)System::ParamCount() > 0 )
  {
    System::ParamStr(1);
    if ( (unsigned __int8)Sysutils::FileExists(v34[2]) )
    {
      System::ParamStr(1);
      if ( (unsigned __int8)LoadAll(this) )
      {
        System::ParamStr(1);
        System::__linkproc__ LStrCatN(v34, 3, v22, " - ", *((_DWORD *)this + 315));
        Controls::TControl::SetText(this, v34[0]);
      }
      else
      {
        System::ParamStr(1);
        System::__linkproc__ LStrCatN(&v33, 4, v23, "\" произошла ошибка. ", "Возможно у него неверный формат. ");
        v24 = (const CHAR *)System::__linkproc__ LStrToPChar(v33);
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_482434[0], v24, "Ошибка", 0x10u);
      }
    }
    else
    {
      System::ParamStr(1);
      System::__linkproc__ LStrCatN(&v32, 3, v25, v31, "\"");
      v26 = (const CHAR *)System::__linkproc__ LStrToPChar(v32);
      Forms::TApplication::MessageBox(*(Forms::TApplication **)off_482434[0], v26, "Ошибка", 0x10u);
    }
    sub_479934(this);
  }
  __writefsdword(0, v29[0]);
  v30 = (int *)&loc_478BCD;
  System::__linkproc__ LStrArrayClr(&v31, 7);
  System::__linkproc__ LStrClr(&v35);
  System::__linkproc__ LStrArrayClr(&v36, 10);
  return System::__linkproc__ LStrArrayClr(v43, 2);
}
```

## `ShowHint` — `TFormPerforator000002` @ `0x478e10`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `StatusBar1`

```c
int __fastcall ShowHint(int this)
{
  Classes::TCollectionItem *v1; // eax

  v1 = (Classes::TCollectionItem *)sub_4386CC(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 0);
  return unknown_libname_617(v1);
}
```

## `DoShowHint` — `TFormPerforator000002` @ `0x478e38`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `HeaderControl2`
- Строки:
  - `^RLD`
  - `1 - Загрузка РА/СЦ |Инф. зап. в РА/СЦ с вх. D по полож. фронту такт. имп. при 1 на ^RLD `
  - `^CCE`
  - `1 - Проверяемое условие всегда истинно|1 на ^CCE приводит к безусловному выполнению микроинструкций`
  - `C0`
  - `1 - Инкремент РСМК|Если С0=0, то во время следующего такта будет вып. та же MK`
  - `^OE`
  - `1 - отключает выходы Y|БА передает адрес с МПА на выходы Y при 0 на входе ^OE`
  - `|`

```c
int __fastcall DoShowHint(int this, int a2, int a3, _DWORD *a4)
{
  int v6; // esi
  char v7; // zf
  unsigned int v9[2]; // [esp-18h] [ebp-1Ch] BYREF
  int *v10; // [esp-10h] [ebp-14h]
  int v11; // [esp+0h] [ebp-4h] BYREF
  int savedregs; // [esp+4h] [ebp+0h] BYREF

  v11 = 0;
  v10 = &savedregs;
  v9[1] = (unsigned int)&loc_478F55;
  v9[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v9);
  v6 = this->HeaderControl2;
  if ( *a4 == v6 )
  {
    System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1280), "^RLD");
    if ( v7 )
    {
      System::__linkproc__ LStrAsg(v6 + 128, "1 - Загрузка РА/СЦ |Инф. зап. в РА/СЦ с вх. D по полож. фронту такт. имп. при 1 на ^RLD ");
    }
    else
    {
      System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1280), "^CCE");
      if ( v7 )
      {
        System::__linkproc__ LStrAsg(v6 + 128, "1 - Проверяемое условие всегда истинно|1 на ^CCE приводит к безусловному выполнению микроинструкций");
      }
      else
      {
        System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1280), "C0");
        if ( v7 )
        {
          System::__linkproc__ LStrAsg(v6 + 128, "1 - Инкремент РСМК|Если С0=0, то во время следующего такта будет вып. та же MK");
        }
        else
        {
          System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1280), "^OE");
          if ( v7 )
            System::__linkproc__ LStrAsg(v6 + 128, "1 - отключает выходы Y|БА передает адрес с МПА на выходы Y при 0 на входе ^OE");
          else
            System::__linkproc__ LStrClr(v6 + 128);
        }
      }
    }
    unknown_libname_85("|", *(_DWORD *)(this->HeaderControl2 + 128));
    System::__linkproc__ LStrCopy(&v11);
    System::__linkproc__ LStrAsg(a2, v11);
  }
  __writefsdword(0, v9[0]);
  v10 = (int *)&loc_478F5C;
  return System::__linkproc__ LStrClr(&v11);
}
```

## `MenuEnterMKClick` — `TFormPerforator000002` @ `0x479adc`

- Привязан: `FormPerforator000002/MainMenu1/N9/MenuEnterMK` (TMenuItem) → `OnClick` — Caption: `&Ввода микрокоманд`; ShortCut: `Alt+1`; Hint: `Режим удобного редактирования микропрограммы`

```c
int __fastcall MenuEnterMKClick(Controls::TControl *this)
{
  Controls::TControl *v2; // eax
  int ClientHeight; // eax
  Classes::TCollectionItem *v4; // eax
  int v5; // esi
  int result; // eax

  v2 = *((Controls::TControl **)this + 220);
  if ( *((_BYTE *)v2 + 87) )
  {
    Controls::TControl::SetVisible(v2, 0);
    ClientHeight = Controls::TControl::GetClientHeight(this);
    sub_46EA3C(*((Controls::TWinControl **)this + 190), ClientHeight - 130);
    Controls::TControl::SetTop(
      *((Controls::TControl **)this + 299),
      *(_DWORD *)(*((_DWORD *)this + 190) + 76) + *(_DWORD *)(*((_DWORD *)this + 190) + 68));
    Controls::TControl::SetTop(
      *((Controls::TControl **)this + 293),
      *(_DWORD *)(*((_DWORD *)this + 299) + 76) + *(_DWORD *)(*((_DWORD *)this + 299) + 68));
  }
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 205), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 224), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 226), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 243) + 100))(*((_DWORD *)this + 243), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 287) + 100))(*((_DWORD *)this + 287), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 313) + 100))(*((_DWORD *)this + 313), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 312) + 100))(*((_DWORD *)this + 312), 0);
  Menus::TMenuItem::SetChecked(*((Menus::TMenuItem **)this + 202), 1);
  v4 = (Classes::TCollectionItem *)sub_4386CC(*(Webcomp::TWebComponentList **)(*((_DWORD *)this + 215) + 520), 1);
  unknown_libname_617(v4);
  v5 = *((_DWORD *)this + 136);
  result = System::__linkproc__ IsClass(v5, cls_Newmemo_TMKMemo);
  if ( (_BYTE)result )
    return sub_472520(v5);
  return result;
}
```

## `MenuExecMKClick` — `TFormPerforator000002` @ `0x479c04`

- Привязан: `FormPerforator000002/MainMenu1/N9/MenuExecMK` (TMenuItem) → `OnClick` — Caption: `Выполнения &микрокоманд`; ShortCut: `Alt+2`; Hint: `Режим выполнения микрокоманд`
- Компоненты: `Panel1`, `MKMemo1`, `Edit1`, `pHelp`, `MenuExecMKAndStep`, `MenuExecMP`, `MenuReset`, `SBPlay`, `SBStep`, `SBStop`, `SpeedButton1`, `MenuExecMK`, `StatusBar1`

```c
int __fastcall MenuExecMKClick(Controls::TWinControl **this)
{
  int ClientHeight; // eax
  int v3; // eax
  int v4; // edx
  int v5; // edx
  int v6; // edx
  int v7; // edx
  int v8; // esi
  Classes::TCollectionItem *v9; // eax

  if ( !*((_BYTE *)*this->Panel1 + 87) )
  {
    ClientHeight = Controls::TControl::GetClientHeight((Controls::TControl *)this);
    v3 = sub_46E204(20, ClientHeight - 412);
    sub_46EA3C(*this->MKMemo1, v3);
    Controls::TControl::SetTop(*this->Edit1, *((_DWORD *)*this->MKMemo1 + 19) + *((_DWORD *)*this->MKMemo1 + 17));
    Controls::TControl::SetTop(*this->pHelp, *((_DWORD *)*this->Edit1 + 19) + *((_DWORD *)*this->Edit1 + 17));
    Controls::TControl::SetTop(*this->Panel1, *((_DWORD *)*this->pHelp + 19) + *((_DWORD *)*this->pHelp + 17));
    Controls::TControl::SetVisible(*this->Panel1, 1);
  }
  Menus::TMenuItem::SetEnabled(*this->MenuExecMKAndStep, 1);
  Menus::TMenuItem::SetEnabled(*this->MenuExecMP, 1);
  Menus::TMenuItem::SetEnabled(*this->MenuReset, 1);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*this->SBPlay + 100))(*this->SBPlay, v4);
  LOBYTE(v5) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*this->SBStep + 100))(*this->SBStep, v5);
  LOBYTE(v6) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*this->SBStop + 100))(*this->SBStop, v6);
  LOBYTE(v7) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*this->SpeedButton1 + 100))(*this->SpeedButton1, v7);
  v8 = (int)*(this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v8, cls_Newmemo_TMKMemo) )
    sub_472520(v8);
  Menus::TMenuItem::SetChecked(*this->MenuExecMK, 1);
  v9 = (Classes::TCollectionItem *)sub_4386CC(*((Webcomp::TWebComponentList **)*this->StatusBar1 + 130), 1);
  unknown_libname_617(v9);
  return sub_479934(this);
}
```

## `MenuExitClick` — `TFormPerforator000002` @ `0x479d60`

- Привязан: `FormPerforator000002/MainMenu1/N1/MenuExit` (TMenuItem) → `OnClick` — Caption: `Вы&xод`; Hint: `Выход из программы-имитатора`

```c
// attributes: thunk
int __fastcall MenuExitClick(Forms::TCustomForm *this)
{
  return Forms::TCustomForm::Close(this);
}
```

## `LoadAll` — `TFormPerforator000002` @ `0x479d68`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `MKMemo1`

```c
int __fastcall LoadAll(int this, int a2)
{
  bool v3; // al
  int v4; // eax
  int v5; // ebx
  unsigned int v7[2]; // [esp-Ch] [ebp-1ECh] BYREF
  int *v8; // [esp-4h] [ebp-1E4h]
  int v9; // [esp+8h] [ebp-1D8h] BYREF
  _BYTE v10[460]; // [esp+Ch] [ebp-1D4h] BYREF
  int v11; // [esp+1D8h] [ebp-8h] BYREF
  int v12; // [esp+1DCh] [ebp-4h]
  int savedregs; // [esp+1E0h] [ebp+0h] BYREF

  v9 = 0;
  v11 = 0;
  v12 = a2;
  System::__linkproc__ LStrAddRef(a2);
  v8 = &savedregs;
  v7[1] = (unsigned int)&loc_479E69;
  v7[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v7);
  System::__linkproc__ Assign(v10, v12);
  System::__linkproc__ ResetText(v10);
  v3 = (unsigned __int8)sub_46E8F4(v10, &v11) && (unsigned __int8)sub_46F1D4(this->MKMemo1);
  if ( v3 && (v4 = sub_4727B0(this->MKMemo1, v10), (_BYTE)v4) )
    LOBYTE(v4) = 1;
  else
    v4 = 0;
  v5 = v4;
  System::__linkproc__ Close(v10);
  sub_472664(this->MKMemo1, *(_DWORD *)(this + 1380), &v9);
  sub_47D550(this, v9);
  __writefsdword(0, v7[0]);
  v8 = (int *)&loc_479E70;
  System::__linkproc__ LStrClr(&v9);
  System::__linkproc__ LStrArrayClr(&v11, 2);
  return v5;
}
```

## `MenuOpenClick` — `TFormPerforator000002` @ `0x479e78`

- Привязан: `FormPerforator000002/MainMenu1/N1/MenuOpen` (TMenuItem) → `OnClick` — Caption: `&Открыть...`; ShortCut: `Ctrl+O`; Hint: `Чтение микропрограммы из файла в окно редактирования`
- Компоненты: `MKMemo1`, `Edit1`, `OpenDialog1`
- Строки:
  - `В микропрограмму были внесены изменения. Сохранить?`
  - `Изменения в микропрограмме`
  - ` - `
  - `" произошла ошибка. `
  - `Возможно у него неверный формат.`
  - `Ошибка`
  - `"`

```c
int __usercall MenuOpenClick@<eax>(Stdctrls::TCustomEdit **this@<eax>, int a2@<ebx>, int a3@<esi>)
{
  int v4; // eax
  int v5; // ecx
  int v6; // ecx
  const CHAR *v7; // eax
  int v8; // ecx
  const CHAR *v9; // eax
  unsigned int v11[2]; // [esp-14h] [ebp-34h] BYREF
  int *v12; // [esp-Ch] [ebp-2Ch]
  int v13; // [esp-8h] [ebp-28h]
  int v14; // [esp-4h] [ebp-24h]
  int v15; // [esp+0h] [ebp-20h] BYREF
  int v16; // [esp+4h] [ebp-1Ch] BYREF
  int v17; // [esp+8h] [ebp-18h] BYREF
  int v18; // [esp+Ch] [ebp-14h] BYREF
  int v19; // [esp+10h] [ebp-10h] BYREF
  _DWORD v20[3]; // [esp+14h] [ebp-Ch] BYREF
  int savedregs; // [esp+20h] [ebp+0h] BYREF

  v20[0] = 0;
  v19 = 0;
  v18 = 0;
  v17 = 0;
  v16 = 0;
  v15 = 0;
  v14 = a2;
  v13 = a3;
  v12 = &savedregs;
  v11[1] = (unsigned int)&loc_47A06B;
  v11[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v11);
  if ( (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->MKMemo1)
    || (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->Edit1) )
  {
    v4 = Forms::TApplication::MessageBox(*(Forms::TApplication **)off_482434[0], "В микропрограмму были внесены изменения. Сохранить?", "Изменения в микропрограмме", 0x23u) - 2;
    if ( !v4 )
      goto LABEL_13;
    if ( v4 == 4 )
      MenuSaveClick((Controls::TControl *)this);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->OpenDialog1 + 60))(*this->OpenDialog1) )
  {
    Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
    if ( (unsigned __int8)Sysutils::FileExists(v20[2]) )
    {
      Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
      if ( (unsigned __int8)LoadAll((int)this, v20[1]) )
      {
        Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
        System::__linkproc__ LStrAsg(this + 315, v20[0]);
        System::__linkproc__ LStrCatN(&v19, 3, v5, " - ", *(this + 315));
        Controls::TControl::SetText((Controls::TControl *)this, v19);
        MenuResetClick((Controls::TWinControl *)this);
      }
      else
      {
        Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
        System::__linkproc__ LStrCatN(&v18, 4, v6, "\" произошла ошибка. ", "Возможно у него неверный формат.");
        v7 = (const CHAR *)System::__linkproc__ LStrToPChar(v18);
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_482434[0], v7, "Ошибка", 0x10u);
      }
    }
    else
    {
      Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
      System::__linkproc__ LStrCatN(&v16, 3, v8, v15, "\"");
      v9 = (const CHAR *)System::__linkproc__ LStrToPChar(v16);
      Forms::TApplication::MessageBox(*(Forms::TApplication **)off_482434[0], v9, "Ошибка", 0x10u);
    }
  }
  (*(void (__fastcall **)(_DWORD))(*(_DWORD *)*this->MKMemo1 + 196))(*this->MKMemo1);
  sub_479934(this);
LABEL_13:
  __writefsdword(0, v11[0]);
  v12 = (int *)&loc_47A072;
  System::__linkproc__ LStrClr(&v15);
  System::__linkproc__ LStrClr(&v16);
  System::__linkproc__ LStrClr(&v17);
  System::__linkproc__ LStrArrayClr(&v18, 2);
  return System::__linkproc__ LStrArrayClr(v20, 3);
}
```

## `SaveAll` — `TFormPerforator000002` @ `0x47a170`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `MKMemo1`, `Edit1`
- Строки:
  - `МК |  D11-D0 |I3-I0 |A10   U CCE  C0  RLD  OE |Z F3 OVR  C4`

```c
int __fastcall SaveAll(int this, int a2)
{
  int v3; // eax
  int v4; // ebx
  unsigned int v6[2]; // [esp-Ch] [ebp-1E8h] BYREF
  int *v7; // [esp-4h] [ebp-1E0h]
  int v8; // [esp+8h] [ebp-1D4h] BYREF
  _BYTE v9[460]; // [esp+Ch] [ebp-1D0h] BYREF
  int v10; // [esp+1D8h] [ebp-4h] BYREF
  int savedregs; // [esp+1DCh] [ebp+0h] BYREF

  v8 = 0;
  v10 = a2;
  System::__linkproc__ LStrAddRef(a2);
  v7 = &savedregs;
  v6[1] = (unsigned int)&loc_47A26E;
  v6[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v6);
  System::__linkproc__ Assign(v9, v10);
  System::__linkproc__ RewritText(v9);
  if ( (unsigned __int8)sub_46E8CC(v9, "МК |  D11-D0 |I3-I0 |A10   U CCE  C0  RLD  OE |Z F3 OVR  C4")
    && (v3 = sub_46F130(this->MKMemo1), (_BYTE)v3) )
  {
    LOBYTE(v3) = 1;
  }
  else
  {
    v3 = 0;
  }
  v4 = v3;
  Controls::TControl::GetText(this->Edit1);
  sub_4726BC(this->MKMemo1, *(_DWORD *)(this + 1380), v8);
  sub_47270C(this->MKMemo1, v9);
  System::__linkproc__ Close(v9);
  if ( !(_BYTE)v4 )
    System::__linkproc__ Erase(v9);
  __writefsdword(0, v6[0]);
  v7 = (int *)&loc_47A275;
  System::__linkproc__ LStrClr(&v8);
  System::__linkproc__ LStrClr(&v10);
  return v4;
}
```

## `MenuSaveAsClick` — `TFormPerforator000002` @ `0x47a2c4`

- Привязан: `FormPerforator000002/MainMenu1/N1/MenuSaveAs` (TMenuItem) → `OnClick` — Caption: `Сохранить &как...`; Hint: `Записать микропрограмму в файл с новым именем`
- Компоненты: `SaveDialog1`, `Edit1`
- Строки:
  - `" уже существует. Заменить?`
  - `Что делать?`
  - ` - `
  - `При записи файла с микропрограммой произошла ошибка. На диске не хватает места или он не форматирован.`
  - `Ошибка`

```c
int __usercall MenuSaveAsClick@<eax>(Dialogs::TOpenDialog **this@<eax>, int a2@<ebx>, int a3@<esi>)
{
  __int16 v4; // bx
  int v5; // ecx
  const CHAR *v6; // eax
  int v7; // ecx
  unsigned int v9[2]; // [esp-14h] [ebp-2Ch] BYREF
  int *v10; // [esp-Ch] [ebp-24h]
  int v11; // [esp-8h] [ebp-20h]
  int v12; // [esp-4h] [ebp-1Ch]
  int v13; // [esp+0h] [ebp-18h] BYREF
  int v14; // [esp+4h] [ebp-14h] BYREF
  int v15; // [esp+8h] [ebp-10h]
  int v16; // [esp+Ch] [ebp-Ch]
  int v17; // [esp+10h] [ebp-8h] BYREF
  int v18; // [esp+14h] [ebp-4h] BYREF
  int savedregs; // [esp+18h] [ebp+0h] BYREF

  v16 = 0;
  v15 = 0;
  v14 = 0;
  v13 = 0;
  v12 = a2;
  v11 = a3;
  v10 = &savedregs;
  v9[1] = (unsigned int)&loc_47A431;
  v9[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v9);
  v4 = 7;
  while ( v4 != 6
       && v4 != 2
       && (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->SaveDialog1 + 60))(*this->SaveDialog1) )
  {
    Dialogs::TOpenDialog::GetFileName(*this->SaveDialog1);
    if ( (unsigned __int8)Sysutils::FileExists(v18) )
    {
      Dialogs::TOpenDialog::GetFileName(*this->SaveDialog1);
      System::__linkproc__ LStrCatN(&v17, 3, v5, v16, "\" уже существует. Заменить?");
      v6 = (const CHAR *)System::__linkproc__ LStrToPChar(v17);
      v4 = Forms::TApplication::MessageBox(*(Forms::TApplication **)off_482434[0], v6, "Что делать?", 0x23u);
    }
    else
    {
      v4 = 6;
    }
  }
  if ( v4 == 6 )
  {
    Dialogs::TOpenDialog::GetFileName(*this->SaveDialog1);
    if ( (unsigned __int8)SaveAll((int)this, v15) )
    {
      Dialogs::TOpenDialog::GetFileName(*this->SaveDialog1);
      System::__linkproc__ LStrAsg(this + 315, v14);
      System::__linkproc__ LStrCatN(&v13, 3, v7, " - ", *(this + 315));
      Controls::TControl::SetText((Controls::TControl *)this, v13);
      Stdctrls::TCustomEdit::SetModified(*this->Edit1, 0);
    }
    else
    {
      Forms::TApplication::MessageBox(*(Forms::TApplication **)off_482434[0], "При записи файла с микропрограммой произошла ошибка. На диске не хватает места или он не форматирован.", "Ошибка", 0x10u);
    }
  }
  __writefsdword(0, v9[0]);
  v10 = (int *)&loc_47A438;
  System::__linkproc__ LStrClr(&v13);
  System::__linkproc__ LStrArrayClr(&v14, 3);
  System::__linkproc__ LStrClr(&v17);
  return System::__linkproc__ LStrClr(&v18);
}
```

## `MenuSaveClick` — `TFormPerforator000002` @ `0x47a4fc`

- Привязан: `FormPerforator000002/MainMenu1/N1/MenuSave` (TMenuItem) → `OnClick` — Caption: `&Сохранить`; ShortCut: `Ctrl+S`; Hint: `Записать микропрограмму из окна редактирования в файл`
- Строки:
  - `При записи файла с микропрограммой произошла ошибка. На диске не хватает места или он не форматирован.`
  - `Ошибка`

```c
int __fastcall MenuSaveClick(Controls::TControl *this, int a2)
{
  if ( !*((_DWORD *)this + 315) )
    return MenuSaveAsClick((Dialogs::TOpenDialog **)this, (int)this, a2);
  if ( (unsigned __int8)SaveAll((int)this, *((_DWORD *)this + 315)) )
    return Stdctrls::TCustomEdit::SetModified(*((Stdctrls::TCustomEdit **)this + 299), 0);
  return Forms::TApplication::MessageBox(*(Forms::TApplication **)off_482434[0], "При записи файла с микропрограммой произошла ошибка. На диске не хватает места или он не форматирован.", "Ошибка", 0x10u);
}
```

## `MenuAboutClick` — `TFormPerforator000002` @ `0x47a5c4`

- Привязан: `FormPerforator000002/MainMenu1/N15/MenuAbout` (TMenuItem) → `OnClick` — Caption: `О программе...`
- Строки:
  - `Имитатор устройства управления \r\r\nВерсия 1.0   `
  - `О программе`

```c
int __fastcall MenuAboutClick(int this)
{
  const CHAR *v1; // eax
  unsigned int v3[2]; // [esp-10h] [ebp-14h] BYREF
  int *v4; // [esp-8h] [ebp-Ch]
  int v5; // [esp+0h] [ebp-4h] BYREF
  int savedregs; // [esp+4h] [ebp+0h] BYREF

  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_47A620;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  System::__linkproc__ LStrCat3((int)&v5, "Имитатор устройства управления \r\r\nВерсия 1.0   ", *(void **)(this + 1396));
  v1 = (const CHAR *)System::__linkproc__ LStrToPChar(v5);
  Forms::TApplication::MessageBox(*(Forms::TApplication **)off_482434[0], v1, "О программе", 0);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_47A627;
  return System::__linkproc__ LStrClr(&v5);
}
```

## `MenuResetClick` — `TFormPerforator000002` @ `0x47a670`

- Привязан: `FormPerforator000002/MainMenu1/N12/MenuReset` (TMenuItem) → `OnClick` — Caption: `&Сброс`; ShortCut: `Ctrl+R`; Hint: `Выполнить сброс УУ`
- Компоненты: `pBusD1`, `pBusY1`, `pPE1`, `pME1`, `pVE1`, `pFL1`, `pRSMK1`, `pRASC1`, `pBusD2`, `pBusY2`, `pPE2`, `pME2`, `pVE2`, `pFL2`, `pRSMK2`, `pRASC2`, `MKMemo1`, `lMKExec`, `Edit1`
- Строки:
  - `:`
  - `=>0:`
  - `............  ....`
  - `.`

```c
int __fastcall MenuResetClick(Controls::TControl **this)
{
  int i; // esi
  int v3; // esi
  int j; // esi
  unsigned int v6[2]; // [esp-14h] [ebp-1Ch] BYREF
  int *v7; // [esp-Ch] [ebp-14h]
  int v8; // [esp+0h] [ebp-8h] BYREF
  int v9; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v9 = 0;
  v8 = 0;
  v7 = &savedregs;
  v6[1] = (unsigned int)&loc_47AB1C;
  v6[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v6);
  for ( i = 0; i != 6; ++i )
  {
    Sysutils::IntToStr(i);
    System::__linkproc__ LStrCat((int)&v9, ":");
    Controls::TControl::SetText(*(this + i + 333), v9);
  }
  v3 = *((unsigned __int8 *)this + 1276);
  Sysutils::IntToStr(v3);
  System::__linkproc__ LStrCat((int)&v8, ":");
  Controls::TControl::SetText(*(this + v3 + 339), v8);
  Controls::TControl::SetText(*(this + 333), (const int)"=>0:");
  Controls::TControl::SetText(*(this + 339), (const int)"=>0:");
  *((_BYTE *)this + 1276) = 0;
  for ( j = 1; j != 6; ++j )
  {
    Controls::TControl::SetText(*(this + j + 322), (const int)"............  ....");
    Controls::TControl::SetColor(*(this + j + 322), -16777201);
    Controls::TControl::SetText(*(this + j + 327), (const int)"............  ....");
    Controls::TControl::SetColor(*(this + j + 327), -16777201);
  }
  Controls::TControl::SetText(*this->pBusD1, (const int)"............  ....");
  Controls::TControl::SetText(*this->pBusY1, (const int)"............  ....");
  Controls::TControl::SetText(*this->pPE1, (const int)".");
  Controls::TControl::SetText(*this->pME1, (const int)".");
  Controls::TControl::SetText(*this->pVE1, (const int)".");
  Controls::TControl::SetText(*this->pFL1, (const int)".");
  Controls::TControl::SetText(*this->pRSMK1, (const int)"............  ....");
  Controls::TControl::SetText(*this->pRASC1, (const int)"............  ....");
  Controls::TControl::SetText(*this->pBusD2, (const int)"............  ....");
  Controls::TControl::SetText(*this->pBusY2, (const int)"............  ....");
  Controls::TControl::SetText(*this->pPE2, (const int)".");
  Controls::TControl::SetText(*this->pME2, (const int)".");
  Controls::TControl::SetText(*this->pVE2, (const int)".");
  Controls::TControl::SetText(*this->pFL2, (const int)".");
  Controls::TControl::SetText(*this->pRSMK2, (const int)"............  ....");
  Controls::TControl::SetText(*this->pRASC2, (const int)"............  ....");
  Controls::TControl::SetColor(*this->pBusD1, -16777201);
  Controls::TControl::SetColor(*this->pBusY1, -16777201);
  Controls::TControl::SetColor(*this->pPE1, -16777201);
  Controls::TControl::SetColor(*this->pME1, -16777201);
  Controls::TControl::SetColor(*this->pVE1, -16777201);
  Controls::TControl::SetColor(*this->pFL1, -16777201);
  Controls::TControl::SetColor(*this->pRSMK1, -16777201);
  Controls::TControl::SetColor(*this->pRASC1, -16777201);
  Controls::TControl::SetColor(*this->pBusD2, -16777201);
  Controls::TControl::SetColor(*this->pBusY2, -16777201);
  Controls::TControl::SetColor(*this->pPE2, -16777201);
  Controls::TControl::SetColor(*this->pME2, -16777201);
  Controls::TControl::SetColor(*this->pVE2, -16777201);
  Controls::TControl::SetColor(*this->pFL2, -16777201);
  Controls::TControl::SetColor(*this->pRSMK2, -16777201);
  Controls::TControl::SetColor(*this->pRASC2, -16777201);
  unknown_libname_826(*this->pBusD1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pBusY1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pPE1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pME1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pVE1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pFL1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pRSMK1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pRASC1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pBusD2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pBusY2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pPE2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pME2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pVE2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pFL2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pRSMK2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->pRASC2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_826(*this->lMKExec, *((_DWORD *)*this->MKMemo1 + 26));
  sub_4724FC(*this->MKMemo1);
  Controls::TControl::SetText(*this->lMKExec, 0);
  sub_479934(this);
  *((_BYTE *)this + 1268) = 1;
  *((_BYTE *)this + 1269) = 1;
  if ( *(this + 136) == *this->Edit1 )
  {
    sub_472628(*this->MKMemo1);
    CheckEdit1((Controls::TWinControl *)this);
  }
  __writefsdword(0, v6[0]);
  v7 = (int *)&loc_47AB23;
  return System::__linkproc__ LStrArrayClr(&v8, 2);
}
```

## `FormClose` — `TFormPerforator000002` @ `0x47ab70`

- Привязан: `FormPerforator000002` (TFormPerforator000002) → `OnClose` — Caption: `Имитатор устройства управления`
- Компоненты: `MKMemo1`, `Edit1`
- Строки:
  - `В микропрограмму были внесены изменения. Сохранить?`
  - `Изменения в микропрограмме`

```c
int __fastcall FormClose(Stdctrls::TCustomEdit **this, int a2, _BYTE *a3)
{
  int result; // eax
  int v7; // eax

  if ( (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->MKMemo1)
    || (result = Stdctrls::TCustomEdit::GetModified(*this->Edit1), (_BYTE)result) )
  {
    result = Forms::TApplication::MessageBox(*(Forms::TApplication **)off_482434[0], "В микропрограмму были внесены изменения. Сохранить?", "Изменения в микропрограмме", 0x23u)
           - 2;
    if ( result )
    {
      v7 = result - 4;
      if ( v7 )
      {
        result = v7 - 1;
        if ( !result )
          *a3 = 2;
      }
      else
      {
        result = MenuSaveClick((Controls::TControl *)this, a2);
        *a3 = 2;
      }
    }
    else
    {
      *a3 = 0;
    }
  }
  return result;
}
```

## `MenuExecMKAndStepClick` — `TFormPerforator000002` @ `0x47ac28`

- Привязан: `FormPerforator000002/MainMenu1/N12/MenuExecMKAndStep` (TMenuItem) → `OnClick` — Caption: `&Микрокоманду`; ShortCut: `F8`; Hint: `Выполнить микрокоманду с автоматическим переходом к следующей`

```c
// attributes: thunk
int MenuExecMKAndStepClick()
{
  return Model();
}
```

## `Model` — `TFormPerforator000002` @ `0x47b674`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Строки:
  - `Вы запретили выдачу адреса на выходную шину адреса, поэтому невозможна выборка следующй микрокоманды. Разрешите выдачу адреса. Выполнение такта прерывается.`
  - `Ошибка адреса`
  - `  `

```c
int __fastcall Model(int this, int a2)
{
  int v2; // esi
  char v3; // bl
  char v4; // al
  int v5; // edi
  unsigned __int8 v6; // bl
  int v7; // ecx
  int v8; // ecx
  int v9; // ecx
  int v10; // ecx
  int *v11; // eax
  int v12; // edx
  int v13; // esi
  int v14; // ecx
  char v15; // zf
  int v17; // [esp-10h] [ebp-DCh]
  int v18; // [esp-10h] [ebp-DCh]
  int v19; // [esp-10h] [ebp-DCh]
  int v20; // [esp-10h] [ebp-DCh]
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-Ch] [ebp-D8h] BYREF
  void *v22; // [esp-8h] [ebp-D4h]
  int *v23; // [esp-4h] [ebp-D0h]
  _DWORD v24[8]; // [esp+Ch] [ebp-C0h] BYREF
  int v25; // [esp+2Ch] [ebp-A0h] BYREF
  int v26; // [esp+30h] [ebp-9Ch] BYREF
  int v27; // [esp+34h] [ebp-98h] BYREF
  int v28; // [esp+38h] [ebp-94h] BYREF
  int v29; // [esp+3Ch] [ebp-90h] BYREF
  int v30; // [esp+40h] [ebp-8Ch] BYREF
  int v31; // [esp+44h] [ebp-88h] BYREF
  int v32; // [esp+48h] [ebp-84h] BYREF
  int v33; // [esp+4Ch] [ebp-80h] BYREF
  int v34; // [esp+50h] [ebp-7Ch] BYREF
  int v35; // [esp+54h] [ebp-78h] BYREF
  int v36; // [esp+58h] [ebp-74h] BYREF
  int v37; // [esp+5Ch] [ebp-70h] BYREF
  int v38; // [esp+60h] [ebp-6Ch] BYREF
  int v39; // [esp+64h] [ebp-68h] BYREF
  int v40; // [esp+68h] [ebp-64h] BYREF
  int v41; // [esp+6Ch] [ebp-60h] BYREF
  int v42; // [esp+70h] [ebp-5Ch] BYREF
  int v43; // [esp+78h] [ebp-54h] BYREF
  int v44; // [esp+7Ch] [ebp-50h] BYREF
  int v45; // [esp+80h] [ebp-4Ch] BYREF
  int v46; // [esp+84h] [ebp-48h] BYREF
  int v47; // [esp+88h] [ebp-44h] BYREF
  int v48; // [esp+8Ch] [ebp-40h] BYREF
  int v49; // [esp+90h] [ebp-3Ch] BYREF
  int v50; // [esp+94h] [ebp-38h] BYREF
  int v51; // [esp+98h] [ebp-34h] BYREF
  int v52; // [esp+9Ch] [ebp-30h] BYREF
  int v53; // [esp+A0h] [ebp-2Ch] BYREF
  int v54; // [esp+A4h] [ebp-28h] BYREF
  int v55; // [esp+A8h] [ebp-24h] BYREF
  int v56; // [esp+ACh] [ebp-20h] BYREF
  int v57; // [esp+B0h] [ebp-1Ch] BYREF
  bool v58; // [esp+B6h] [ebp-16h]
  char v59; // [esp+B7h] [ebp-15h]
  char v60; // [esp+B8h] [ebp-14h]
  unsigned __int8 v61; // [esp+B9h] [ebp-13h]
  char v62; // [esp+BAh] [ebp-12h]
  char v63; // [esp+BBh] [ebp-11h]
  char v64; // [esp+BCh] [ebp-10h]
  char v65; // [esp+BDh] [ebp-Fh]
  char v66; // [esp+BEh] [ebp-Eh]
  char v67; // [esp+BFh] [ebp-Dh]
  int v68; // [esp+C0h] [ebp-Ch]
  int v69; // [esp+C4h] [ebp-8h]
  int v70; // [esp+C8h] [ebp-4h]
  int savedregs; // [esp+CCh] [ebp+0h] BYREF

  v69 = a2;
  v70 = this;
  v23 = &savedregs;
  v22 = &loc_47C374;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  *(_BYTE *)(this + 1269) = 0;
  Controls::TControl::GetText(*(Controls::TControl **)(v70 + 1120));
  System::__linkproc__ LStrCopy(&v57);
  v2 = sub_46E20C(v57);
  sub_472074(&v55);
  v68 = sub_46E2A4(v55);
  sub_472074(&v54);
  v67 = sub_46E20C(v54);
  sub_472074(&v53);
  v63 = sub_46E20C(v53);
  sub_472074(&v52);
  v62 = sub_46E20C(v52);
  sub_472074(&v51);
  v3 = sub_46E20C(v51);
  sub_472074(&v50);
  v61 = sub_46E20C(v50);
  sub_472074(&v49);
  v60 = sub_46E20C(v49);
  sub_472074(&v48);
  v59 = sub_46E20C(v48);
  sub_472074(&v47);
  v66 = sub_46E20C(v47);
  sub_472074(&v46);
  v65 = sub_46E20C(v46);
  sub_472074(&v45);
  v64 = sub_46E20C(v45);
  sub_472074(&v44);
  v4 = sub_46E20C(v44);
  if ( v3 == 1 )
  {
    v58 = 1;
  }
  else
  {
    if ( v63 )
    {
      switch ( v63 )
      {
        case 1:
          v58 = v65;
          break;
        case 2:
          v58 = v64;
          break;
        case 3:
          v58 = v4;
          break;
      }
    }
    else
    {
      v58 = v66;
    }
    if ( !v62 )
      v58 = !v58;
  }
  if ( v60 )
  {
    Controls::TControl::GetText(*(Controls::TControl **)(v70 + 1060));
    System::__linkproc__ LStrCopy(&v43);
    v5 = sub_46E20C(v43);
  }
  else
  {
    v5 = v68;
  }
  if ( v59 == 1 )
  {
    MenuProgramResetClick(v70, v69);
    Forms::TApplication::MessageBox(*(Forms::TApplication **)off_482434[0], "Вы запретили выдачу адреса на выходную шину адреса, поэтому невозможна выборка следующй микрокоманды. Разрешите выдачу адреса. Выполнение такта прерывается.", "Ошибка адреса", 0x10u);
  }
  else if ( (v67 == 8 && v5 || v67 == 10 && v58 || v67 == 13 && !v58 || v67 == 15 && !v58 && v5)
         && !*(_BYTE *)(v70 + 1276) )
  {
    sub_47B498(&savedregs);
  }
  else
  {
    Controls::TControl::GetText(*(Controls::TControl **)(v70 + 1056));
    System::__linkproc__ LStrCopy(&v42);
    v6 = sub_46E20C(v42);
    switch ( v67 )
    {
      case 0:
        sub_47AC30(v70);
        sub_47B594(&savedregs);
        sub_47AEF0(&savedregs);
        v6 = 0;
        sub_47B378(&savedregs);
        goto LABEL_106;
      case 1:
        if ( v58 )
        {
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
          goto LABEL_50;
        }
        if ( (unsigned __int8)sub_47B644(&savedregs) )
          break;
        goto LABEL_105;
      case 2:
        if ( (unsigned __int8)sub_47B644(&savedregs) )
          break;
        v6 = v68;
        Controls::TControl::SetColor(*(_DWORD *)(v70 + 1136), 65280);
        sub_47B3D8(&savedregs);
        goto LABEL_106;
      case 3:
        if ( v58 )
        {
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
          goto LABEL_60;
        }
        if ( (unsigned __int8)sub_47B644(&savedregs) )
          break;
        goto LABEL_105;
      case 4:
        if ( (unsigned __int8)sub_47B644(&savedregs) )
          break;
        if ( v58 )
        {
          v5 = v68;
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1060), 0xFFFF);
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1136), 65280);
        }
        sub_47AFE4(&savedregs);
        sub_47B378(&savedregs);
        goto LABEL_106;
      case 5:
        if ( v58 )
        {
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
LABEL_50:
          sub_47AFE4(&savedregs);
          v6 = v68;
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1136), 65280);
        }
        else
        {
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
          sub_47AFE4(&savedregs);
          v6 = v5;
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1060), 65280);
        }
        goto LABEL_105;
      case 6:
        if ( v58 )
        {
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
          v6 = v68;
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1136), 65280);
        }
        else if ( (unsigned __int8)sub_47B644(&savedregs) )
        {
          break;
        }
        sub_47B438(&savedregs);
        goto LABEL_106;
      case 7:
        if ( v58 )
        {
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
LABEL_60:
          v6 = v68;
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1136), 65280);
        }
        else
        {
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
          v6 = v5;
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1060), 65280);
        }
        goto LABEL_105;
      case 8:
        if ( v5 )
        {
          sub_47B18C(&savedregs);
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
          v6 = sub_47B18C(&savedregs);
          sub_47B34C(&savedregs);
          --v5;
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1060), 0xFFFF);
          goto LABEL_105;
        }
        if ( (unsigned __int8)sub_47B644(&savedregs) )
          break;
        goto LABEL_104;
      case 9:
        if ( v5 )
        {
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
          v6 = v68;
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1136), 65280);
          --v5;
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1060), 0xFFFF);
        }
        else if ( (unsigned __int8)sub_47B644(&savedregs) )
        {
          break;
        }
        goto LABEL_105;
      case 10:
        if ( v58 )
        {
          sub_47B18C(&savedregs);
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
          v6 = sub_47B210(&savedregs);
        }
        else if ( (unsigned __int8)sub_47B644(&savedregs) )
        {
          break;
        }
        goto LABEL_105;
      case 11:
        if ( v58 )
        {
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
          v6 = v68;
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1136), 65280);
          sub_47B210(&savedregs);
        }
        else if ( (unsigned __int8)sub_47B644(&savedregs) )
        {
          break;
        }
        goto LABEL_105;
      case 12:
        if ( (unsigned __int8)sub_47B644(&savedregs) )
          break;
        v5 = v68;
        Controls::TControl::SetColor(*(_DWORD *)(v70 + 1136), 65280);
        Controls::TControl::SetColor(*(_DWORD *)(v70 + 1060), 0xFFFF);
        sub_47B378(&savedregs);
        goto LABEL_106;
      case 13:
        if ( v58 )
        {
          if ( (unsigned __int8)sub_47B644(&savedregs) )
            break;
          goto LABEL_104;
        }
        sub_47B18C(&savedregs);
        if ( (unsigned __int8)sub_47B644(&savedregs) )
          break;
        v6 = sub_47B18C(&savedregs);
        sub_47B34C(&savedregs);
        goto LABEL_105;
      case 14:
        if ( !(unsigned __int8)sub_47B644(&savedregs) )
          goto LABEL_105;
        break;
      case 15:
        if ( v5 )
        {
          if ( v58 )
          {
            if ( (unsigned __int8)sub_47B644(&savedregs) )
              break;
            sub_47B210(&savedregs);
          }
          else
          {
            sub_47B18C(&savedregs);
            if ( (unsigned __int8)sub_47B644(&savedregs) )
              break;
            v6 = sub_47B18C(&savedregs);
            sub_47B34C(&savedregs);
          }
          --v5;
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1060), 0xFFFF);
        }
        else
        {
          if ( v58 )
          {
            if ( (unsigned __int8)sub_47B644(&savedregs) )
              break;
          }
          else
          {
            if ( (unsigned __int8)sub_47B644(&savedregs) )
              break;
            v6 = v68;
            Controls::TControl::SetColor(*(_DWORD *)(v70 + 1136), 65280);
          }
LABEL_104:
          sub_47B210(&savedregs);
        }
LABEL_105:
        sub_47B378(&savedregs);
LABEL_106:
        if ( v60 )
        {
          sub_46E350(v5, 12, &v36, v23, v22, ExceptionList);
          sub_46E3E0(v5, 4, &v35);
          System::__linkproc__ LStrCatN(&v37, 3, v8, "  ", v35);
          Controls::TControl::SetText(*(Controls::TControl **)(v70 + 1060), v37);
        }
        else
        {
          LOWORD(v5) = v68;
          sub_46E350(v5, 12, &v39, v23, v22, ExceptionList);
          sub_46E3E0(v5, 4, &v38);
          System::__linkproc__ LStrCatN(&v40, 3, v7, "  ", v38);
          Controls::TControl::SetText(*(Controls::TControl **)(v70 + 1060), v40);
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1060), 0xFFFF);
        }
        sub_46E350(v6, 12, &v33, v23, v22, ExceptionList);
        sub_46E3E0(v6, 4, &v32);
        System::__linkproc__ LStrCatN(&v34, 3, v9, "  ", v32);
        Controls::TControl::SetText(*(Controls::TControl **)(v70 + 1120), v34);
        sub_46E350((unsigned __int16)(v61 + v6), 12, &v30, v23, v22, ExceptionList);
        sub_46E3E0((unsigned __int16)(v61 + v6), 4, &v29);
        System::__linkproc__ LStrCatN(&v31, 3, v10, "  ", v29);
        Controls::TControl::SetText(*(Controls::TControl **)(v70 + 1056), v31);
        v11 = *(int **)(*(_DWORD *)(v70 + 760) + 544);
        v12 = v2;
        v13 = *v11;
        (*(void (__fastcall **)(int *, int, int *))(*v11 + 12))(v11, v12, &v28);
        Controls::TControl::SetText(*(Controls::TControl **)(v70 + 988), v28);
        LOWORD(v13) = v68;
        sub_46E350(v13, 12, &v26, v23, v22, ExceptionList);
        sub_46E3E0(v13, 4, &v25);
        System::__linkproc__ LStrCatN(&v27, 3, v14, "  ", v25);
        Controls::TControl::SetText(*(Controls::TControl **)(v70 + 1136), v27);
        Controls::TControl::GetText(*(Controls::TControl **)(v70 + 1068));
        v17 = v24[7];
        Controls::TControl::GetText(*(Controls::TControl **)(v70 + 1004));
        System::__linkproc__ LStrCmp(v17, v24[6]);
        if ( v15 )
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1068), -16777201);
        else
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1068), 0xFFFF);
        Controls::TControl::GetText(*(Controls::TControl **)(v70 + 1072));
        v18 = v24[5];
        Controls::TControl::GetText(*(Controls::TControl **)(v70 + 1008));
        System::__linkproc__ LStrCmp(v18, v24[4]);
        if ( v15 )
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1072), -16777201);
        else
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1072), 0xFFFF);
        Controls::TControl::GetText(*(Controls::TControl **)(v70 + 1076));
        v19 = v24[3];
        Controls::TControl::GetText(*(Controls::TControl **)(v70 + 1012));
        System::__linkproc__ LStrCmp(v19, v24[2]);
        if ( v15 )
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1076), -16777201);
        else
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1076), 0xFFFF);
        Controls::TControl::GetText(*(Controls::TControl **)(v70 + 1080));
        v20 = v24[1];
        Controls::TControl::GetText(*(Controls::TControl **)(v70 + 1016));
        System::__linkproc__ LStrCmp(v20, v24[0]);
        if ( v15 )
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1080), -16777201);
        else
          Controls::TControl::SetColor(*(_DWORD *)(v70 + 1080), 0xFFFF);
        sub_472138(*(Controls::TWinControl **)(v70 + 760));
        sub_472484(*(Controls::TWinControl **)(v70 + 760));
        *(_BYTE *)(v70 + 1269) = 1;
        break;
      default:
        goto LABEL_106;
    }
  }
  __writefsdword(0, (unsigned int)ExceptionList);
  v23 = (int *)&loc_47C37B;
  System::__linkproc__ LStrArrayClr(v24, 8);
  System::__linkproc__ LStrArrayClr(&v25, 16);
  System::__linkproc__ LStrArrayClr(&v41, 4);
  System::__linkproc__ LStrArrayClr(&v44, 12);
  return System::__linkproc__ LStrArrayClr(&v56, 2);
}
```

## `MenuCutClick` — `TFormPerforator000002` @ `0x47c440`

- Привязан: `FormPerforator000002/MainMenu1/N6/MenuCut` (TMenuItem) → `OnClick` — Caption: `&Вырезать`; ShortCut: `Ctrl+X`; Hint: `Вырезать выделенную часть микропрограммы в буфер`

```c
int __fastcall MenuCutClick(Controls::TWinControl *this)
{
  Controls::TControl *v2; // esi
  Stdctrls::TCustomEdit *v3; // esi
  unsigned int v5[2]; // [esp-14h] [ebp-18h] BYREF
  int *v6; // [esp-Ch] [ebp-10h]
  int v7; // [esp+0h] [ebp-4h] BYREF
  int savedregs; // [esp+4h] [ebp+0h] BYREF

  v7 = 0;
  v6 = &savedregs;
  v5[1] = (unsigned int)&loc_47C4CE;
  v5[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v5);
  v2 = *((Controls::TControl **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_4711DC(v2);
    sub_472664(*((_DWORD *)this + 190), *((_DWORD *)this + 345), &v7);
    sub_47D550((int)this, v7);
  }
  v3 = *((Stdctrls::TCustomEdit **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v3, cls_StdCtrls_TEdit) )
  {
    Stdctrls::TCustomEdit::CutToClipboard(v3);
    CheckEdit1(this);
  }
  __writefsdword(0, v5[0]);
  v6 = (int *)&loc_47C4D5;
  return System::__linkproc__ LStrClr(&v7);
}
```

## `MenuCopyClick` — `TFormPerforator000002` @ `0x47c4dc`

- Привязан: `FormPerforator000002/MainMenu1/N6/MenuCopy` (TMenuItem) → `OnClick` — Caption: `&Копировать`; ShortCut: `Ctrl+C`; Hint: `Копировать выделенную часть микропрограммы  в буфер`

```c
int __fastcall MenuCopyClick(Controls::TWinControl *this)
{
  int v2; // esi
  Stdctrls::TCustomEdit *v3; // esi
  int result; // eax

  v2 = *((_DWORD *)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
    sub_470F78(v2);
  v3 = *((Stdctrls::TCustomEdit **)this + 136);
  result = System::__linkproc__ IsClass(v3, cls_StdCtrls_TEdit);
  if ( (_BYTE)result )
  {
    Stdctrls::TCustomEdit::CopyToClipboard(v3);
    return CheckEdit1(this);
  }
  return result;
}
```

## `MenuPasteClick` — `TFormPerforator000002` @ `0x47c528`

- Привязан: `FormPerforator000002/MainMenu1/N6/MenuPaste` (TMenuItem) → `OnClick` — Caption: `Вст&авить`; ShortCut: `Ctrl+V`; Hint: `Вставить фрагмент микропрограммы из буфера`

```c
int __fastcall MenuPasteClick(Controls::TWinControl *this)
{
  Controls::TControl *v2; // esi
  int v3; // eax
  Stdctrls::TCustomEdit *v4; // esi
  unsigned int v6[2]; // [esp-14h] [ebp-18h] BYREF
  int *v7; // [esp-Ch] [ebp-10h]
  int v8; // [esp+0h] [ebp-4h] BYREF
  int savedregs; // [esp+4h] [ebp+0h] BYREF

  v8 = 0;
  v7 = &savedregs;
  v6[1] = (unsigned int)&loc_47C5C5;
  v6[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v6);
  v2 = *((Controls::TControl **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_4711F0(v2);
    v3 = sub_47212C(*((_DWORD *)this + 190));
    *((_DWORD *)this + 345) = v3;
    sub_472664(*((_DWORD *)this + 190), v3, &v8);
    sub_47D550((int)this, v8);
  }
  v4 = *((Stdctrls::TCustomEdit **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v4, cls_StdCtrls_TEdit) )
  {
    Stdctrls::TCustomEdit::PasteFromClipboard(v4);
    CheckEdit1(this);
  }
  __writefsdword(0, v6[0]);
  v7 = (int *)&loc_47C5CC;
  return System::__linkproc__ LStrClr(&v8);
}
```

## `MenuClearClick` — `TFormPerforator000002` @ `0x47c5d4`

- Привязан: `FormPerforator000002/MainMenu1/N6/MenuClear` (TMenuItem) → `OnClick` — Caption: `&Очистить`; ShortCut: `Delete`; Hint: `Обнулить выделенную часть микропрограммы`

```c
int __fastcall MenuClearClick(Controls::TWinControl *this)
{
  Controls::TControl *v2; // esi
  unsigned int v4[2]; // [esp-14h] [ebp-18h] BYREF
  int *v5; // [esp-Ch] [ebp-10h]
  int v6; // [esp+0h] [ebp-4h] BYREF
  int savedregs; // [esp+4h] [ebp+0h] BYREF

  v6 = 0;
  v5 = &savedregs;
  v4[1] = (unsigned int)&loc_47C689;
  v4[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v4);
  v2 = *((Controls::TControl **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_470AF4(v2);
    sub_472664(*((_DWORD *)this + 190), *((_DWORD *)this + 345), &v6);
    sub_47D550((int)this, v6);
  }
  if ( (unsigned __int8)System::__linkproc__ IsClass(*((_DWORD *)this + 136), cls_StdCtrls_TEdit) )
  {
    if ( !(*(int (__fastcall **)(_DWORD))(**((_DWORD **)this + 299) + 204))(*((_DWORD *)this + 299)) )
      (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + 299) + 216))(*((_DWORD *)this + 299), 1);
    Stdctrls::TCustomEdit::ClearSelection(*((Stdctrls::TCustomEdit **)this + 136));
    CheckEdit1(this);
  }
  __writefsdword(0, v4[0]);
  v5 = (int *)&loc_47C690;
  return System::__linkproc__ LStrClr(&v6);
}
```

## `MenuDelLineClick` — `TFormPerforator000002` @ `0x47c698`

- Привязан: `FormPerforator000002/MainMenu1/N6/MenuDelLine` (TMenuItem) → `OnClick` — Caption: `&Удалить строку`; ShortCut: `Ctrl+Y`; Hint: `Удалить текущую микрокоманду`

```c
int __fastcall MenuDelLineClick(_DWORD *this)
{
  Controls::TControl *v2; // esi
  unsigned int v4[2]; // [esp-14h] [ebp-18h] BYREF
  int *v5; // [esp-Ch] [ebp-10h]
  int v6; // [esp+0h] [ebp-4h] BYREF
  int savedregs; // [esp+4h] [ebp+0h] BYREF

  v6 = 0;
  v5 = &savedregs;
  v4[1] = (unsigned int)&loc_47C701;
  v4[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v4);
  v2 = (Controls::TControl *)this[136];
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_4714D8(v2);
    sub_472664(this[190], this[345], &v6);
    sub_47D550((int)this, v6);
  }
  __writefsdword(0, v4[0]);
  v5 = (int *)&loc_47C708;
  return System::__linkproc__ LStrClr(&v6);
}
```

## `MenuInsLineClick` — `TFormPerforator000002` @ `0x47c710`

- Привязан: `FormPerforator000002/MainMenu1/N6/MenuInsLine` (TMenuItem) → `OnClick` — Caption: `Вставить &пустую строку`; ShortCut: `Ctrl+Enter`; Hint: `Вставить пустую микрокоманду на место текущей`

```c
int __fastcall MenuInsLineClick(_DWORD *this)
{
  Controls::TControl *v2; // esi
  unsigned int v4[2]; // [esp-14h] [ebp-18h] BYREF
  int *v5; // [esp-Ch] [ebp-10h]
  int v6; // [esp+0h] [ebp-4h] BYREF
  int savedregs; // [esp+4h] [ebp+0h] BYREF

  v6 = 0;
  v5 = &savedregs;
  v4[1] = (unsigned int)&loc_47C779;
  v4[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v4);
  v2 = (Controls::TControl *)this[136];
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_471748(v2);
    sub_472664(this[190], this[345], &v6);
    sub_47D550((int)this, v6);
  }
  __writefsdword(0, v4[0]);
  v5 = (int *)&loc_47C780;
  return System::__linkproc__ LStrClr(&v6);
}
```

## `MenuSetBreakpointClick` — `TFormPerforator000002` @ `0x47c788`

- Привязан: `FormPerforator000002/MainMenu1/N12/MenuSetBreakpoint` (TMenuItem) → `OnClick` — Caption: `&Точка останова`; ShortCut: `Ctrl+F8`; Hint: `Задать точку останова`
- Компоненты: `MKMemo1`

```c
int __fastcall MenuSetBreakpointClick(int this)
{
  return sub_47230C(this->MKMemo1);
}
```

## `MenuExecMPClick` — `TFormPerforator000002` @ `0x47c794`

- Привязан: `FormPerforator000002/MainMenu1/N12/MenuExecMP` (TMenuItem) → `OnClick` — Caption: `Микро&программу`; ShortCut: `Ctrl+F9`; Hint: `Выполнить микропрограмму`
- Компоненты: `MKMemo1`, `MenuOpen`, `MenuSave`, `MenuReport`, `MenuSaveAs`, `MenuExecMKAndStep`, `MenuExecMP`, `MenuSetBreakpoint`, `MenuReset`, `N6`, `N9`, `N15`, `MenuProgramReset`, `SBPause`, `SBOpen`, `SBCopy`, `SBSave`, `SBPaste`, `SBCut`, `SBClear`, `SBPlay`, `SBStep`, `SBStop`, `SpeedButton1`, `SBBreakPoint`, `StatusBar1`, `PopupCut`, `PopupCopy`, `PopupPaste`, `PopupClear`, `Timer1`

```c
int __fastcall MenuExecMPClick(int this)
{
  int v2; // edx
  Classes::TCollectionItem *v3; // eax
  int v4; // edx

  (*(void (__fastcall **)(_DWORD))(*this->MKMemo1 + 196))(this->MKMemo1);
  Menus::TMenuItem::SetEnabled(this->MenuOpen, 0);
  Menus::TMenuItem::SetEnabled(this->MenuSave, 0);
  Menus::TMenuItem::SetEnabled(this->MenuReport, 0);
  Menus::TMenuItem::SetEnabled(this->MenuSaveAs, 0);
  Menus::TMenuItem::SetEnabled(this->MenuExecMKAndStep, 0);
  Menus::TMenuItem::SetEnabled(this->MenuExecMP, 0);
  Menus::TMenuItem::SetEnabled(this->MenuSetBreakpoint, 0);
  Menus::TMenuItem::SetEnabled(this->MenuReset, 0);
  Menus::TMenuItem::SetEnabled(this->N6, 0);
  Menus::TMenuItem::SetEnabled(this->N9, 0);
  Menus::TMenuItem::SetEnabled(this->N15, 0);
  Menus::TMenuItem::SetEnabled(this->MenuProgramReset, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->SBPause + 100))(this->SBPause, v2);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBOpen + 100))(this->SBOpen, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBCopy + 100))(this->SBCopy, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBSave + 100))(this->SBSave, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBPaste + 100))(this->SBPaste, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBCut + 100))(this->SBCut, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBClear + 100))(this->SBClear, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBPlay + 100))(this->SBPlay, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBStep + 100))(this->SBStep, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBStop + 100))(this->SBStop, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SpeedButton1 + 100))(this->SpeedButton1, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBBreakPoint + 100))(this->SBBreakPoint, 0);
  v3 = (Classes::TCollectionItem *)sub_4386CC(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 1);
  unknown_libname_617(v3);
  Menus::TMenuItem::SetEnabled(this->PopupCut, 0);
  Menus::TMenuItem::SetEnabled(this->PopupCopy, 0);
  Menus::TMenuItem::SetEnabled(this->PopupPaste, 0);
  Menus::TMenuItem::SetEnabled(this->PopupClear, 0);
  *(_BYTE *)(this + 1269) = 1;
  LOBYTE(v4) = 1;
  return unknown_libname_546(this->Timer1, v4);
}
```

## `Timer1Timer` — `TFormPerforator000002` @ `0x47c96c`

- Привязан: `FormPerforator000002/Timer1` (TTimer) → `OnTimer`

```c
unsigned int __fastcall Timer1Timer(unsigned int result, int a2)
{
  unsigned int v3; // ebx
  bool v4; // cf

  v3 = result;
  if ( *(_BYTE *)(result + 1269) )
  {
    MenuExecMKAndStepClick();
    result = sub_472518(*(_DWORD *)(v3 + 760));
    v4 = result < 0xFF;
    if ( result <= 0xFF )
      v4 = _bittest((const signed __int32 *)(*(_DWORD *)(v3 + 760) + 2188), result);
    if ( v4 )
      return MenuProgramResetClick(v3, a2);
  }
  return result;
}
```

## `MenuProgramResetClick` — `TFormPerforator000002` @ `0x47c9b4`

- Привязан: `FormPerforator000002/MainMenu1/N12/MenuProgramReset` (TMenuItem) → `OnClick` — Caption: `&Остановку выполнения`; ShortCut: `Ctrl+F2`; Hint: `Остановить выполнение микропрограммы`
- Компоненты: `Timer1`, `MenuOpen`, `MenuSave`, `MenuReport`, `MenuSaveAs`, `MenuExecMKAndStep`, `MenuExecMP`, `MenuSetBreakpoint`, `MenuReset`, `N6`, `PopupClear`, `N9`, `N15`, `MenuProgramReset`, `SBPause`, `SBOpen`, `SBSave`, `SBClear`, `SBPlay`, `SBStep`, `SBStop`, `SpeedButton1`, `SBBreakPoint`, `StatusBar1`

```c
int __fastcall MenuProgramResetClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx
  int v5; // edx
  int v6; // edx
  int v7; // edx
  int v8; // edx
  int v9; // edx
  int v10; // esi
  Classes::TCollectionItem *v11; // eax

  unknown_libname_546(this->Timer1, 0);
  Menus::TMenuItem::SetEnabled(this->MenuOpen, 1);
  Menus::TMenuItem::SetEnabled(this->MenuSave, 1);
  Menus::TMenuItem::SetEnabled(this->MenuReport, 1);
  Menus::TMenuItem::SetEnabled(this->MenuSaveAs, 1);
  Menus::TMenuItem::SetEnabled(this->MenuExecMKAndStep, 1);
  Menus::TMenuItem::SetEnabled(this->MenuExecMP, 1);
  Menus::TMenuItem::SetEnabled(this->MenuSetBreakpoint, 1);
  Menus::TMenuItem::SetEnabled(this->MenuReset, 1);
  Menus::TMenuItem::SetEnabled(this->N6, 1);
  Menus::TMenuItem::SetEnabled(this->PopupClear, 1);
  Menus::TMenuItem::SetEnabled(this->N9, 1);
  Menus::TMenuItem::SetEnabled(this->N15, 1);
  Menus::TMenuItem::SetEnabled(this->MenuProgramReset, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBPause + 100))(this->SBPause, 0);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->SBOpen + 100))(this->SBOpen, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->SBSave + 100))(this->SBSave, v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->SBClear + 100))(this->SBClear, v4);
  LOBYTE(v5) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->SBPlay + 100))(this->SBPlay, v5);
  LOBYTE(v6) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->SBStep + 100))(this->SBStep, v6);
  LOBYTE(v7) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->SBStop + 100))(this->SBStop, v7);
  LOBYTE(v8) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->SpeedButton1 + 100))(this->SpeedButton1, v8);
  LOBYTE(v9) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->SBBreakPoint + 100))(this->SBBreakPoint, v9);
  v10 = *(_DWORD *)(this + 544);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v10, cls_Newmemo_TMKMemo) )
    sub_472520(v10);
  *(_BYTE *)(this + 1269) = 1;
  v11 = (Classes::TCollectionItem *)sub_4386CC(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 1);
  return unknown_libname_617(v11);
}
```

## `MenuHiSpeedClick` — `TFormPerforator000002` @ `0x47cb4c`

- Привязан: `FormPerforator000002/MainMenu1/N3/MenuHiSpeed` (TMenuItem) → `OnClick` — Caption: `&Высокая`; Hint: `Высокая скорость выполнения`
- Компоненты: `StatusBar1`, `Timer1`

```c
int __fastcall MenuHiSpeedClick(int this, int a2)
{
  Menus::TMenuItem *v3; // eax
  Classes::TCollectionItem *v4; // eax

  v3 = (Menus::TMenuItem *)System::__linkproc__ AsClass(a2, cls_Menus_TMenuItem);
  Menus::TMenuItem::SetChecked(v3, 1);
  v4 = (Classes::TCollectionItem *)sub_4386CC(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 2);
  unknown_libname_617(v4);
  return unknown_libname_547(this->Timer1, 100);
}
```

## `MenuMedSpeedClick` — `TFormPerforator000002` @ `0x47cbb0`

- Привязан: `FormPerforator000002/MainMenu1/N3/MenuMedSpeed` (TMenuItem) → `OnClick` — Caption: `&Средняя`; Hint: `Средняя скорость выполнения`
- Компоненты: `StatusBar1`, `Timer1`

```c
int __fastcall MenuMedSpeedClick(int this, int a2)
{
  Menus::TMenuItem *v3; // eax
  Classes::TCollectionItem *v4; // eax

  v3 = (Menus::TMenuItem *)System::__linkproc__ AsClass(a2, cls_Menus_TMenuItem);
  Menus::TMenuItem::SetChecked(v3, 1);
  v4 = (Classes::TCollectionItem *)sub_4386CC(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 2);
  unknown_libname_617(v4);
  return unknown_libname_547(this->Timer1, 500);
}
```

## `MenuLoSpeedClick` — `TFormPerforator000002` @ `0x47cc14`

- Привязан: `FormPerforator000002/MainMenu1/N3/MenuLoSpeed` (TMenuItem) → `OnClick` — Caption: `&Низкая`; Hint: `Низкая скорость выполнения`
- Компоненты: `StatusBar1`, `Timer1`

```c
int __fastcall MenuLoSpeedClick(int this, int a2)
{
  Menus::TMenuItem *v3; // eax
  Classes::TCollectionItem *v4; // eax

  v3 = (Menus::TMenuItem *)System::__linkproc__ AsClass(a2, cls_Menus_TMenuItem);
  Menus::TMenuItem::SetChecked(v3, 1);
  v4 = (Classes::TCollectionItem *)sub_4386CC(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 2);
  unknown_libname_617(v4);
  return unknown_libname_547(this->Timer1, 1000);
}
```

## `SBOpenClick` — `TFormPerforator000002` @ `0x47cc78`

- Привязан: `FormPerforator000002/SBOpen` (TSpeedButton) → `OnClick` — Hint: `Открыть файл с микропрограммой|Чтение микропрограммы из файла в окно редактирования`

```c
// attributes: thunk
int __usercall SBOpenClick@<eax>(Stdctrls::TCustomEdit **this@<eax>, int a2@<ebx>, int a3@<esi>)
{
  return MenuOpenClick(this, a2, a3);
}
```

## `SBSaveClick` — `TFormPerforator000002` @ `0x47cc80`

- Привязан: `FormPerforator000002/SBSave` (TSpeedButton) → `OnClick` — Hint: `Сохранить микропрограмму|Записать микропрограмму из окна редактирования в файл`

```c
// attributes: thunk
int __fastcall SBSaveClick(Controls::TControl *this, int a2)
{
  return MenuSaveClick(this, a2);
}
```

## `SBCopyClick` — `TFormPerforator000002` @ `0x47cc88`

- Привязан: `FormPerforator000002/SBCopy` (TSpeedButton) → `OnClick` — Hint: `Копировать в буфер|Копировать выделенной части микропрограммы в буфер`

```c
// attributes: thunk
int __fastcall SBCopyClick(Controls::TWinControl *this)
{
  return MenuCopyClick(this);
}
```

## `SBPasteClick` — `TFormPerforator000002` @ `0x47cc90`

- Привязан: `FormPerforator000002/SBPaste` (TSpeedButton) → `OnClick` — Hint: `Вставить из буфера|Вставка части микропрограммы из буфера в текущую позицию`

```c
// attributes: thunk
int __fastcall SBPasteClick(Controls::TWinControl *this)
{
  return MenuPasteClick(this);
}
```

## `SBCutClick` — `TFormPerforator000002` @ `0x47cc98`

- Привязан: `FormPerforator000002/SBCut` (TSpeedButton) → `OnClick` — Hint: `Вырезать в буфер|Вырезать выделенную часть микропрограммы в буфер`

```c
// attributes: thunk
int __fastcall SBCutClick(Controls::TWinControl *this)
{
  return MenuCutClick(this);
}
```

## `SBClearClick` — `TFormPerforator000002` @ `0x47cca0`

- Привязан: `FormPerforator000002/SBClear` (TSpeedButton) → `OnClick` — Hint: `Очистить выделенное|Обнулить выделенную часть микропрограммы`

```c
// attributes: thunk
int __fastcall SBClearClick(Controls::TWinControl *this)
{
  return MenuClearClick(this);
}
```

## `SBPlayClick` — `TFormPerforator000002` @ `0x47cca8`

- Привязан: `FormPerforator000002/SBPlay` (TSpeedButton) → `OnClick` — Hint: `Выполнить микропрограмму`

```c
// attributes: thunk
int __fastcall SBPlayClick(int this)
{
  return MenuExecMPClick(this);
}
```

## `SBStepClick` — `TFormPerforator000002` @ `0x47ccb0`

- Привязан: `FormPerforator000002/SBStep` (TSpeedButton) → `OnClick` — Hint: `Выполнить микрокоманду|Выполнить микрокоманду с автоматическим переходом к следующей`

```c
// attributes: thunk
int SBStepClick()
{
  return MenuExecMKAndStepClick();
}
```

## `SBPauseClick` — `TFormPerforator000002` @ `0x47ccb8`

- Привязан: `FormPerforator000002/SBPause` (TSpeedButton) → `OnClick` — Hint: `Остановить выполнение микропрограммы`

```c
// attributes: thunk
int __fastcall SBPauseClick(int this)
{
  return MenuProgramResetClick(this);
}
```

## `SBBreakPointClick` — `TFormPerforator000002` @ `0x47ccc0`

- Привязан: `FormPerforator000002/SBBreakPoint` (TSpeedButton) → `OnClick` — Hint: `Точка останова|Поставить точку останова в текущей позиции`

```c
// attributes: thunk
int __fastcall SBBreakPointClick(int this)
{
  return MenuSetBreakpointClick(this);
}
```

## `MKMemo1DblClick` — `TFormPerforator000002` @ `0x47ccc8`

- Привязан: `FormPerforator000002/MKMemo1` (TMKMemo) → `OnDblClick` — Hint: `Щелкните здесь два раза|Микропрограмма УУ`

```c
Controls::TControl *__fastcall MKMemo1DblClick(Controls::TControl *result)
{
  if ( !*(_BYTE *)(*((_DWORD *)result + 236) + 64) )
  {
    if ( *(_BYTE *)(*((_DWORD *)result + 220) + 87) )
      return (Controls::TControl *)MenuEnterMKClick(result);
    else
      return (Controls::TControl *)MenuExecMKClick((Controls::TWinControl **)result);
  }
  return result;
}
```

## `SwitchModeClick` — `TFormPerforator000002` @ `0x47ccf0`

- Привязан: `FormPerforator000002/MainMenu1/N9/SwitchMode` (TMenuItem) → `OnClick` — Caption: `&Переключить`; ShortCut: `Ctrl+Tab`

```c
// attributes: thunk
Controls::TControl *__fastcall SwitchModeClick(Controls::TControl *this)
{
  return MKMemo1DblClick(this);
}
```

## `FormResize` — `TFormPerforator000002` @ `0x47ccf8`

- Привязан: `FormPerforator000002` (TFormPerforator000002) → `OnResize` — Caption: `Имитатор устройства управления`
- Компоненты: `Panel1`, `MKMemo1`, `Edit1`, `pHelp`

```c
int __fastcall FormResize(Controls::TWinControl **this)
{
  int ClientHeight; // eax
  int v3; // eax
  int v4; // eax

  if ( *((_BYTE *)*this->Panel1 + 87) )
  {
    ClientHeight = Controls::TControl::GetClientHeight((Controls::TControl *)this);
    v3 = sub_46E204(20, ClientHeight - 412);
    sub_46EA3C(*this->MKMemo1, v3);
  }
  else
  {
    v4 = Controls::TControl::GetClientHeight((Controls::TControl *)this);
    sub_46EA3C(*this->MKMemo1, v4 - 130);
  }
  Controls::TControl::SetTop(*this->Edit1, *((_DWORD *)*this->MKMemo1 + 19) + *((_DWORD *)*this->MKMemo1 + 17));
  Controls::TControl::SetTop(*this->pHelp, *((_DWORD *)*this->Edit1 + 19) + *((_DWORD *)*this->Edit1 + 17));
  return Controls::TControl::SetTop(*this->Panel1, *((_DWORD *)*this->pHelp + 19) + *((_DWORD *)*this->pHelp + 17));
}
```

## `MenuReportClick` — `TFormPerforator000002` @ `0x47cd94`

- Привязан: `FormPerforator000002/MainMenu1/N1/MenuReport` (TMenuItem) → `OnClick` — Caption: `Создать отчет по ЛР...`; Hint: `Создать отчет по лабораторной работе`

```c
int __fastcall MenuReportClick(int this, int a2)
{
  unsigned int v3[5]; // [esp-Ch] [ebp-14h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v3[2] = (unsigned int)&savedregs;
  v3[1] = (unsigned int)&loc_47CDC2;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Action1Execute(this, a2);
  __writefsdword(0, v3[0]);
  return 0;
}
```

## `PopupCutClick` — `TFormPerforator000002` @ `0x47cee4`

- Привязан: `FormPerforator000002/PopupMenu1/PopupCut` (TMenuItem) → `OnClick` — Caption: `&Вырезать`

```c
// attributes: thunk
int __fastcall PopupCutClick(Controls::TWinControl *this)
{
  return MenuCutClick(this);
}
```

## `PopupCopyClick` — `TFormPerforator000002` @ `0x47ceec`

- Привязан: `FormPerforator000002/PopupMenu1/PopupCopy` (TMenuItem) → `OnClick` — Caption: `&Копировать`

```c
// attributes: thunk
int __fastcall PopupCopyClick(Controls::TWinControl *this)
{
  return MenuCopyClick(this);
}
```

## `PopupPasteClick` — `TFormPerforator000002` @ `0x47cef4`

- Привязан: `FormPerforator000002/PopupMenu1/PopupPaste` (TMenuItem) → `OnClick` — Caption: `Вст&авить`

```c
// attributes: thunk
int __fastcall PopupPasteClick(Controls::TWinControl *this)
{
  return MenuPasteClick(this);
}
```

## `PopupClearClick` — `TFormPerforator000002` @ `0x47cefc`

- Привязан: `FormPerforator000002/PopupMenu1/PopupClear` (TMenuItem) → `OnClick` — Caption: `&Очистить`

```c
// attributes: thunk
int __fastcall PopupClearClick(Controls::TWinControl *this)
{
  return MenuClearClick(this);
}
```

## `CheckEdit1` — `TFormPerforator000002` @ `0x47cf04`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `Edit1`

```c
int __fastcall CheckEdit1(int this)
{
  Menus::TMenuItem **v1; // ebx
  int v2; // esi
  HWND Handle; // eax
  LRESULT v4; // eax
  HWND v5; // eax
  Clipbrd::TClipboard *v6; // eax
  HWND v7; // eax
  HWND v8; // eax

  v1 = (Menus::TMenuItem **)this;
  v2 = this->Edit1;
  if ( v2 == *(_DWORD *)(this + 544) )
  {
    if ( (*(int (**)(void))(*(_DWORD *)v2 + 204))() )
    {
      Handle = (HWND)Controls::TWinControl::GetHandle((Controls::TWinControl *)v1);
      v4 = SendMessageA(Handle, 0x3E8u, 0, 0);
    }
    else
    {
      v5 = (HWND)Controls::TWinControl::GetHandle((Controls::TWinControl *)v1);
      v4 = SendMessageA(v5, 0x3E9u, 0, 0);
    }
    v6 = (Clipbrd::TClipboard *)sub_432150(v4);
    if ( (unsigned __int8)Clipbrd::TClipboard::HasFormat(v6, 1u) )
    {
      v7 = (HWND)Controls::TWinControl::GetHandle((Controls::TWinControl *)v1);
      SendMessageA(v7, 0x3EAu, 0, 0);
    }
    else
    {
      v8 = (HWND)Controls::TWinControl::GetHandle((Controls::TWinControl *)v1);
      SendMessageA(v8, 0x3EBu, 0, 0);
    }
    return Menus::TMenuItem::SetEnabled(v1[230], 1);
  }
  return this;
}
```

## `Edit1Enter` — `TFormPerforator000002` @ `0x47cfa8`

- Привязан: `FormPerforator000002/Edit1` (TEdit) → `OnEnter` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1Enter(Controls::TWinControl *this)
{
  int v2; // eax

  v2 = sub_47212C(*((_DWORD *)this + 190));
  *((_DWORD *)this + 321) = v2;
  *((_DWORD *)this + 345) = v2;
  *((_DWORD *)this + 322) = *((_DWORD *)this + 321);
  sub_472628(*((Controls::TWinControl **)this + 190));
  CheckEdit1((int)this);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 232), 0);
  return Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 233), 0);
}
```

## `Edit1KeyUp` — `TFormPerforator000002` @ `0x47d008`

- Привязан: `FormPerforator000002/Edit1` (TEdit) → `OnKeyUp` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1KeyUp(int this, int a2, int a3, int a4)
{
  return CheckEdit1(this);
}
```

## `Edit1MouseDown` — `TFormPerforator000002` @ `0x47d014`

- Привязан: `FormPerforator000002/Edit1` (TEdit) → `OnMouseDown` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1MouseDown(int this, int a2, int a3, int a4, int a5, int a6)
{
  return CheckEdit1(this);
}
```

## `Edit1MouseUp` — `TFormPerforator000002` @ `0x47d020`

- Привязан: `FormPerforator000002/Edit1` (TEdit) → `OnMouseUp` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1MouseUp(int this, int a2, int a3, int a4, int a5, int a6)
{
  return CheckEdit1(this);
}
```

## `Edit1KeyDown` — `TFormPerforator000002` @ `0x47d178`

- Привязан: `FormPerforator000002/Edit1` (TEdit) → `OnKeyDown` — Hint: `Комментарии к микрокоманде`

```c
int __userpurge Edit1KeyDown@<eax>(int this@<eax>, _WORD *a2@<ecx>, int a3@<ebx>, int a4@<esi>, char a5)
{
  int v5; // ebx
  int v6; // esi
  int v7; // ebx
  int v8; // eax
  HWND Handle; // eax
  int v10; // eax
  HWND v11; // eax
  LPARAM v13; // [esp-18h] [ebp-34h]
  LPARAM v14; // [esp-18h] [ebp-34h]
  unsigned int v15[2]; // [esp-14h] [ebp-30h] BYREF
  int *v16; // [esp-Ch] [ebp-28h]
  int v17; // [esp-8h] [ebp-24h]
  int v18; // [esp-4h] [ebp-20h]
  int v19; // [esp+0h] [ebp-1Ch] BYREF
  int v20; // [esp+4h] [ebp-18h]
  int v21; // [esp+8h] [ebp-14h]
  int v22; // [esp+Ch] [ebp-10h]
  int v23; // [esp+10h] [ebp-Ch]
  int v24; // [esp+14h] [ebp-8h]
  int v25; // [esp+18h] [ebp-4h]
  int savedregs; // [esp+1Ch] [ebp+0h] BYREF

  v24 = 0;
  v23 = 0;
  v22 = 0;
  v21 = 0;
  v20 = 0;
  v19 = 0;
  v18 = a3;
  v17 = a4;
  v25 = this;
  v16 = &savedregs;
  v15[1] = (unsigned int)&loc_47D499;
  v15[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v15);
  switch ( *a2 )
  {
    case '!':
      *a2 = 0;
      Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1196));
      sub_4726BC(*(_DWORD *)(v25 + 760), *(_DWORD *)(v25 + 1284), v22);
      if ( (a5 & 4) != 0 )
      {
        *(_DWORD *)(v25 + 1284) = 0;
      }
      else
      {
        v8 = sub_46E204(0, *(_DWORD *)(v25 + 1284) - *(__int16 *)(*(_DWORD *)(v25 + 760) + 2228));
        *(_DWORD *)(v25 + 1284) = v8;
        v13 = -*(__int16 *)(*(_DWORD *)(v25 + 760) + 2228);
        Handle = (HWND)Controls::TWinControl::GetHandle(*(Controls::TWinControl **)(v25 + 760));
        SendMessageA(Handle, 0xB6u, 0, v13);
      }
      goto LABEL_9;
    case '"':
      *a2 = 0;
      Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1196));
      sub_4726BC(*(_DWORD *)(v25 + 760), *(_DWORD *)(v25 + 1284), v21);
      if ( (a5 & 4) != 0 )
      {
        *(_DWORD *)(v25 + 1284) = *(_DWORD *)(*(_DWORD *)(v25 + 760) + 2220) - 1;
      }
      else
      {
        v10 = sub_46E1FC(
                *(_DWORD *)(*(_DWORD *)(v25 + 760) + 2220) - 1,
                *(__int16 *)(*(_DWORD *)(v25 + 760) + 2228) + *(_DWORD *)(v25 + 1284));
        *(_DWORD *)(v25 + 1284) = v10;
        v14 = *(__int16 *)(*(_DWORD *)(v25 + 760) + 2228);
        v11 = (HWND)Controls::TWinControl::GetHandle(*(Controls::TWinControl **)(v25 + 760));
        SendMessageA(v11, 0xB6u, 0, v14);
      }
LABEL_9:
      sub_47D0D0(&savedregs);
      break;
    case '#':
      if ( (a5 & 4) != 0 )
      {
        *a2 = 0;
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1196));
        sub_4726BC(*(_DWORD *)(v25 + 760), *(_DWORD *)(v25 + 1284), v19);
        *(_DWORD *)(v25 + 1284) = *(_DWORD *)(*(_DWORD *)(v25 + 760) + 2220) - 1;
        sub_47D0D0(&savedregs);
      }
      break;
    case '$':
      if ( (a5 & 4) != 0 )
      {
        *a2 = 0;
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1196));
        sub_4726BC(*(_DWORD *)(v25 + 760), *(_DWORD *)(v25 + 1284), v20);
        *(_DWORD *)(v25 + 1284) = 0;
        sub_47D0D0(&savedregs);
      }
      break;
    case '&':
      *a2 = 0;
      v5 = *(_DWORD *)(v25 + 1284);
      if ( v5 > 0 )
      {
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1196));
        sub_4726BC(*(_DWORD *)(v25 + 760), v5, v24);
        --*(_DWORD *)(v25 + 1284);
        sub_47D0D0(&savedregs);
      }
      break;
    case '(':
      *a2 = 0;
      v6 = *(_DWORD *)(v25 + 1284);
      v7 = *(_DWORD *)(v25 + 760);
      if ( v6 < *(_DWORD *)(v7 + 2220) - 1 )
      {
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1196));
        sub_4726BC(v7, v6, v23);
        ++*(_DWORD *)(v25 + 1284);
        sub_47D0D0(&savedregs);
      }
      break;
    default:
      break;
  }
  __writefsdword(0, v15[0]);
  v16 = (int *)&loc_47D4A0;
  return System::__linkproc__ LStrArrayClr(&v19, 6);
}
```

## `Edit1Exit` — `TFormPerforator000002` @ `0x47d4a8`

- Привязан: `FormPerforator000002/Edit1` (TEdit) → `OnExit` — Hint: `Комментарии к микрокоманде`
- Компоненты: `Edit1`, `MKMemo1`, `MenuDelLine`, `MenuInsLine`

```c
int __fastcall Edit1Exit(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_47D544;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->Edit1);
  sub_4726BC(this->MKMemo1, *(_DWORD *)(this + 1284), v6);
  sub_472664(this->MKMemo1, *(_DWORD *)(this + 1288), &v5);
  sub_47D550(this, v5);
  *(_DWORD *)(this + 1380) = *(_DWORD *)(this + 1288);
  Menus::TMenuItem::SetEnabled(this->MenuDelLine, 1);
  Menus::TMenuItem::SetEnabled(this->MenuInsLine, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_47D54B;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `HeaderControl2SectionClick` — `TFormPerforator000002` @ `0x47d5a0`

- Привязан: `FormPerforator000002/HeaderControl2` (THeaderControl) → `OnSectionClick`
- Компоненты: `ListBox1`, `ComboBox1`, `HeaderControl2`, `Panel7`, `L1`, `L11`
- Строки:
  - `  Введите `
  - ` данные:`
  - `                 Микроинструкции`
  - `Код  Мнемонтика         Функция`
  - `0      JZ           Переход по нулевому адресу`
  - `1      CJS         Условный переход к подмикропрограмме`
  - `2      JMAP      Переход по адресу из ПНА`
  - `3      CJP          Условный переход по адресу из РМК`
  - `4      PUSH      Загрузка СТЕКА и условная загрузка РА/СЦ `
  - `5      JSRP       Условный переход из двух подмикропрограмм`
  - `6      CJV          Условный переход по векторному адресу`
  - `7      JRP          Усл. перех.по ад. выбираемому из РА/СЦ или РМК`
  - `8      RFCT       Повторение цикла, если (РА/СЦ) < > 0`
  - `9      RPCT       Повторение адреса из РМК пока (РА/СЦ) < > 0`
  - `A      CRPN      Условный возврат из подмикропрограммы`
  - `B      CJPP       Усл. перех. по ад. из РМК и выталкивание из СТЕКА`
  - `C      LDCT      Загрузка счётчика и продолжение`
  - `D      LOOP      Проверка условия окончания цикла`
  - `E      CONT      Продолжить`
  - `F      TWB        Переход по одному из трёх направлений`
  - `  Микрокод     Признак`
  - `A1 A0   U         ^CC  `
  - `  0   0    0           ^Z`
  - `  0   0    1            Z`
  - `  0   1    0           ^F3`
  - `  0   1    1            F3`
  - `  1   0    0          ^OVR`
  - `  1   0    1           OVR`
  - `  1   1    0           ^C4`
  - `  1   1    1            C4`
  - `0`
  - `1`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall HeaderControl2SectionClick(int this, int a2, int a3)
{
  int v6; // edi
  Comctrls::THeaderSection *v7; // eax
  int v8; // eax
  _DWORD *v9; // eax
  Controls::TControl *v10; // esi
  int ItemHeight; // eax
  int v12; // edi
  int v13; // eax
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-Ch] [ebp-24h] BYREF
  void *v16; // [esp-8h] [ebp-20h]
  int *v17; // [esp-4h] [ebp-1Ch]
  void *v18; // [esp+0h] [ebp-18h]
  int v19; // [esp+Ch] [ebp-Ch]
  int v20; // [esp+10h] [ebp-8h]
  int v21; // [esp+14h] [ebp-4h] BYREF
  int savedregs; // [esp+18h] [ebp+0h] BYREF

  v21 = 0;
  v17 = &savedregs;
  v16 = &loc_47DA80;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  Stdctrls::TCustomListBox::SetColumns(this->ListBox1, 0);
  Controls::TControl::SetVisible(this->ComboBox1, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->ListBox1 + 216))(
    this->ListBox1,
    *this->ListBox1);
  v19 = *(_DWORD *)(this->HeaderControl2 + 12);
  v6 = *(_DWORD *)(a3 + 8);
  v7 = (Comctrls::THeaderSection *)sub_439724(*(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520), v6);
  ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)(*(_DWORD *)(this->HeaderControl2 + 64)
                                                          + Comctrls::THeaderSection::GetLeft(v7));
  v8 = sub_439724(*(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520), v6);
  Controls::TControl::SetLeft(this->Panel7, (int)&ExceptionList[-3] + *(_DWORD *)(v8 + 16) - 6);
  if ( v6 == 1 )
  {
    Controls::TControl::SetVisible(this->Panel7, 1);
    v20 = 1;
    Controls::TControl::SetText(this->L1, (const int)"  Введите ");
    Controls::TControl::SetText(this->L11, (const int)" данные:");
    Controls::TControl::SetVisible(this->ComboBox1, 1);
    (*(void (__fastcall **)(_DWORD))(*this->ComboBox1 + 196))(this->ComboBox1);
    Controls::TControl::SetVisible(this->ListBox1, 0);
    Controls::TControl::SetWidth(this->Panel7, 90);
  }
  else if ( v6 == 2 )
  {
    Controls::TControl::SetVisible(this->Panel7, 1);
    Controls::TControl::SetVisible(this->ListBox1, 1);
    v20 = 2;
    Controls::TControl::SetText(this->L1, (const int)"                 Микроинструкции");
    Controls::TControl::SetText(this->L11, (const int)"Код  Мнемонтика         Функция");
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "0      JZ           Переход по нулевому адресу",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "1      CJS         Условный переход к подмикропрограмме",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "2      JMAP      Переход по адресу из ПНА",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "3      CJP          Условный переход по адресу из РМК",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "4      PUSH      Загрузка СТЕКА и условная загрузка РА/СЦ ",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "5      JSRP       Условный переход из двух подмикропрограмм",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "6      CJV          Условный переход по векторному адресу",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "7      JRP          Усл. перех.по ад. выбираемому из РА/СЦ или РМК",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "8      RFCT       Повторение цикла, если (РА/СЦ) < > 0",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "9      RPCT       Повторение адреса из РМК пока (РА/СЦ) < > 0",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "A      CRPN      Условный возврат из подмикропрограммы",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "B      CJPP       Усл. перех. по ад. из РМК и выталкивание из СТЕКА",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "C      LDCT      Загрузка счётчика и продолжение",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "D      LOOP      Проверка условия окончания цикла",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "E      CONT      Продолжить",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "F      TWB        Переход по одному из трёх направлений",
      a2);
    Controls::TControl::SetWidth(this->Panel7, 355);
  }
  else if ( (unsigned int)(v6 - 3) < 2 )
  {
    Controls::TControl::SetVisible(this->Panel7, 1);
    Controls::TControl::SetVisible(this->ListBox1, 1);
    v20 = 3;
    Controls::TControl::SetText(this->L1, (const int)"  Микрокод     Признак");
    Controls::TControl::SetText(this->L11, (const int)"A1 A0   U         ^CC  ");
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "  0   0    0           ^Z",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "  0   0    1            Z",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "  0   1    0           ^F3",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "  0   1    1            F3",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "  1   0    0          ^OVR",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "  1   0    1           OVR",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "  1   1    0           ^C4",
      a2);
    (*(void (__fastcall **)(_DWORD, _strings *, int))(*this->ListBox1 + 212))(
      this->ListBox1,
      "  1   1    1            C4",
      a2);
    Controls::TControl::SetWidth(this->Panel7, 120);
  }
  else if ( (unsigned int)(v6 - 5) < 8 )
  {
    Controls::TControl::SetVisible(this->Panel7, 0);
    if ( v19 )
    {
      v19 = 0;
      System::__linkproc__ LStrLAsg(&v21, "0");
    }
    else
    {
      v19 = 1;
      System::__linkproc__ LStrLAsg(&v21, "1");
    }
    v20 = v6 - 1;
    sub_4719B4(*(Controls::TControl **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 760));
    *(_DWORD *)(this->HeaderControl2 + 12) = v19;
  }
  v9 = this->ListBox1;
  v9[3] = v20;
  (*(void (__fastcall **)(_DWORD *, _DWORD))(*v9 + 208))(v9, 0);
  v10 = this->ListBox1;
  if ( *((_DWORD *)v10 + 139) )
  {
    ItemHeight = Stdctrls::TCustomListBox::GetItemHeight(this->ListBox1);
    Controls::TControl::SetHeight(v10, 8 * ItemHeight + 5);
  }
  else
  {
    v12 = (*(int (__fastcall **)(_DWORD))(**(_DWORD **)(this->ListBox1 + 536) + 20))(*(_DWORD *)(this->ListBox1 + 536));
    v13 = Stdctrls::TCustomListBox::GetItemHeight(v10);
    Controls::TControl::SetHeight(v10, v13 * v12 + 5);
  }
  Controls::TControl::SetHeight(this->Panel7, *(_DWORD *)(this->ListBox1 + 76) + 30);
  if ( v20 == 1 )
    Controls::TControl::SetHeight(this->Panel7, 60);
  __writefsdword(0, (unsigned int)v16);
  v18 = &loc_47DA87;
  return System::__linkproc__ LStrClr(&v21);
}
```

## `ComboBox1KeyPress` — `TFormPerforator000002` @ `0x47e078`

- Привязан: `FormPerforator000002/Panel7/ComboBox1` (TComboBox) → `OnKeyPress`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall ComboBox1KeyPress(int this, int a2, _BYTE *a3)
{
  int result; // eax

  if ( *a3 == 13 )
    return ComboBox1DblClick(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  return result;
}
```

## `ComboBox1DblClick` — `TFormPerforator000002` @ `0x47e088`

- Привязан: `FormPerforator000002/Panel7/ComboBox1` (TComboBox) → `OnDblClick`
- Компоненты: `ComboBox1`, `Panel7`
- Строки:
  - `00`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall ComboBox1DblClick@<eax>(int this@<eax>, int a2@<ebx>)
{
  unsigned int v4[2]; // [esp-10h] [ebp-1Ch] BYREF
  int *v5; // [esp-8h] [ebp-14h]
  int v6; // [esp-4h] [ebp-10h]
  int v7; // [esp+0h] [ebp-Ch] BYREF
  void *v8; // [esp+4h] [ebp-8h] BYREF
  int v9; // [esp+8h] [ebp-4h] BYREF
  int savedregs; // [esp+Ch] [ebp+0h] BYREF

  v9 = 0;
  v8 = nullptr;
  v7 = 0;
  v6 = a2;
  v5 = &savedregs;
  v4[1] = (unsigned int)&loc_47E11E;
  v4[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v4);
  Controls::TControl::GetText(this->ComboBox1);
  System::__linkproc__ LStrCopy(&v8);
  System::__linkproc__ LStrCat3((int)&v9, "00", v8);
  sub_4719B4(*(Controls::TControl **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 760));
  Controls::TControl::SetVisible(this->Panel7, 0);
  __writefsdword(0, v4[0]);
  v5 = (int *)&loc_47E125;
  System::__linkproc__ LStrArrayClr(&v7, 2);
  return System::__linkproc__ LStrClr(&v9);
}
```

## `ListBox1KeyPress` — `TFormPerforator000002` @ `0x47e138`

- Привязан: `FormPerforator000002/Panel7/ListBox1` (TListBox) → `OnKeyPress`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall ListBox1KeyPress(int this, int a2, _BYTE *a3)
{
  int result; // eax

  if ( *a3 == 13 )
    return ListBox1DblClick(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  return result;
}
```

## `ListBox1DblClick` — `TFormPerforator000002` @ `0x47e148`

- Привязан: `FormPerforator000002/Panel7/ListBox1` (TListBox) → `OnDblClick`
- Компоненты: `ListBox1`, `Panel7`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
// bad sp value at call has been detected, the output may be wrong!
int __usercall ListBox1DblClick@<eax>(int this@<eax>, int a2@<ecx>, int a3@<ebx>, int a4@<edi>, int a5@<esi>)
{
  _DWORD *v6; // eax
  int v7; // esi
  int v8; // edi
  _DWORD v10[4]; // [esp-18h] [ebp-24h] BYREF
  int v11; // [esp-8h] [ebp-14h]
  int v12; // [esp-4h] [ebp-10h]
  int *v13; // [esp+0h] [ebp-Ch] BYREF
  unsigned int v14; // [esp+4h] [ebp-8h] BYREF
  int v15; // [esp+8h] [ebp-4h] BYREF
  void *savedregs; // [esp+Ch] [ebp+0h] BYREF

  v15 = 0;
  v14 = 0;
  v13 = nullptr;
  v12 = a3;
  v11 = a5;
  v10[3] = a4;
  v10[2] = &savedregs;
  v10[1] = &loc_47E208;
  v10[0] = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v10);
  v6 = this->ListBox1;
  v7 = v6[3];
  v8 = (*(int (__fastcall **)(_DWORD *, _DWORD, int, int, int, void **, void *, _DWORD))(*v6 + 204))(
         v6,
         *v6,
         a2,
         v11,
         a4,
         &savedregs,
         &loc_47E208,
         v10[0]);
  if ( v7 == 2 )
  {
    ((void (__fastcall *)(int, int, int *, unsigned int))sub_46E350)(v8, 4, &v15, v14);
  }
  else if ( v7 == 3 )
  {
    v13 = &v15;
    sub_41AE7C(*(Classes::TStrings **)(this->ListBox1 + 536), v8);
    sub_4782A4(v13, &v14);
    System::__linkproc__ LStrCopy(v13);
  }
  sub_4719B4(*(Controls::TControl **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 760));
  Controls::TControl::SetVisible(this->Panel7, 0);
  __writefsdword(0, v14);
  savedregs = &loc_47E20F;
  return System::__linkproc__ LStrArrayClr(&v13, 3);
}
```

## `Panel7DblClick` — `TFormPerforator000002` @ `0x47e218`

- Привязан: `FormPerforator000002/Panel7` (TPanel) → `OnDblClick`
- Компоненты: `ListBox1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall Panel7DblClick@<eax>(int this@<eax>, int a2@<ecx>, int a3@<ebx>, int a4@<edi>, int a5@<esi>)
{
  if ( *(_BYTE *)(this->ListBox1 + 87) == 1 )
    return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a2, a3, a4, a5);
  else
    return ComboBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a3);
}
```

## `L1DblClick` — `TFormPerforator000002` @ `0x47e23c`

- Привязан: `FormPerforator000002/Panel7/L1` (TLabel) → `OnDblClick` — Caption: `  Микрокод                     Вид сдвига`
- Компоненты: `ListBox1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall L1DblClick@<eax>(int this@<eax>, int a2@<ecx>, int a3@<ebx>, int a4@<edi>, int a5@<esi>)
{
  if ( *(_BYTE *)(this->ListBox1 + 87) == 1 )
    return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a2, a3, a4, a5);
  else
    return ComboBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a3);
}
```

## `L11DblClick` — `TFormPerforator000002` @ `0x47e260`

- Привязан: `FormPerforator000002/Panel7/L11` (TLabel) → `OnDblClick` — Caption: `I8 I7 SC1 SC0   `
- Компоненты: `ListBox1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall L11DblClick@<eax>(int this@<eax>, int a2@<ecx>, int a3@<ebx>, int a4@<edi>, int a5@<esi>)
{
  if ( *(_BYTE *)(this->ListBox1 + 87) == 1 )
    return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a2, a3, a4, a5);
  else
    return ComboBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a3);
}
```

## `HeaderControl2MouseMove` — `TFormPerforator000002` @ `0x47e284`

- Привязан: `FormPerforator000002/HeaderControl2` (THeaderControl) → `OnMouseMove`
- Компоненты: `HeaderControl2`

```c
int __fastcall HeaderControl2MouseMove(int this, int a2, int a3, int a4, int a5)
{
  int v6; // eax
  int v7; // edi
  int v8; // esi
  int v9; // eax
  Comctrls::THeaderSection *v10; // eax
  Comctrls::THeaderSection *v11; // eax
  Comctrls::THeaderSection *v12; // eax
  int v13; // eax
  char v14; // zf
  unsigned int v16[2]; // [esp-Ch] [ebp-24h] BYREF
  int *v17; // [esp-4h] [ebp-1Ch]
  _DWORD v18[2]; // [esp+Ch] [ebp-Ch] BYREF
  int v19; // [esp+14h] [ebp-4h] BYREF
  int savedregs; // [esp+18h] [ebp+0h] BYREF

  v19 = 0;
  v17 = &savedregs;
  v16[1] = (unsigned int)&loc_47E3C6;
  v16[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v16);
  System::__linkproc__ LStrLAsg(&v19, *(_DWORD *)(this + 1280));
  v6 = sub_419D4C(*(_DWORD *)(this->HeaderControl2 + 520));
  if ( v6 - 1 >= 0 )
  {
    v7 = v6;
    v8 = 0;
    do
    {
      v9 = sub_419D4C(*(_DWORD *)(this->HeaderControl2 + 520));
      v10 = (Comctrls::THeaderSection *)sub_439724(
                                          *(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520),
                                          v9 - 1);
      if ( Comctrls::THeaderSection::GetLeft(v10) < a4
        || (v11 = (Comctrls::THeaderSection *)sub_439724(
                                                *(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520),
                                                v8),
            Comctrls::THeaderSection::GetLeft(v11) < a4)
        && (v12 = (Comctrls::THeaderSection *)sub_439724(
                                                *(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520),
                                                v8 + 1),
            Comctrls::THeaderSection::GetLeft(v12) > a4) )
      {
        v13 = sub_439724(*(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520), v8);
        System::__linkproc__ LStrAsg(this + 1280, *(_DWORD *)(v13 + 12));
      }
      ++v8;
      --v7;
    }
    while ( v7 );
  }
  v18[0] = a4;
  v18[1] = a5;
  System::__linkproc__ LStrCmp(v19, *(_DWORD *)(this + 1280));
  if ( !v14 )
    Forms::TApplication::ActivateHint(*off_482434[0], v18);
  __writefsdword(0, v16[0]);
  v17 = (int *)&loc_47E3CD;
  return System::__linkproc__ LStrClr(&v19);
}
```

## `Action1Execute` — `TFormPerforator000002` @ `0x47e3d8`

- Привязан: `FormPerforator000002/ActionList1/Action1` (TAction) → `OnExecute` — Caption: `Action1`
- Строки:
  - `Word.Basic`
  - `ФЕДЕРАЛЬНОЕ АГЕНСТВО ПО ОБРАЗОВАНИЮ`
  - `высшего профессионального образования`
  - `ВЯТСКИЙ ГОСУДАРСТВЕННЫЙ УНИВЕРСИТЕТ`
  - `Факультет автоматики и вычислительной техники`
  - `Кафедра Электронные вычислительные машины`
  - `ОТЧЁТ`
  - `по лабораторной работе №2 `
  - `"Устройство управления"`
  - `Дисциплина: `
  - `"Организация ЭВМ и систем"`
  - `Специальность:`
  - ` 230101 (220100) - Вычислительные машины, комплексы, системы и сети`
  - `Выполнил:              студент группы ВМ-3`
  - `_________________________`
  - ` . .                .`
  - `Проверил: Преподаватель кафедры ЭВМ`
  - `______________________`
  - `К.Н. Гагарский`
  - `Киров`
  - `2006`
  - `Вариант № `
  - `Задание: `
  - `Определить остаток от деления числа X на число Y (X и Y - целые числа от 0 до 255)`
  - `Вычислить: Y равный сумме i  при изменении i от 1 до N, где N может принимать значения от 1 до 22`
  - `Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная с младшего (нулевого) разряда, цифра "1". Число X представлено 8-разрядным двоичным кодом`
  - `Выполнить умножение: Z=XY (X и Y - целые числа от 0 до 255) путем Y-кратного суммирования множимого X`
  - `Подсчитать число N комбинаций цифр "01" в 8-разрядном двоичном коде, начиная со старших разрядов`
  - `Выполнить преобразование двоично-десятичного кода (8421) целого числа в диапазоне от 0 до 99 в двоичный код`
  - `Подсчитать число N единиц в 8-разрядном двоичном коде X`
  - `Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону младших разрядов (сдвиг логический)`
  - `Выполнить умножение положительных чисел с фиксированной запятой методом "младшими разрядами вперед". Произведение представлено 16-разрядным, а множители 8-разрядными двоичными числами`
  - `Подсчитать число одинаковых цифр, расположенных в одноименных разрядах xi  и yi 8-разрядных двоичных чисел X и Y`
  - `Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг арифметический)`
  - `Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная со старшего (седьмого) разряда, цифра "0"`
  - `Подсчитать число N комбинаций цифр "11" в 8-разрядном двоичном коде, начиная с младших разрядов`
  - `Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг логический)`
  - `Выполнить умножение положительных чисел с фиксированной запятой методом "старшими разрядами вперед". Произведение представлено 16-разрядным, а множители - 8-разрядными двоичными числами`
  - `.`
  - `ГСА:`
  - `Mикропрограммa:`
  - `МК`
  - `D11-0`
  - `I3-0`
  - `A1A0`
  - `U`
  - `^CCE`
  - `C0`
  - `^RLD`
  - `^OE`
  - `Z`
  - `F3`
  - `OVR`
  - `C4`
  - `Вопросы:`

```c
int __fastcall Action1Execute(int this)
{
  int v1; // eax
  __int16 v2; // bx
  unsigned __int16 v3; // si
  __int16 v4; // bx
  int v5; // esi
  __int16 v6; // bx
  int v7; // esi
  __int16 v8; // bx
  int v9; // esi
  __int16 v10; // bx
  int v11; // esi
  __int16 v12; // bx
  int v13; // esi
  __int16 v14; // bx
  int v15; // esi
  __int16 v16; // bx
  int v17; // esi
  __int16 v18; // bx
  int v19; // esi
  __int16 v20; // bx
  int v21; // esi
  __int16 v22; // bx
  int v23; // esi
  __int16 v24; // bx
  int v25; // esi
  __int16 v26; // bx
  int v27; // esi
  __int16 v28; // bx
  int v29; // esi
  __int16 v30; // si
  int *v31; // ebx
  int *v32; // edi
  int ExceptionList; // [esp-Ch] [ebp-78h] BYREF
  void *v35; // [esp-8h] [ebp-74h]
  int *v36; // [esp-4h] [ebp-70h]
  void *v37; // [esp+0h] [ebp-6Ch]
  int v38; // [esp+Ch] [ebp-60h] BYREF
  int v39; // [esp+10h] [ebp-5Ch] BYREF
  int v40; // [esp+14h] [ebp-58h] BYREF
  int v41; // [esp+18h] [ebp-54h] BYREF
  int v42; // [esp+1Ch] [ebp-50h] BYREF
  int v43; // [esp+20h] [ebp-4Ch] BYREF
  int v44; // [esp+24h] [ebp-48h] BYREF
  int v45; // [esp+28h] [ebp-44h] BYREF
  int v46; // [esp+2Ch] [ebp-40h] BYREF
  int v47; // [esp+30h] [ebp-3Ch] BYREF
  int v48; // [esp+34h] [ebp-38h] BYREF
  int v49; // [esp+38h] [ebp-34h] BYREF
  int v50; // [esp+3Ch] [ebp-30h] BYREF
  _DWORD v51[2]; // [esp+40h] [ebp-2Ch] BYREF
  int v52; // [esp+48h] [ebp-24h] BYREF
  VARIANTARG pvarg; // [esp+4Ch] [ebp-20h] BYREF
  int v54; // [esp+60h] [ebp-Ch]
  _BYTE v55[4]; // [esp+64h] [ebp-8h] BYREF
  int v56; // [esp+68h] [ebp-4h]
  int savedregs; // [esp+6Ch] [ebp+0h] BYREF

  v56 = this;
  v36 = &savedregs;
  v35 = &loc_47FB22;
  ExceptionList = (int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  Forms::TScreen::SetCursor((Forms::TScreen *)*off_4825A4);
  Forms::TCustomForm::Show((Forms::TCustomForm *)*off_4824A8);
  Comctrls::TProgressBar::SetPosition(*(Comctrls::TProgressBar **)(*off_4824A8 + 760), 0);
  Comobj::CreateOleObject((const int)"Word.Basic");
  Variants::__linkproc__ VarFromDisp(&pvarg);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB44, ExceptionList);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB58, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB68, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB70, 14);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "ФЕДЕРАЛЬНОЕ АГЕНСТВО ПО ОБРАЗОВАНИЮ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, nullsub_3);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "высшего профессионального образования");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "ВЯТСКИЙ ГОСУДАРСТВЕННЫЙ УНИВЕРСИТЕТ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Факультет автоматики и вычислительной техники");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Кафедра Электронные вычислительные машины");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "ОТЧЁТ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "по лабораторной работе №2 ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FCF8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "\"Устройство управления\"");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FCF8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Дисциплина: ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FCF8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "\"Организация ЭВМ и систем\"");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FCF8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Специальность:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FCF8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, " 230101 (220100) - Вычислительные машины, комплексы, системы и сети");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FCF8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB68, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB70, 13);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FDC4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Выполнил:              студент группы ВМ-3");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "_________________________");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, " . .                .");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Проверил: Преподаватель кафедры ЭВМ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "______________________");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "К.Н. Гагарский");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB70, 14);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB58, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Киров");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "2006");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, ExceptionList);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FED0, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Вариант № ");
  v1 = (*(int (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(*off_482410 + 760) + 204))(
         *(_DWORD *)(*off_482410 + 760),
         **(_DWORD **)(*off_482410 + 760));
  Sysutils::IntToStr(v1 + 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, v51[1]);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB68, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Задание: ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB68, v35);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  switch ( (*(int (__fastcall **)(_DWORD))(**(_DWORD **)(*off_482410 + 760) + 204))(*(_DWORD *)(*off_482410 + 760)) )
  {
    case 0:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Определить остаток от деления числа X на число Y (X и Y - целые числа от 0 до 255)");
      break;
    case 1:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Вычислить: Y равный сумме i  при изменении i от 1 до N, где N может принимать значения от 1 до 22");
      break;
    case 2:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная с младшего (нулевого) разряда, цифра \"1\". Число X представлено 8-разрядным двоичным кодом");
      break;
    case 3:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Выполнить умножение: Z=XY (X и Y - целые числа от 0 до 255) путем Y-кратного суммирования множимого X");
      break;
    case 4:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Подсчитать число N комбинаций цифр \"01\" в 8-разрядном двоичном коде, начиная со старших разрядов");
      break;
    case 5:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Выполнить преобразование двоично-десятичного кода (8421) целого числа в диапазоне от 0 до 99 в двоичный код");
      break;
    case 6:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Подсчитать число N единиц в 8-разрядном двоичном коде X");
      break;
    case 7:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону младших разрядов (сдвиг логический)");
      break;
    case 8:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Выполнить умножение положительных чисел с фиксированной запятой методом \"младшими разрядами вперед\". Произведение представлено 16-разрядным, а множители 8-разрядными двоичными числами");
      break;
    case 9:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Подсчитать число одинаковых цифр, расположенных в одноименных разрядах xi  и yi 8-разрядных двоичных чисел X и Y");
      break;
    case 10:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг арифметический)");
      break;
    case 11:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная со старшего (седьмого) разряда, цифра \"0\"");
      break;
    case 12:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Подсчитать число N комбинаций цифр \"11\" в 8-разрядном двоичном коде, начиная с младших разрядов");
      break;
    case 13:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг логический)");
      break;
    case 14:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Выполнить умножение положительных чисел с фиксированной запятой методом \"старшими разрядами вперед\". Произведение представлено 16-разрядным, а множители - 8-разрядными двоичными числами");
      break;
    default:
      break;
  }
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, ".");
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB68, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "ГСА:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB68, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB68, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Mикропрограммa:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB68, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  ExceptionList = 13;
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806A0, 2);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806B8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB58, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB70, 9);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "МК");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806E8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "D11-0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "I3-0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "A1A0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "U");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "^CCE");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "C0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "^RLD");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "^OE");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Z");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "F3");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "OVR");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "C4");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  v2 = *(_WORD *)(*(_DWORD *)(v56 + 760) + 2220);
  v3 = 0;
  do
  {
    v54 = v3;
    (*(void (__fastcall **)(_DWORD, _DWORD, _DWORD *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      v3,
      v51);
    if ( unknown_libname_85(".", v51[0]) > 0 )
      break;
    ++v3;
    --v2;
  }
  while ( v2 );
  v4 = v54 + 1;
  v5 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v5,
      &v50);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v5;
    --v4;
  }
  while ( v4 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v6 = v54 + 1;
  v7 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v7,
      &v49);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v7;
    --v6;
  }
  while ( v6 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v8 = v54 + 1;
  v9 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v9,
      &v48);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v9;
    --v8;
  }
  while ( v8 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v10 = v54 + 1;
  v11 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v11,
      &v47);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v11;
    --v10;
  }
  while ( v10 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v12 = v54 + 1;
  v13 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v13,
      &v46);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v13;
    --v12;
  }
  while ( v12 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v14 = v54 + 1;
  v15 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v15,
      &v45);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v15;
    --v14;
  }
  while ( v14 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v16 = v54 + 1;
  v17 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v17,
      &v44);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v17;
    --v16;
  }
  while ( v16 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v18 = v54 + 1;
  v19 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v19,
      &v43);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v19;
    --v18;
  }
  while ( v18 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v20 = v54 + 1;
  v21 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v21,
      &v42);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v21;
    --v20;
  }
  while ( v20 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v22 = v54 + 1;
  v23 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v23,
      &v41);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v23;
    --v22;
  }
  while ( v22 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v24 = v54 + 1;
  v25 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v25,
      &v40);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v25;
    --v24;
  }
  while ( v24 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v26 = v54 + 1;
  v27 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v27,
      &v39);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v27;
    --v26;
  }
  while ( v26 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4806D8, 1);
  v28 = v54 + 1;
  v29 = 0;
  do
  {
    ExceptionList = (int)v55;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v56 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v56 + 760) + 544),
      (unsigned __int16)v29,
      &v38);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v29;
    --v28;
  }
  while ( v28 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807B0, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB70, 14);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB68, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBAC, "Вопросы:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FB68, v35);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
  v30 = 9;
  v31 = &(*off_482420)[10];
  v32 = &(*off_4824DC)[10];
  do
  {
    System::__linkproc__ LStrLAsg(v55, *v31);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    System::__linkproc__ LStrLAsg(v55, *v32);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807A4, v55);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_47FBB8, v35);
    ++v32;
    ++v31;
    --v30;
  }
  while ( v30 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_4824A8 + 760));
  Forms::TCustomForm::Close((Forms::TCustomForm *)*off_4824A8);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4807D0, v35);
  Forms::TScreen::SetCursor((Forms::TScreen *)*off_4825A4);
  __writefsdword(0, (unsigned int)v35);
  v37 = &loc_47FB29;
  System::__linkproc__ LStrArrayClr(&v38, 15);
  System::__linkproc__ IntfClear(&v52);
  sub_40F878(&pvarg);
  return System::__linkproc__ LStrClr(v55);
}
```

## `N17Click` — `TFormPerforator000002` @ `0x4807dc`

- Привязан: `FormPerforator000002/MainMenu1/N15/N17` (TMenuItem) → `OnClick` — Caption: `Вариант задания`

```c
int N17Click()
{
  return Forms::TCustomForm::Show((Forms::TCustomForm *)*off_482410);
}
```

## `SBStopClick` — `TFormPerforator000002` @ `0x4807ec`

- Привязан: `FormPerforator000002/SBStop` (TSpeedButton) → `OnClick` — Hint: `Выполнить микрокоманду без перехода к следующей|Выполнить микрокоманду без автоматического перехода к следующей`

```c
// attributes: thunk
int __fastcall SBStopClick(int this, int a2)
{
  return Model(this, a2);
}
```

## `SpeedButton1Click` — `TFormPerforator000002` @ `0x4807f4`

- Привязан: `FormPerforator000002/SpeedButton1` (TSpeedButton) → `OnClick` — Hint: `Сброс|Сброс`

```c
// attributes: thunk
int __fastcall TFormPerforator000002_SpeedButton1Click(Controls::TControl **this)
{
  return MenuResetClick(this);
}
```

## `N16Click` — `TFormPerforator000002` @ `0x4807fc`

- Привязан: `FormPerforator000002/MainMenu1/N15/N16` (TMenuItem) → `OnClick` — Caption: `Содержание`; ShortCut: `F1`
- Строки:
  - `help.chm`

```c
HINSTANCE N16Click()
{
  HWND Handle; // eax

  Handle = (HWND)Controls::TWinControl::GetHandle(*(Controls::TWinControl **)(*off_482434[0] + 68));
  return ShellExecuteA(Handle, nullptr, "help.chm", nullptr, nullptr, 1);
}
```

## `N10Click` — `TFormPerforator000002` @ `0x48082c`

- Привязан: `FormPerforator000002/MainMenu1/N15/N10` (TMenuItem) → `OnClick` — Caption: `Вопросы`

```c
int N10Click()
{
  return (*(int (__fastcall **)(_DWORD))(*(_DWORD *)*off_482578 + 236))(*off_482578);
}
```
