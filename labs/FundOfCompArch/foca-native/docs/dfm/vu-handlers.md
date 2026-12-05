# `mpr.exe` — полная декомпиляция UI-обработчиков

Декомпиляция всех обработчиков событий формы, восстановленных из DFM и RTTI. Псевдокод — Hex-Rays (IDA Pro 9.3), имена компонентов подставлены из DFM, строковые литералы раскодированы из CP1251.

- Бинарник: `mpr.exe`
- SHA-256: `e80546450000000000000000000000000000000000000000000000000000000000`
- Image base: `0x400000`
- Обработчиков: **88**

## Формы

| Форма | Caption | ClientWidth×ClientHeight | Шрифт | Компонентов |
|---|---|---|---|---|
| `TFormPerforator000000` | Имитатор микропрограммируемого микропроцессора | None×None | MS Sans Serif -11 | 191 |
| `TWaitForm` | Подождите... | 279×65 | MS Sans Serif -11 | 3 |
| `Tprovform` | Проверка | 276×227 | MS Sans Serif -11 | 13 |

## Индекс

| # | Обработчик | Класс | Адрес | Привязан к |
|---|---|---|---|---|
| 1 | `ComboBox1Change` | `Tprovform` | `0x476200` | `ComboBox1.OnChange` |
| 2 | `Button1Click` | `Tprovform` | `0x477058` | `Button1.OnClick` |
| 3 | `Button2Click` | `Tprovform` | `0x477610` | — |
| 4 | `FormCreate` | `Tprovform` | `0x47786c` | `provform.OnCreate` |
| 5 | `SpeedButton1Click` | `Tprovform` | `0x477878` | `SpeedButton1.OnClick` |
| 6 | `FormCreate` | `TFormPerforator000000` | `0x479350` | `FormPerforator000000.OnCreate` |
| 7 | `ShowHint` | `TFormPerforator000000` | `0x47a8f4` | — |
| 8 | `DoShowHint` | `TFormPerforator000000` | `0x47a8f8` | — |
| 9 | `MenuEnterMKClick` | `TFormPerforator000000` | `0x47bed8` | `MenuEnterMK.OnClick` |
| 10 | `MenuExecMKClick` | `TFormPerforator000000` | `0x47c044` | `MenuExecMK.OnClick` |
| 11 | `MenuExitClick` | `TFormPerforator000000` | `0x47c1d8` | `MenuExit.OnClick` |
| 12 | `LoadAll` | `TFormPerforator000000` | `0x47c1e0` | — |
| 13 | `MenuOpenClick` | `TFormPerforator000000` | `0x47c4c0` | `MenuOpen.OnClick` |
| 14 | `SaveAll` | `TFormPerforator000000` | `0x47c7fc` | — |
| 15 | `MenuSaveAsClick` | `TFormPerforator000000` | `0x47cadc` | `MenuSaveAs.OnClick` |
| 16 | `MenuSaveClick` | `TFormPerforator000000` | `0x47cd14` | `MenuSave.OnClick` |
| 17 | `MenuAboutClick` | `TFormPerforator000000` | `0x47cddc` | `MenuAbout.OnClick` |
| 18 | `FillBefore` | `TFormPerforator000000` | `0x47ce98` | — |
| 19 | `FillAfter` | `TFormPerforator000000` | `0x47d0c4` | — |
| 20 | `MenuResetClick` | `TFormPerforator000000` | `0x47d2f0` | `MenuReset.OnClick` |
| 21 | `FormReset` | `TFormPerforator000000` | `0x47d324` | — |
| 22 | `FormClose` | `TFormPerforator000000` | `0x47de44` | `FormPerforator000000.OnClose` |
| 23 | `MenuExecMKAndStepClick` | `TFormPerforator000000` | `0x47df2c` | `MenuExecMKAndStep.OnClick` |
| 24 | `Model` | `TFormPerforator000000` | `0x47eb50` | — |
| 25 | `MenuCutClick` | `TFormPerforator000000` | `0x48139c` | `MenuCut.OnClick` |
| 26 | `MenuCopyClick` | `TFormPerforator000000` | `0x481444` | `MenuCopy.OnClick` |
| 27 | `MenuPasteClick` | `TFormPerforator000000` | `0x481490` | `MenuPaste.OnClick` |
| 28 | `MenuClearClick` | `TFormPerforator000000` | `0x481548` | `MenuClear.OnClick` |
| 29 | `MenuDelLineClick` | `TFormPerforator000000` | `0x481614` | `MenuDelLine.OnClick` |
| 30 | `MenuInsLineClick` | `TFormPerforator000000` | `0x481694` | `MenuInsLine.OnClick` |
| 31 | `MenuSetBreakpointClick` | `TFormPerforator000000` | `0x481714` | `MenuSetBreakpoint.OnClick` |
| 32 | `MenuExecMPClick` | `TFormPerforator000000` | `0x48172c` | `MenuExecMP.OnClick` |
| 33 | `Timer1Timer` | `TFormPerforator000000` | `0x4819d8` | `Timer1.OnTimer` |
| 34 | `MenuProgramResetClick` | `TFormPerforator000000` | `0x481a34` | `MenuProgramReset.OnClick` |
| 35 | `MenuHiSpeedClick` | `TFormPerforator000000` | `0x481b74` | `MenuHiSpeed.OnClick` |
| 36 | `MenuMedSpeedClick` | `TFormPerforator000000` | `0x481ba4` | `MenuMedSpeed.OnClick` |
| 37 | `MenuLoSpeedClick` | `TFormPerforator000000` | `0x481bd4` | `MenuLoSpeed.OnClick` |
| 38 | `SBOpenClick` | `TFormPerforator000000` | `0x481c04` | `SBOpen.OnClick` |
| 39 | `SBSaveClick` | `TFormPerforator000000` | `0x481c0c` | `SBSave.OnClick` |
| 40 | `SBCopyClick` | `TFormPerforator000000` | `0x481c14` | `SBCopy.OnClick` |
| 41 | `SBPasteClick` | `TFormPerforator000000` | `0x481c1c` | `SBPaste.OnClick` |
| 42 | `SBCutClick` | `TFormPerforator000000` | `0x481c24` | `SBCut.OnClick` |
| 43 | `SBClearClick` | `TFormPerforator000000` | `0x481c2c` | `SBClear.OnClick` |
| 44 | `SBPlayClick` | `TFormPerforator000000` | `0x481c34` | `SBPlay.OnClick` |
| 45 | `SBStepClick` | `TFormPerforator000000` | `0x481c3c` | `SBStep.OnClick` |
| 46 | `SBPauseClick` | `TFormPerforator000000` | `0x481c44` | `SBPause.OnClick` |
| 47 | `SBBreakPointClick` | `TFormPerforator000000` | `0x481c4c` | `SBBreakPoint.OnClick` |
| 48 | `MKMemo1DblClick` | `TFormPerforator000000` | `0x481c54` | `MKMemo1.OnDblClick` |
| 49 | `SwitchModeClick` | `TFormPerforator000000` | `0x481c7c` | `SwitchMode.OnClick` |
| 50 | `SBSwitchClick` | `TFormPerforator000000` | `0x481c84` | `SBSwitch.OnClick` |
| 51 | `SwitchCSRegs` | `TFormPerforator000000` | `0x481cd4` | — |
| 52 | `MenuEditRAMClick` | `TFormPerforator000000` | `0x482174` | `MenuEditRAM.OnClick` |
| 53 | `MenuSwitchConveyerClick` | `TFormPerforator000000` | `0x482288` | `MenuSwitchConveyer.OnClick` |
| 54 | `TabSheet1Enter` | `TFormPerforator000000` | `0x4822cc` | — |
| 55 | `MenuSwitchCSClick` | `TFormPerforator000000` | `0x4822f4` | `MenuSwitchCS.OnClick` |
| 56 | `FormResize` | `TFormPerforator000000` | `0x4822fc` | `FormPerforator000000.OnResize` |
| 57 | `MenuReportClick` | `TFormPerforator000000` | `0x482418` | `MenuReport.OnClick` |
| 58 | `PageControl1Change` | `TFormPerforator000000` | `0x482450` | `PageControl1.OnChange` |
| 59 | `PopupCutClick` | `TFormPerforator000000` | `0x4825a8` | `PopupCut.OnClick` |
| 60 | `PopupCopyClick` | `TFormPerforator000000` | `0x4825b0` | `PopupCopy.OnClick` |
| 61 | `PopupPasteClick` | `TFormPerforator000000` | `0x4825b8` | `PopupPaste.OnClick` |
| 62 | `PopupClearClick` | `TFormPerforator000000` | `0x4825c0` | `PopupClear.OnClick` |
| 63 | `Edit1Enter` | `TFormPerforator000000` | `0x48266c` | `Edit1.OnEnter` |
| 64 | `Edit1KeyUp` | `TFormPerforator000000` | `0x4826d0` | `Edit1.OnKeyUp` |
| 65 | `Edit1MouseDown` | `TFormPerforator000000` | `0x4826dc` | `Edit1.OnMouseDown` |
| 66 | `Edit1MouseUp` | `TFormPerforator000000` | `0x4826e8` | `Edit1.OnMouseUp` |
| 67 | `Edit1KeyDown` | `TFormPerforator000000` | `0x482840` | `Edit1.OnKeyDown` |
| 68 | `Edit1Exit` | `TFormPerforator000000` | `0x482b70` | `Edit1.OnExit` |
| 69 | `HeaderControl2SectionClick` | `TFormPerforator000000` | `0x482c6c` | `HeaderControl2.OnSectionClick` |
| 70 | `ComboBox1DblClick` | `TFormPerforator000000` | `0x484344` | `ComboBox1.OnDblClick` |
| 71 | `ComboBox1KeyPress` | `TFormPerforator000000` | `0x4843f4` | `ComboBox1.OnKeyPress` |
| 72 | `L1DblClick` | `TFormPerforator000000` | `0x484404` | `L1.OnDblClick` |
| 73 | `L11DblClick` | `TFormPerforator000000` | `0x484428` | `L11.OnDblClick` |
| 74 | `ListBox1DblClick` | `TFormPerforator000000` | `0x48444c` | `ListBox1.OnDblClick` |
| 75 | `Panel4DblClick` | `TFormPerforator000000` | `0x4848f0` | `Panel4.OnDblClick` |
| 76 | `ListBox1KeyPress` | `TFormPerforator000000` | `0x484914` | `ListBox1.OnKeyPress` |
| 77 | `lRegName1Click` | `TFormPerforator000000` | `0x484924` | — |
| 78 | `lRegED1Click` | `TFormPerforator000000` | `0x484980` | — |
| 79 | `HeaderControl2MouseMove` | `TFormPerforator000000` | `0x4849dc` | `HeaderControl2.OnMouseMove` |
| 80 | `ListBox2DblClick` | `TFormPerforator000000` | `0x484b30` | `ListBox2.OnDblClick` |
| 81 | `ListBox3DblClick` | `TFormPerforator000000` | `0x484b3c` | `ListBox3.OnDblClick` |
| 82 | `ListBox2KeyPress` | `TFormPerforator000000` | `0x484b48` | `ListBox2.OnKeyPress` |
| 83 | `ListBox3KeyPress` | `TFormPerforator000000` | `0x484b58` | `ListBox3.OnKeyPress` |
| 84 | `lRegED1Change` | `TFormPerforator000000` | `0x484b68` | — |
| 85 | `N17Click` | `TFormPerforator000000` | `0x484c04` | `N17.OnClick` |
| 86 | `SpeedButton1Click` | `TFormPerforator000000` | `0x484c14` | `SpeedButton1.OnClick` |
| 87 | `Action1Execute` | `TFormPerforator000000` | `0x484c1c` | `Action1.OnExecute` |
| 88 | `N16Click` | `TFormPerforator000000` | `0x487f0c` | `N16.OnClick` |

## `ComboBox1Change` — `Tprovform` @ `0x476200`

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

## `Button1Click` — `Tprovform` @ `0x477058`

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
  v19 = &loc_4775BE;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    Controls::TControl::GetText(this->Edit1);
    Controls::TControl::GetText(this->Edit2);
    v43 = sub_46EE5C(v42);
    v3 = sub_46EE5C(v41);
  }
  else
  {
    Controls::TControl::GetText(this->Edit1);
    v43 = Sysutils::StrToInt(v38[1]);
    Controls::TControl::GetText(this->Edit2);
    v4 = Sysutils::StrToInt(v38[0]);
    v3 = v4;
    LOWORD(v4) = v43;
    sub_46EFA0(v4, 8, &v42, v20, v19, ExceptionList);
    sub_46EFA0(v3, 8, &v41, v20, v19, ExceptionList);
  }
  switch ( (*(int (__fastcall **)(_DWORD, _DWORD))(*this->ComboBox1 + 204))(
             this->ComboBox1,
             *this->ComboBox1) )
  {
    case 0:
      a2 = v43 % v3;
      sub_46EFA0(v43 % v3, 8, &v40, v21, v20, v19);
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
      sub_46EFA0(a2, 8, &v40, v21, v20, v19);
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
      sub_46EFA0(v3 * v43, 8, &v40, v21, v20, v19);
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
      v11 = sub_46EE5C(v35[0]);
      Sysutils::IntToStr(v11);
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v35[1];
      System::__linkproc__ LStrCopy(v34);
      v12 = sub_46EE5C(v34[0]);
      Sysutils::IntToStr(v12);
      System::__linkproc__ LStrCat3((int)&v39, v34[1], ExceptionList);
      v13 = Sysutils::StrToInt(v39);
      sub_46EFA0(v13, 8, &v40, v21, v20, v19);
      a2 = sub_46EE5C(v40);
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
      a2 = sub_46EE5C(v40);
      break;
    case 8:
    case 14:
      a2 = v3 * v43;
      sub_46EFA0(v3 * v43, 16, &v40, v21, v20, v19);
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
      a2 = sub_46EE5C(v40);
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
      sub_46EFA0(i, 8, &v40, v21, v20, v19);
      a2 = sub_46EE5C(v40);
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
      sub_46EFA0(v9, 8, &v40, v21, v20, v19);
      a2 = sub_46EE5C(v40);
      break;
    case 13:
      System::__linkproc__ LStrLAsg(&v39, "00000000");
      System::__linkproc__ LStrCopy(&v24);
      ExceptionList = v24;
      System::__linkproc__ LStrCopy(&v23);
      System::__linkproc__ LStrCat3((int)&v40, v23, ExceptionList);
      a2 = sub_46EE5C(v40);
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
  v21 = &loc_4775C5;
  System::__linkproc__ LStrArrayClr(&v22, 18);
  System::__linkproc__ LStrArrayClr(v38, 2);
  return System::__linkproc__ LStrArrayClr(&v39, 4);
}
```

## `Button2Click` — `Tprovform` @ `0x477610`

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
  v17[1] = (unsigned int)&loc_477840;
  v17[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v17);
  v16 = &savedregs;
  v15 = &loc_47778F;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 10;
    v1 = (Controls::TControl *)v31[194];
    Controls::TControl::GetText(v1);
    v2 = sub_46EE5C(v29);
    Sysutils::IntToStr(v2);
    Controls::TControl::SetText(v1, v30);
    v3 = (Controls::TControl *)v31[193];
    Controls::TControl::GetText(v3);
    v4 = sub_46EE5C(v27);
    Sysutils::IntToStr(v4);
    Controls::TControl::SetText(v3, v28);
    v5 = (Controls::TControl *)v31[197];
    Controls::TControl::GetText(v5);
    v6 = sub_46EE5C(v25);
    Sysutils::IntToStr(v6);
    Controls::TControl::SetText(v5, v26);
  }
  else
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 2;
    v7 = (Controls::TControl *)v31[194];
    Controls::TControl::GetText(v7);
    v8 = Sysutils::StrToInt(v23);
    sub_46EFA0(v8, 8, &v24, v16, v15, ExceptionList);
    Controls::TControl::SetText(v7, v24);
    v9 = (Controls::TControl *)v31[193];
    Controls::TControl::GetText(v9);
    v10 = Sysutils::StrToInt(v21);
    sub_46EFA0(v10, 8, &v22, v16, v15, ExceptionList);
    Controls::TControl::SetText(v9, v22);
    v11 = (Controls::TControl *)v31[197];
    Controls::TControl::GetText(v11);
    v12 = Sysutils::StrToInt(v19);
    sub_46EFA0(v12, 8, &v20, v16, v15, ExceptionList);
    Controls::TControl::SetText(v11, v20);
  }
  __writefsdword(0, (unsigned int)ExceptionList);
  __writefsdword(0, v17[0]);
  v18 = (int *)&loc_477847;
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

## `FormCreate` — `Tprovform` @ `0x47786c`

- Привязан: `provform` (Tprovform) → `OnCreate` — Caption: `Проверка`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
void FormCreate()
{
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 10;
}
```

## `SpeedButton1Click` — `Tprovform` @ `0x477878`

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
  v18 = &loc_477ADD;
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
  v16 = &loc_477A2C;
  v15 = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&v15);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 10;
    v2 = *(Controls::TControl **)(v33 + 776);
    Controls::TControl::GetText(v2);
    v3 = sub_46EE5C(v31);
    Sysutils::IntToStr(v3);
    Controls::TControl::SetText(v2, v32);
    v4 = *(Controls::TControl **)(v33 + 772);
    Controls::TControl::GetText(v4);
    v5 = sub_46EE5C(v29);
    Sysutils::IntToStr(v5);
    Controls::TControl::SetText(v4, v30);
    v6 = *(Controls::TControl **)(v33 + 788);
    Controls::TControl::GetText(v6);
    v7 = sub_46EE5C(v27);
    Sysutils::IntToStr(v7);
    Controls::TControl::SetText(v6, v28);
  }
  else
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 2;
    v8 = *(Controls::TControl **)(v33 + 776);
    Controls::TControl::GetText(v8);
    v9 = Sysutils::StrToInt(v25);
    sub_46EFA0(v9, 8, &v26, ExceptionList, v16, v15);
    Controls::TControl::SetText(v8, v26);
    v10 = *(Controls::TControl **)(v33 + 772);
    Controls::TControl::GetText(v10);
    v11 = Sysutils::StrToInt(v23);
    sub_46EFA0(v11, 8, &v24, ExceptionList, v16, v15);
    Controls::TControl::SetText(v10, v24);
    v12 = *(Controls::TControl **)(v33 + 788);
    Controls::TControl::GetText(v12);
    v13 = Sysutils::StrToInt(v21);
    sub_46EFA0(v13, v1, &v22, ExceptionList, v16, v15);
    Controls::TControl::SetText(v12, v22);
  }
  __writefsdword(0, (unsigned int)v15);
  __writefsdword(0, (unsigned int)v18);
  v20 = &loc_477AE4;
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

## `FormCreate` — `TFormPerforator000000` @ `0x479350`

- Привязан: `FormPerforator000000` (TFormPerforator000000) → `OnCreate` — Caption: `Имитатор микропрограммируемого микропроцессора`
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
  - `NN: 777 F F  1   1  11| 1   1   1 | FFF  F  11 1   1   1   1   1`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `NN: 1111111111111111 |$$$$$$$$$$$$$$$$$$$$`
  - `NN: 11111111`
  - `label`
  - `:`
  - `edit`
  - `       `
  - `     `
  - `Fixedsys`
  - `Arial Cyr`
  - ` - `
  - `" произошла ошибка. `
  - `Возможно у него неверный формат. `
  - `Ошибка`
  - `"`

```c
int __fastcall TFormPerforator000000_FormCreate(Controls::TControl *this)
{
  int v2; // ebx
  int v3; // edi
  int SystemMetrics; // eax
  int v5; // eax
  int v6; // edx
  int v7; // edx
  int v8; // edx
  int v9; // ecx
  int v10; // edx
  int v11; // ecx
  int v12; // edx
  int v13; // ecx
  int v14; // edx
  int v15; // ecx
  int v16; // edx
  int i; // edi
  int v18; // eax
  int j; // edi
  int v20; // eax
  int v21; // ebx
  int k; // edi
  int v23; // eax
  int v24; // edx
  int v25; // ebx
  int v26; // edx
  int m; // edi
  int v28; // eax
  int v29; // edx
  int v30; // eax
  int v31; // eax
  int v32; // edx
  _DWORD *v33; // eax
  int v34; // eax
  int v35; // edx
  int v36; // eax
  int v37; // eax
  int v38; // edx
  _DWORD *v39; // eax
  int v40; // eax
  int v41; // edx
  int v42; // ebx
  int v43; // edx
  char v44; // zf
  int v45; // ecx
  int v46; // ecx
  const CHAR *v47; // eax
  int v48; // ecx
  const CHAR *v49; // eax
  int v50; // eax
  int v52; // [esp-10h] [ebp-D4h]
  unsigned int v53[2]; // [esp-Ch] [ebp-D0h] BYREF
  int *v54; // [esp-4h] [ebp-C8h]
  int v55; // [esp+Ch] [ebp-B8h] BYREF
  int v56; // [esp+10h] [ebp-B4h] BYREF
  int v57; // [esp+18h] [ebp-ACh] BYREF
  int v58[3]; // [esp+1Ch] [ebp-A8h] BYREF
  int v59; // [esp+28h] [ebp-9Ch] BYREF
  void *v60; // [esp+2Ch] [ebp-98h] BYREF
  int v61; // [esp+30h] [ebp-94h] BYREF
  int v62[2]; // [esp+34h] [ebp-90h] BYREF
  int v63; // [esp+3Ch] [ebp-88h] BYREF
  int v64[2]; // [esp+40h] [ebp-84h] BYREF
  int v65[2]; // [esp+48h] [ebp-7Ch] BYREF
  int v66[2]; // [esp+50h] [ebp-74h] BYREF
  int v67[2]; // [esp+58h] [ebp-6Ch] BYREF
  int v68[2]; // [esp+60h] [ebp-64h] BYREF
  int v69[2]; // [esp+68h] [ebp-5Ch] BYREF
  int v70[2]; // [esp+70h] [ebp-54h] BYREF
  int v71; // [esp+78h] [ebp-4Ch] BYREF
  int v72[2]; // [esp+7Ch] [ebp-48h] BYREF
  int v73; // [esp+84h] [ebp-40h] BYREF
  int v74[2]; // [esp+88h] [ebp-3Ch] BYREF
  int v75[2]; // [esp+90h] [ebp-34h] BYREF
  int v76[2]; // [esp+98h] [ebp-2Ch] BYREF
  int v77[2]; // [esp+A0h] [ebp-24h] BYREF
  int v78[2]; // [esp+A8h] [ebp-1Ch] BYREF
  int v79[2]; // [esp+B0h] [ebp-14h] BYREF
  int v80; // [esp+B8h] [ebp-Ch] BYREF
  int v81[2]; // [esp+BCh] [ebp-8h] BYREF
  int savedregs; // [esp+C4h] [ebp+0h] BYREF

  v54 = &savedregs;
  v53[1] = (unsigned int)&loc_47A659;
  v53[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v53);
  *((_DWORD *)this + 782) = 8421504;
  *((_DWORD *)this + 783) = 0;
  System::__linkproc__ LStrCat((int)this + 3108, "Ѓ");
  System::__linkproc__ LStrCat((int)this + 3108, "ѕ");
  System::__linkproc__ LStrCat((int)this + 3108, "±");
  System::__linkproc__ LStrCat((int)this + 3108, "‚");
  System::__linkproc__ LStrCat((int)this + 3108, "’");
  System::__linkproc__ LStrCat((int)this + 3108, "Я");
  System::__linkproc__ LStrCat((int)this + 3108, "с");
  System::__linkproc__ LStrCat((int)this + 3108, "п");
  System::__linkproc__ LStrCat((int)this + 3108, "п");
  System::__linkproc__ LStrCat((int)this + 3108, "х");
  System::__linkproc__ LStrCat((int)this + 3108, "Я");
  System::__linkproc__ LStrCat((int)this + 3108, "Я");
  System::__linkproc__ LStrCat((int)this + 3108, "Я");
  System::__linkproc__ LStrCat((int)this + 3108, "Я");
  System::__linkproc__ LStrCat((int)this + 3108, "Я");
  System::__linkproc__ LStrCat((int)this + 3108, "Ђ");
  System::__linkproc__ LStrCat((int)this + 3108, "џ");
  System::__linkproc__ LStrCat((int)this + 3108, "ў");
  System::__linkproc__ LStrCat((int)this + 3108, "џ");
  System::__linkproc__ LStrCat((int)this + 3108, "¤");
  System::__linkproc__ LStrCat((int)this + 3108, "Ў");
  System::__linkproc__ LStrCat((int)this + 3108, "џ");
  System::__linkproc__ LStrCat((int)this + 3108, "Я");
  System::__linkproc__ LStrCat((int)this + 3108, "‹");
  System::__linkproc__ LStrCat((int)this + 3108, "н");
  System::__linkproc__ LStrCat((int)this + 3108, "Ѓ");
  System::__linkproc__ LStrCat((int)this + 3108, "н");
  v2 = unknown_libname_84(*((_DWORD *)this + 777));
  if ( v2 > 0 )
  {
    v3 = 1;
    do
    {
      *(_BYTE *)(j_unknown_libname_85_0((char *)this + 3108) + v3 - 1) = *(_BYTE *)(*((_DWORD *)this + 777) + v3 - 1)
                                                                       + 65;
      ++v3;
      --v2;
    }
    while ( v2 );
  }
  *((_DWORD *)this + 778) = sub_47922C;
  *((_DWORD *)this + 779) = sub_479330;
  *((_DWORD *)this + 781) = sub_479234;
  *((_DWORD *)this + 780) = sub_479338;
  *((_BYTE *)this + 1562) = 0;
  *((_BYTE *)this + 1563) = 0;
  *((_BYTE *)this + 1558) = 0;
  *((_BYTE *)this + 1564) = 0;
  *((_BYTE *)this + 1566) = 1;
  *((_BYTE *)this + 1530) = 0;
  System::__linkproc__ LStrClr((char *)this + 1520);
  Controls::TControl::GetText(this);
  System::__linkproc__ LStrAsg((char *)this + 1524, v81[1]);
  Controls::TControl::GetText(this);
  System::__linkproc__ LStrCat((int)v81, " - Без имени");
  Controls::TControl::SetText(this, v81[0]);
  *((_WORD *)this + 1552) = 0;
  sub_46F96C(
    *((Controls::TControl **)this + 364),
    (int)"NN: 777 F F  1   1  11| 1   1   1 | FFF  F  11 1   1   1   1   1",
    256,
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[0],
    (Controls::TWinControl *)1);
  v52 = Controls::TControl::GetClientHeight(this) - 390;
  SystemMetrics = GetSystemMetrics(3);
  v5 = sub_46EE54(SystemMetrics + 20, v52);
  sub_46F85C(*((Controls::TWinControl **)this + 364), v5);
  LOBYTE(v6) = 48;
  sub_46F954(*((_DWORD *)this + 243), v6);
  sub_46F96C(*((Controls::TControl **)this + 243), (int)"NN: 1111111111111111 |$$$$$$$$$$$$$$$$$$$$", 256, "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[0], nullptr);
  sub_46F7E0(*((Controls::TWinControl **)this + 243));
  sub_46F95C(*((_DWORD *)this + 243));
  LOBYTE(v7) = 48;
  sub_46F954(*((_DWORD *)this + 244), v7);
  sub_46F96C(*((Controls::TControl **)this + 244), (int)"NN: 11111111", 256, "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[0], nullptr);
  sub_46F7E0(*((Controls::TWinControl **)this + 244));
  sub_46F95C(*((_DWORD *)this + 244));
  LOBYTE(v8) = 48;
  sub_46F954(*((_DWORD *)this + 245), v8);
  sub_46F96C(*((Controls::TControl **)this + 245), (int)"NN: 11111111", 256, "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[0], nullptr);
  sub_46F7E0(*((Controls::TWinControl **)this + 245));
  sub_46F95C(*((_DWORD *)this + 245));
  LOWORD(v9) = 2;
  LOWORD(v10) = 1;
  sub_473614(*((Controls::TControl **)this + 364), v10, v9, (int)sub_46F214);
  LOWORD(v11) = 2;
  LOWORD(v12) = 1;
  sub_473614(*((Controls::TControl **)this + 243), v12, v11, (int)sub_46F214);
  LOWORD(v13) = 2;
  LOWORD(v14) = 1;
  sub_473614(*((Controls::TControl **)this + 244), v14, v13, (int)sub_46F214);
  LOWORD(v15) = 2;
  LOWORD(v16) = 1;
  sub_473614(*((Controls::TControl **)this + 245), v16, v15, (int)sub_46F214);
  Controls::TControl::SetTop(
    *((Controls::TControl **)this + 373),
    *(_DWORD *)(*((_DWORD *)this + 364) + 76) + *(_DWORD *)(*((_DWORD *)this + 364) + 68));
  Controls::TControl::SetTop(
    *((Controls::TControl **)this + 365),
    *(_DWORD *)(*((_DWORD *)this + 373) + 76) + *(_DWORD *)(*((_DWORD *)this + 373) + 68));
  Controls::TControl::SetTop(
    *((Controls::TControl **)this + 273),
    *(_DWORD *)(*((_DWORD *)this + 365) + 76) + *(_DWORD *)(*((_DWORD *)this + 365) + 68));
  *((_DWORD *)this + 383) = cls_StdCtrls_TLabel;
  for ( i = 0; i != 8; ++i )
  {
    v18 = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    *((_DWORD *)this + i + 412) = v18;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v18 + 104))(v18, *((_DWORD *)this + 338));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + i + 412), 0);
    Controls::TControl::SetTop(*((Controls::TControl **)this + i + 412), 13 * i);
    Sysutils::IntToStr(i + 1000);
    System::__linkproc__ LStrCat3((int)&v80, "label", (void *)v79[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + i + 412) + 24))(*((_DWORD *)this + i + 412), v80);
    unknown_libname_834(*((_DWORD *)this + i + 412), *(_DWORD *)(*((_DWORD *)this + 364) + 104));
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + i + 412) + 100))(*((_DWORD *)this + i + 412), 0);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + i + 412), 1);
    unknown_libname_684(*((_DWORD *)this + i + 412), 0);
    *((_DWORD *)this + i + 420) = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + i + 420) + 104))(
      *((_DWORD *)this + i + 420),
      *((_DWORD *)this + 339));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + i + 420), 0);
    Controls::TControl::SetTop(*((Controls::TControl **)this + i + 420), 13 * i);
    Sysutils::IntToStr(i + 1100);
    System::__linkproc__ LStrCat3((int)v79, "label", (void *)v78[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + i + 420) + 24))(*((_DWORD *)this + i + 420), v79[0]);
    unknown_libname_834(*((_DWORD *)this + i + 420), *(_DWORD *)(*((_DWORD *)this + 364) + 104));
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + i + 420) + 100))(*((_DWORD *)this + i + 420), 0);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + i + 420), 1);
    unknown_libname_684(*((_DWORD *)this + i + 420), 0);
    *((_DWORD *)this + i + 428) = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + i + 428) + 104))(
      *((_DWORD *)this + i + 428),
      *((_DWORD *)this + 325));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + i + 428), 0);
    Controls::TControl::SetTop(*((Controls::TControl **)this + i + 428), 13 * i);
    Sysutils::IntToStr(i + 1200);
    System::__linkproc__ LStrCat3((int)v78, "label", (void *)v77[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + i + 428) + 24))(*((_DWORD *)this + i + 428), v78[0]);
    unknown_libname_834(*((_DWORD *)this + i + 428), *(_DWORD *)(*((_DWORD *)this + 364) + 104));
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + i + 428) + 100))(*((_DWORD *)this + i + 428), 0);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + i + 428), 1);
    unknown_libname_684(*((_DWORD *)this + i + 428), 0);
    *((_DWORD *)this + i + 436) = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + i + 436) + 104))(
      *((_DWORD *)this + i + 436),
      *((_DWORD *)this + 324));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + i + 436), 0);
    Controls::TControl::SetTop(*((Controls::TControl **)this + i + 436), 13 * i);
    Sysutils::IntToStr(i + 1300);
    System::__linkproc__ LStrCat3((int)v77, "label", (void *)v76[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + i + 436) + 24))(*((_DWORD *)this + i + 436), v77[0]);
    unknown_libname_834(*((_DWORD *)this + i + 436), *(_DWORD *)(*((_DWORD *)this + 364) + 104));
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + i + 436) + 100))(*((_DWORD *)this + i + 436), 0);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + i + 436), 1);
    unknown_libname_684(*((_DWORD *)this + i + 436), 0);
  }
  for ( j = 1; j != 6; ++j )
  {
    v20 = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    *((_DWORD *)this + j + 401) = v20;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v20 + 104))(v20, *((_DWORD *)this + 359));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + j + 401), 2);
    Controls::TControl::SetTop(*((Controls::TControl **)this + j + 401), 13 * j - 12);
    Sysutils::IntToStr(j);
    System::__linkproc__ LStrCat3((int)v76, "label", (void *)v75[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + j + 401) + 24))(*((_DWORD *)this + j + 401), v76[0]);
    unknown_libname_834(*((_DWORD *)this + j + 401), *(_DWORD *)(*((_DWORD *)this + 364) + 104));
    Controls::TControl::SetVisible(*((Controls::TControl **)this + j + 401), 1);
    unknown_libname_684(*((_DWORD *)this + j + 401), 0);
    v21 = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    *((_DWORD *)this + j + 406) = v21;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v21 + 104))(v21, *((_DWORD *)this + 318));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + j + 406), 2);
    Controls::TControl::SetTop(*((Controls::TControl **)this + j + 406), 13 * j - 12);
    Sysutils::IntToStr(j);
    System::__linkproc__ LStrCat3((int)v75, "label", (void *)v74[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + j + 406) + 24))(*((_DWORD *)this + j + 406), v75[0]);
    unknown_libname_834(*((_DWORD *)this + j + 406), *(_DWORD *)(*((_DWORD *)this + 364) + 104));
    Controls::TControl::SetVisible(*((Controls::TControl **)this + j + 406), 1);
    unknown_libname_684(*((_DWORD *)this + j + 406), 0);
  }
  for ( k = 0; k != 6; ++k )
  {
    v23 = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    *((_DWORD *)this + k + 444) = v23;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v23 + 104))(v23, *((_DWORD *)this + 273));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + k + 444), 161);
    Controls::TControl::SetWidth(*((Controls::TControl **)this + k + 444), 37);
    Controls::TControl::SetHeight(*((Controls::TControl **)this + k + 444), 13);
    Controls::TControl::SetTop(*((Controls::TControl **)this + k + 444), 13 * k + 201);
    LOBYTE(v24) = 1;
    Stdctrls::TCustomLabel::SetAlignment(*((_DWORD *)this + k + 444), v24);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + k + 444) + 92))(*((_DWORD *)this + k + 444), 0);
    Sysutils::IntToStr(k);
    System::__linkproc__ LStrCat((int)v74, ":");
    Controls::TControl::SetText(*((Controls::TControl **)this + k + 444), v74[0]);
    Sysutils::IntToStr(k + 1000);
    System::__linkproc__ LStrCat3((int)&v73, "label", (void *)v72[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + k + 444) + 24))(*((_DWORD *)this + k + 444), v73);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + k + 444), 1);
    v25 = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    *((_DWORD *)this + k + 450) = v25;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v25 + 104))(v25, *((_DWORD *)this + 295));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + k + 450), 164);
    Controls::TControl::SetWidth(*((Controls::TControl **)this + k + 450), 37);
    Controls::TControl::SetHeight(*((Controls::TControl **)this + k + 450), 13);
    Controls::TControl::SetTop(*((Controls::TControl **)this + k + 450), 13 * k + 169);
    LOBYTE(v26) = 1;
    Stdctrls::TCustomLabel::SetAlignment(*((_DWORD *)this + k + 450), v26);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + k + 450) + 92))(*((_DWORD *)this + k + 450), 0);
    Sysutils::IntToStr(k);
    System::__linkproc__ LStrCat((int)v72, ":");
    Controls::TControl::SetText(*((Controls::TControl **)this + k + 450), v72[0]);
    Sysutils::IntToStr(k + 1100);
    System::__linkproc__ LStrCat3((int)&v71, "label", (void *)v70[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + k + 450) + 24))(*((_DWORD *)this + k + 450), v71);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + k + 450), 1);
  }
  *((_DWORD *)this + 384) = cls_StdCtrls_TEdit;
  for ( m = 0; m != 8; ++m )
  {
    v28 = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    *((_DWORD *)this + m + 456) = v28;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v28 + 104))(v28, *((_DWORD *)this + 273));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + m + 456), 0);
    Controls::TControl::SetWidth(*((Controls::TControl **)this + m + 456), 30);
    Controls::TControl::SetHeight(*((Controls::TControl **)this + m + 456), 13);
    Controls::TControl::SetTop(*((Controls::TControl **)this + m + 456), 13 * m + 48);
    LOBYTE(v29) = 1;
    Stdctrls::TCustomLabel::SetAlignment(*((_DWORD *)this + m + 456), v29);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + m + 456) + 92))(*((_DWORD *)this + m + 456), 0);
    Controls::TControl::SetText(*((Controls::TControl **)this + m + 456), (const int)":");
    Sysutils::IntToStr(m + 2000);
    System::__linkproc__ LStrCat3((int)v70, "label", (void *)v69[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + m + 456) + 24))(*((_DWORD *)this + m + 456), v70[0]);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + m + 456), 1);
    unknown_libname_438(*(_DWORD *)(*((_DWORD *)this + m + 456) + 104), *((_DWORD *)this + 782));
    v30 = *((_DWORD *)this + m + 456);
    *(_DWORD *)(v30 + 300) = this;
    *(_DWORD *)(v30 + 296) = TFormPerforator000000_lRegName1Click;
    v31 = (*(int (**)(void))(*((_DWORD *)this + 384) + 44))();
    *((_DWORD *)this + m + 488) = v31;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v31 + 104))(v31, *((_DWORD *)this + 273));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + m + 488), 0);
    Controls::TControl::SetWidth(*((Controls::TControl **)this + m + 488), 28);
    Controls::TControl::SetHeight(*((Controls::TControl **)this + m + 488), 13);
    Controls::TControl::SetTop(*((Controls::TControl **)this + m + 488), 13 * m + 48);
    LOBYTE(v32) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + m + 488) + 92))(*((_DWORD *)this + m + 488), v32);
    Stdctrls::TCustomEdit::SetBorderStyle(*((Controls::TWinControl **)this + m + 488));
    Sysutils::IntToStr(m + 2000);
    System::__linkproc__ LStrCat3((int)v69, "edit", (void *)v68[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + m + 488) + 24))(*((_DWORD *)this + m + 488), v69[0]);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + m + 488), 1);
    Controls::TControl::SetColor(*((_DWORD *)this + m + 488), -16777201);
    Sysutils::IntToStr(m);
    System::__linkproc__ LStrCat3((int)v68, "       ", (void *)v67[1]);
    Controls::TControl::SetText(*((Controls::TControl **)this + m + 488), v68[0]);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + m + 488) + 100))(*((_DWORD *)this + m + 488), 0);
    v33 = *((_DWORD **)this + m + 488);
    v33[75] = this;
    v33[74] = TFormPerforator000000_lRegED1Click;
    v33[135] = this;
    v33[134] = TFormPerforator000000_lRegED1Change;
    v34 = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    *((_DWORD *)this + m + 464) = v34;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v34 + 104))(v34, *((_DWORD *)this + 273));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + m + 464), 168);
    Controls::TControl::SetWidth(*((Controls::TControl **)this + m + 464), 30);
    Controls::TControl::SetHeight(*((Controls::TControl **)this + m + 464), 13);
    Controls::TControl::SetTop(*((Controls::TControl **)this + m + 464), 13 * m + 48);
    LOBYTE(v35) = 1;
    Stdctrls::TCustomLabel::SetAlignment(*((_DWORD *)this + m + 464), v35);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + m + 464) + 92))(*((_DWORD *)this + m + 464), 0);
    Controls::TControl::SetText(*((Controls::TControl **)this + m + 464), (const int)":");
    Sysutils::IntToStr(m + 2008);
    System::__linkproc__ LStrCat3((int)v67, "label", (void *)v66[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + m + 464) + 24))(*((_DWORD *)this + m + 464), v67[0]);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + m + 464), 1);
    unknown_libname_438(*(_DWORD *)(*((_DWORD *)this + m + 464) + 104), *((_DWORD *)this + 782));
    v36 = *((_DWORD *)this + m + 464);
    *(_DWORD *)(v36 + 300) = this;
    *(_DWORD *)(v36 + 296) = TFormPerforator000000_lRegName1Click;
    v37 = (*(int (**)(void))(*((_DWORD *)this + 384) + 44))();
    *((_DWORD *)this + m + 496) = v37;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v37 + 104))(v37, *((_DWORD *)this + 273));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + m + 496), 168);
    Controls::TControl::SetWidth(*((Controls::TControl **)this + m + 496), 28);
    Controls::TControl::SetHeight(*((Controls::TControl **)this + m + 496), 13);
    Controls::TControl::SetTop(*((Controls::TControl **)this + m + 496), 13 * m + 48);
    LOBYTE(v38) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + m + 496) + 92))(*((_DWORD *)this + m + 496), v38);
    Stdctrls::TCustomEdit::SetBorderStyle(*((Controls::TWinControl **)this + m + 496));
    Sysutils::IntToStr(m + 2008);
    System::__linkproc__ LStrCat3((int)v66, "edit", (void *)v65[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + m + 496) + 24))(*((_DWORD *)this + m + 496), v66[0]);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + m + 496), 1);
    Controls::TControl::SetColor(*((_DWORD *)this + m + 496), -16777201);
    Sysutils::IntToStr(m + 8);
    System::__linkproc__ LStrCat3((int)v65, "     ", (void *)v64[1]);
    Controls::TControl::SetText(*((Controls::TControl **)this + m + 496), v65[0]);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + m + 496) + 100))(*((_DWORD *)this + m + 496), 0);
    v39 = *((_DWORD **)this + m + 496);
    v39[75] = this;
    v39[74] = TFormPerforator000000_lRegED1Click;
    v39[135] = this;
    v39[134] = TFormPerforator000000_lRegED1Change;
    v40 = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    *((_DWORD *)this + m + 472) = v40;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v40 + 104))(v40, *((_DWORD *)this + 295));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + m + 472), 18);
    Controls::TControl::SetWidth(*((Controls::TControl **)this + m + 472), 13);
    Controls::TControl::SetHeight(*((Controls::TControl **)this + m + 472), 13);
    Controls::TControl::SetTop(*((Controls::TControl **)this + m + 472), 13 * m + 16);
    LOBYTE(v41) = 1;
    Stdctrls::TCustomLabel::SetAlignment(*((_DWORD *)this + m + 472), v41);
    Sysutils::IntToStr(m);
    System::__linkproc__ LStrCat((int)v64, ":");
    Controls::TControl::SetText(*((Controls::TControl **)this + m + 472), v64[0]);
    Sysutils::IntToStr(m + 2100);
    System::__linkproc__ LStrCat3((int)&v63, "label", (void *)v62[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + m + 472) + 24))(*((_DWORD *)this + m + 472), v63);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + m + 472), 1);
    unknown_libname_438(*(_DWORD *)(*((_DWORD *)this + m + 472) + 104), *((_DWORD *)this + 782));
    v42 = (*(int (**)(void))(*((_DWORD *)this + 383) + 44))();
    *((_DWORD *)this + m + 480) = v42;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v42 + 104))(v42, *((_DWORD *)this + 295));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + m + 480), 187);
    Controls::TControl::SetWidth(*((Controls::TControl **)this + m + 480), 15);
    Controls::TControl::SetHeight(*((Controls::TControl **)this + m + 480), 13);
    Controls::TControl::SetTop(*((Controls::TControl **)this + m + 480), 13 * m + 16);
    LOBYTE(v43) = 1;
    Stdctrls::TCustomLabel::SetAlignment(*((_DWORD *)this + m + 480), v43);
    Sysutils::IntToStr(m + 8);
    System::__linkproc__ LStrCat((int)v62, ":");
    Controls::TControl::SetText(*((Controls::TControl **)this + m + 480), v62[0]);
    Sysutils::IntToStr(m + 2108);
    System::__linkproc__ LStrCat3((int)&v61, "label", v60);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + m + 480) + 24))(*((_DWORD *)this + m + 480), v61);
    Controls::TControl::SetVisible(*((Controls::TControl **)this + m + 480), 1);
    unknown_libname_438(*(_DWORD *)(*((_DWORD *)this + m + 480) + 104), *((_DWORD *)this + 782));
  }
  Graphics::TFont::GetName(*(Graphics::TFont **)(*((_DWORD *)this + 364) + 104));
  System::__linkproc__ LStrCmp(v59, "Fixedsys");
  if ( !v44 )
  {
    Graphics::TFont::SetName(*(Graphics::TFont **)(*((_DWORD *)this + 230) + 104), (const int)"Arial Cyr");
    Graphics::TFont::SetHeight(*(Graphics::TFont **)(*((_DWORD *)this + 230) + 104), -11);
  }
  TFormPerforator000000_FormReset(this);
  if ( (int)System::ParamCount() > 0 )
  {
    System::ParamStr(1);
    if ( (unsigned __int8)Sysutils::FileExists(v58[2]) )
    {
      System::ParamStr(1);
      if ( (unsigned __int8)TFormPerforator000000_LoadAll(this) )
      {
        System::ParamStr(1);
        System::__linkproc__ LStrCatN(v58, 3, v45, " - ", *((_DWORD *)this + 380));
        Controls::TControl::SetText(this, v58[0]);
      }
      else
      {
        System::ParamStr(1);
        System::__linkproc__ LStrCatN(&v57, 4, v46, "\" произошла ошибка. ", "Возможно у него неверный формат. ");
        v47 = (const CHAR *)System::__linkproc__ LStrToPChar(v57);
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], v47, "Ошибка", 0x10u);
      }
    }
    else
    {
      System::ParamStr(1);
      System::__linkproc__ LStrCatN(&v56, 3, v48, v55, "\"");
      v49 = (const CHAR *)System::__linkproc__ LStrToPChar(v56);
      Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], v49, "Ошибка", 0x10u);
    }
    sub_47BBE0(this);
  }
  v50 = *off_48A430[0];
  *(_DWORD *)(v50 + 308) = this;
  *(_DWORD *)(v50 + 304) = TFormPerforator000000_DoShowHint;
  __writefsdword(0, v53[0]);
  v54 = (int *)&loc_47A660;
  System::__linkproc__ LStrArrayClr(&v55, 7);
  System::__linkproc__ LStrClr(&v59);
  System::__linkproc__ LStrArrayClr(&v60, 36);
  return System::__linkproc__ LStrArrayClr(v81, 2);
}
```

## `ShowHint` — `TFormPerforator000000` @ `0x47a8f4`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)

```c
void ShowHint()
{
  ;
}
```

## `DoShowHint` — `TFormPerforator000000` @ `0x47a8f8`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `HeaderControl2`
- Строки:
  - `^RLD`
  - `1 - Загрузка РА/СЦ |Инф. зап. в РА/СЦ с вх. D по полож. фронту такт. имп. при 1 на ^RLD `
  - `^CCE`
  - `1 - Проверяемое условие всегда истинно|1 на ^CCE приводит к безусловному выполнению микроинструкций`
  - `CO`
  - `1 - Инкремент РСМК|Если С0=0, то во время следующего такта будет вып. та же MK`
  - `^OE`
  - `1 - отключает выходы Y|БА передает адрес с МПА на выходы Y при 0 на входе ^OE`
  - `C0`
  - `Входной перенос|Арифметические операции в АЛУ выполняются с учетом значения входного переноса С0`
  - `^0E`
  - `0 - отключает выходы Y|БА передает адрес с МПА на выходы Y при 1 на входе ^OE`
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
  v9[1] = (unsigned int)&loc_47AA63;
  v9[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v9);
  v6 = this->HeaderControl2;
  if ( *a4 == v6 )
  {
    System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1544), "^RLD");
    if ( v7 )
    {
      System::__linkproc__ LStrAsg(v6 + 128, "1 - Загрузка РА/СЦ |Инф. зап. в РА/СЦ с вх. D по полож. фронту такт. имп. при 1 на ^RLD ");
    }
    else
    {
      System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1544), "^CCE");
      if ( v7 )
      {
        System::__linkproc__ LStrAsg(v6 + 128, "1 - Проверяемое условие всегда истинно|1 на ^CCE приводит к безусловному выполнению микроинструкций");
      }
      else
      {
        System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1544), "CO");
        if ( v7 )
        {
          System::__linkproc__ LStrAsg(v6 + 128, "1 - Инкремент РСМК|Если С0=0, то во время следующего такта будет вып. та же MK");
        }
        else
        {
          System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1544), "^OE");
          if ( v7 )
          {
            System::__linkproc__ LStrAsg(v6 + 128, "1 - отключает выходы Y|БА передает адрес с МПА на выходы Y при 0 на входе ^OE");
          }
          else
          {
            System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1544), "C0");
            if ( v7 )
            {
              System::__linkproc__ LStrAsg(v6 + 128, "Входной перенос|Арифметические операции в АЛУ выполняются с учетом значения входного переноса С0");
            }
            else
            {
              System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1544), "^0E");
              if ( v7 )
                System::__linkproc__ LStrAsg(v6 + 128, "0 - отключает выходы Y|БА передает адрес с МПА на выходы Y при 1 на входе ^OE");
              else
                System::__linkproc__ LStrClr(v6 + 128);
            }
          }
        }
      }
    }
    unknown_libname_86("|", *(_DWORD *)(this->HeaderControl2 + 128));
    System::__linkproc__ LStrCopy(&v11);
    System::__linkproc__ LStrAsg(a2, v11);
  }
  __writefsdword(0, v9[0]);
  v10 = (int *)&loc_47AA6A;
  return System::__linkproc__ LStrClr(&v11);
}
```

## `MenuEnterMKClick` — `TFormPerforator000000` @ `0x47bed8`

- Привязан: `FormPerforator000000/MainMenu1/N9/MenuEnterMK` (TMenuItem) → `OnClick` — Caption: `&Ввода микрокоманд`; ShortCut: `Alt+1`; Hint: `Режим удобного редактирования микропрограммы`

```c
int __fastcall MenuEnterMKClick(Controls::TControl *this)
{
  Controls::TControl *v2; // eax
  int ClientHeight; // eax
  int v4; // edx
  int v5; // esi

  v2 = *((Controls::TControl **)this + 273);
  if ( *((_BYTE *)v2 + 87) )
  {
    Controls::TControl::SetVisible(v2, 0);
    ClientHeight = Controls::TControl::GetClientHeight(this);
    sub_46F85C(*((Controls::TWinControl **)this + 364), ClientHeight - 130);
    Controls::TControl::SetTop(
      *((Controls::TControl **)this + 373),
      *(_DWORD *)(*((_DWORD *)this + 364) + 76) + *(_DWORD *)(*((_DWORD *)this + 364) + 68));
    Controls::TControl::SetTop(
      *((Controls::TControl **)this + 365),
      *(_DWORD *)(*((_DWORD *)this + 373) + 76) + *(_DWORD *)(*((_DWORD *)this + 373) + 68));
  }
  Comctrls::TPageControl::SetActivePage(*((Comctrls::TPageControl **)this + 230), *((Comctrls::TTabSheet **)this + 270));
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 203), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 210), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 212), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 254), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 223), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 221), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 229), 1);
  Menus::TMenuItem::SetChecked(*((Menus::TMenuItem **)this + 200), 1);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 238) + 100))(*((_DWORD *)this + 238), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 240) + 100))(*((_DWORD *)this + 240), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 239) + 100))(*((_DWORD *)this + 239), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 242) + 100))(*((_DWORD *)this + 242), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 377) + 100))(*((_DWORD *)this + 377), 0);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + 259) + 100))(*((_DWORD *)this + 259), v4);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 218), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 219), 1);
  v5 = *((_DWORD *)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v5, cls_Newmemo_TMKMemo) )
    sub_473D34(v5);
  return sub_47BBE0(this);
}
```

## `MenuExecMKClick` — `TFormPerforator000000` @ `0x47c044`

- Привязан: `FormPerforator000000/MainMenu1/N9/MenuExecMK` (TMenuItem) → `OnClick` — Caption: `Выполнения &микрокоманд`; ShortCut: `Alt+2`; Hint: `Режим выполнения микрокоманд`
- Компоненты: `Panel1`, `MKMemo1`, `Edit1`, `pHelp`, `PageControl1`, `TabSheet1`, `MenuExecMK`, `MenuExecMKAndStep`, `MenuExecMP`, `MenuReset`, `MenuSwitchCS`, `MenuProgramReset`, `MenuSetBreakpoint`, `SwitchMode`, `SBPlay`, `SBStep`, `SpeedButton1`, `SBPause`, `SBSwitch`, `SBBreakPoint`, `MenuDelLine`, `MenuInsLine`

```c
int __fastcall MenuExecMKClick(Menus::TMenuItem **this)
{
  int ClientHeight; // eax
  int v3; // eax
  int v4; // edx
  int v5; // edx
  int v6; // edx
  int v7; // edx
  int v8; // edx
  int v9; // esi

  if ( !*((_BYTE *)*this->Panel1 + 87) )
  {
    ClientHeight = Controls::TControl::GetClientHeight((Controls::TControl *)this);
    v3 = sub_46EE54(20, ClientHeight - 412);
    sub_46F85C(*this->MKMemo1, v3);
    Controls::TControl::SetTop(*this->Edit1, *((_DWORD *)*this->MKMemo1 + 19) + *((_DWORD *)*this->MKMemo1 + 17));
    Controls::TControl::SetTop(*this->pHelp, *((_DWORD *)*this->Edit1 + 19) + *((_DWORD *)*this->Edit1 + 17));
    Controls::TControl::SetTop(*this->Panel1, *((_DWORD *)*this->pHelp + 19) + *((_DWORD *)*this->pHelp + 17));
    Controls::TControl::SetVisible(*this->Panel1, 1);
  }
  Comctrls::TPageControl::SetActivePage(*this->PageControl1, *this->TabSheet1);
  Menus::TMenuItem::SetChecked(*this->MenuExecMK, 1);
  Menus::TMenuItem::SetEnabled(*this->MenuExecMKAndStep, 1);
  Menus::TMenuItem::SetEnabled(*this->MenuExecMP, 1);
  Menus::TMenuItem::SetEnabled(*this->MenuReset, 1);
  Menus::TMenuItem::SetEnabled(*this->MenuSwitchCS, 1);
  Menus::TMenuItem::SetEnabled(*this->MenuProgramReset, 0);
  Menus::TMenuItem::SetEnabled(*this->MenuSetBreakpoint, 1);
  Menus::TMenuItem::SetEnabled(*this->SwitchMode, 1);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*this->SBPlay + 100))(*this->SBPlay, v4);
  LOBYTE(v5) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*this->SBStep + 100))(*this->SBStep, v5);
  LOBYTE(v6) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*this->SpeedButton1 + 100))(*this->SpeedButton1, v6);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*(_DWORD *)*this->SBPause + 100))(*this->SBPause, 0);
  LOBYTE(v7) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*this->SBSwitch + 100))(*this->SBSwitch, v7);
  LOBYTE(v8) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*this->SBBreakPoint + 100))(*this->SBBreakPoint, v8);
  Menus::TMenuItem::SetEnabled(*this->MenuDelLine, 1);
  Menus::TMenuItem::SetEnabled(*this->MenuInsLine, 1);
  v9 = (int)*(this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v9, cls_Newmemo_TMKMemo) )
    sub_473D34(v9);
  return sub_47BBE0(this);
}
```

## `MenuExitClick` — `TFormPerforator000000` @ `0x47c1d8`

- Привязан: `FormPerforator000000/MainMenu1/N1/MenuExit` (TMenuItem) → `OnClick` — Caption: `Вы&xод`; Hint: `Выход из программы-имитатора`

```c
// attributes: thunk
int __fastcall MenuExitClick(Forms::TCustomForm *this)
{
  return Forms::TCustomForm::Close(this);
}
```

## `LoadAll` — `TFormPerforator000000` @ `0x47c1e0`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `MKMemo1`, `MKMemo2`, `MKMemo3`, `MKMemo4`
- Строки:
  - `1`

```c
int __fastcall LoadAll(int this, int a2)
{
  bool v3; // al
  bool v4; // al
  bool v5; // al
  bool v6; // al
  bool v7; // al
  bool v8; // al
  bool v9; // al
  int v10; // eax
  int v11; // ebx
  int v12; // edi
  unsigned __int16 i; // di
  int v14; // edx
  char v15; // zf
  int v16; // eax
  int v17; // eax
  int v18; // edx
  int v19; // eax
  int v20; // edx
  int v21; // eax
  int v22; // eax
  unsigned int v24[2]; // [esp-Ch] [ebp-1F4h] BYREF
  int *v25; // [esp-4h] [ebp-1ECh]
  int v26; // [esp+Ch] [ebp-1DCh] BYREF
  _BYTE v27[460]; // [esp+10h] [ebp-1D8h] BYREF
  int v28; // [esp+1DCh] [ebp-Ch] BYREF
  int v29; // [esp+1E0h] [ebp-8h] BYREF
  int v30; // [esp+1E4h] [ebp-4h]
  int savedregs; // [esp+1E8h] [ebp+0h] BYREF

  v26 = 0;
  v29 = 0;
  v28 = 0;
  v30 = a2;
  System::__linkproc__ LStrAddRef(a2);
  v25 = &savedregs;
  v24[1] = (unsigned int)&loc_47C4A4;
  v24[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v24);
  System::__linkproc__ Assign(v27, v30);
  System::__linkproc__ ResetText(v27);
  v3 = (unsigned __int8)sub_46F698(v27, &v29) && (unsigned __int8)sub_47077C(this->MKMemo1);
  v4 = v3 && (unsigned __int8)sub_46F698(v27, &v29);
  v5 = v4 && (unsigned __int8)sub_47077C(this->MKMemo2);
  v6 = v5 && (unsigned __int8)sub_46F698(v27, &v29);
  v7 = v6 && (unsigned __int8)sub_47077C(this->MKMemo3);
  v8 = v7 && (unsigned __int8)sub_46F698(v27, &v29);
  v9 = v8 && (unsigned __int8)sub_47077C(this->MKMemo4);
  if ( v9 && (v10 = sub_473FC4(this->MKMemo1, v27), (_BYTE)v10) )
    LOBYTE(v10) = 1;
  else
    v10 = 0;
  v11 = v10;
  v12 = 0;
  do
  {
    System::__linkproc__ ReadLString(v27, &v28);
    System::__linkproc__ ReadLn(v27);
    Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * (unsigned __int16)v12++ + 1952), v28);
  }
  while ( (_WORD)v12 != 16 );
  for ( i = 0; i != 16; ++i )
  {
    System::__linkproc__ ReadLString(v27, &v28);
    System::__linkproc__ ReadLn(v27);
    System::__linkproc__ LStrCmp(v28, "1");
    v16 = *(_DWORD *)(this + 4 * i + 1952);
    if ( v15 )
    {
      LOBYTE(v14) = 1;
      (*(void (__fastcall **)(int, int))(*(_DWORD *)v16 + 100))(v16, v14);
      v17 = *(_DWORD *)(this + 4 * i + 1648);
      LOBYTE(v18) = 1;
      (*(void (__fastcall **)(int, int))(*(_DWORD *)v17 + 100))(v17, v18);
      v19 = *(_DWORD *)(this + 4 * i + 1712);
      LOBYTE(v20) = 1;
      (*(void (__fastcall **)(int, int))(*(_DWORD *)v19 + 100))(v19, v20);
      unknown_libname_438(*(_DWORD *)(*(_DWORD *)(this + 4 * i + 1888) + 104), *(_DWORD *)(this + 3132));
    }
    else
    {
      (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v16 + 100))(v16, 0);
      v21 = *(_DWORD *)(this + 4 * i + 1648);
      (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v21 + 100))(v21, 0);
      v22 = *(_DWORD *)(this + 4 * i + 1712);
      (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v22 + 100))(v22, 0);
      unknown_libname_438(*(_DWORD *)(*(_DWORD *)(this + 4 * i + 1888) + 104), *(_DWORD *)(this + 3128));
    }
  }
  System::__linkproc__ Close(v27);
  sub_473E78(this->MKMemo1, *(__int16 *)(this + 3104), &v26);
  sub_482C1C(this, v26);
  __writefsdword(0, v24[0]);
  v25 = (int *)&loc_47C4AB;
  System::__linkproc__ LStrClr(&v26);
  System::__linkproc__ LStrArrayClr(&v28, 3);
  return v11;
}
```

## `MenuOpenClick` — `TFormPerforator000000` @ `0x47c4c0`

- Привязан: `FormPerforator000000/MainMenu1/N1/MenuOpen` (TMenuItem) → `OnClick` — Caption: `&Открыть...`; ShortCut: `Ctrl+O`; Hint: `Чтение микропрограммы из файла в окно редактирования`
- Компоненты: `MKMemo1`, `MKMemo2`, `MKMemo3`, `MKMemo4`, `Edit1`, `OpenDialog1`, `PageControl1`, `TabSheet1`
- Строки:
  - `В микропрограмму были внесены изменения. Сохранить?`
  - `Изменения в микропрограмме`
  - ` - `
  - `" произошла ошибка. `
  - `Возможно у него неверный формат.`
  - `Ошибка`
  - `"`

```c
int __usercall MenuOpenClick@<eax>(Dialogs::TOpenDialog **this@<eax>, int a2@<ebx>, int a3@<esi>)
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
  v11[1] = (unsigned int)&loc_47C6F4;
  v11[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v11);
  if ( (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->MKMemo1)
    || (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->MKMemo2)
    || (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->MKMemo3)
    || (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->MKMemo4)
    || (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->Edit1) )
  {
    v4 = Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "В микропрограмму были внесены изменения. Сохранить?", "Изменения в микропрограмме", 0x23u) - 2;
    if ( !v4 )
      goto LABEL_18;
    if ( v4 == 4 )
      TFormPerforator000000_MenuSaveClick((Controls::TControl *)this);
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
        System::__linkproc__ LStrAsg(this + 380, v20[0]);
        System::__linkproc__ LStrCatN(&v19, 3, v5, " - ", *(this + 380));
        Controls::TControl::SetText((Controls::TControl *)this, v19);
        TFormPerforator000000_MenuResetClick((Controls::TWinControl *)this);
      }
      else
      {
        Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
        System::__linkproc__ LStrCatN(&v18, 4, v6, "\" произошла ошибка. ", "Возможно у него неверный формат.");
        v7 = (const CHAR *)System::__linkproc__ LStrToPChar(v18);
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], v7, "Ошибка", 0x10u);
      }
    }
    else
    {
      Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
      System::__linkproc__ LStrCatN(&v16, 3, v8, v15, "\"");
      v9 = (const CHAR *)System::__linkproc__ LStrToPChar(v16);
      Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], v9, "Ошибка", 0x10u);
    }
  }
  if ( *((Dialogs::TOpenDialog **)*this->PageControl1 + 155) == *this->TabSheet1 )
    (*(void (__fastcall **)(_DWORD))(*(_DWORD *)*this->MKMemo1 + 196))(*this->MKMemo1);
  sub_47BBE0(this);
LABEL_18:
  __writefsdword(0, v11[0]);
  v12 = (int *)&loc_47C6FB;
  System::__linkproc__ LStrClr(&v15);
  System::__linkproc__ LStrClr(&v16);
  System::__linkproc__ LStrClr(&v17);
  System::__linkproc__ LStrArrayClr(&v18, 2);
  return System::__linkproc__ LStrArrayClr(v20, 3);
}
```

## `SaveAll` — `TFormPerforator000000` @ `0x47c7fc`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `MKMemo1`, `MKMemo2`, `MKMemo3`, `MKMemo4`, `Edit1`
- Строки:
  - `МК |МИ  A B  C0 OE  SC| CS  W  EA |D11-0 МИ A  U  CCE  C0 RLD OE | MS  LD  OE |CZ  OEV  LM  OEM`
  - `ОЗУ`
  - `ПНА`
  - `ПА`

```c
int __fastcall SaveAll(int this, int a2)
{
  bool v3; // al
  bool v4; // al
  bool v5; // al
  bool v6; // al
  bool v7; // al
  bool v8; // al
  int v9; // eax
  int v10; // ebx
  int v11; // esi
  int v12; // eax
  unsigned __int16 i; // si
  int v14; // eax
  int v15; // edx
  int v16; // eax
  unsigned int v18[2]; // [esp-Ch] [ebp-1F0h] BYREF
  int *v19; // [esp-4h] [ebp-1E8h]
  int v20; // [esp+Ch] [ebp-1D8h] BYREF
  int v21; // [esp+10h] [ebp-1D4h]
  _BYTE v22[460]; // [esp+14h] [ebp-1D0h] BYREF
  int v23; // [esp+1E0h] [ebp-4h] BYREF
  int savedregs; // [esp+1E4h] [ebp+0h] BYREF

  v20 = 0;
  v21 = 0;
  v23 = a2;
  System::__linkproc__ LStrAddRef(a2);
  v19 = &savedregs;
  v18[1] = (unsigned int)&loc_47CA40;
  v18[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v18);
  System::__linkproc__ Assign(v22, v23);
  System::__linkproc__ RewritText(v22);
  v3 = (unsigned __int8)sub_46F670(v22, "МК |МИ  A B  C0 OE  SC| CS  W  EA |D11-0 МИ A  U  CCE  C0 RLD OE | MS  LD  OE |CZ  OEV  LM  OEM")
    && (unsigned __int8)sub_4706D8(this->MKMemo1);
  v4 = v3 && (unsigned __int8)sub_46F670(v22, "ОЗУ");
  v5 = v4 && (unsigned __int8)sub_4706D8(this->MKMemo2);
  v6 = v5 && (unsigned __int8)sub_46F670(v22, "ПНА");
  v7 = v6 && (unsigned __int8)sub_4706D8(this->MKMemo3);
  v8 = v7 && (unsigned __int8)sub_46F670(v22, "ПА");
  if ( v8 && (v9 = sub_4706D8(this->MKMemo4), (_BYTE)v9) )
    LOBYTE(v9) = 1;
  else
    v9 = 0;
  v10 = v9;
  Controls::TControl::GetText(this->Edit1);
  sub_473ED0(this->MKMemo1, *(__int16 *)(this + 3104), v21);
  sub_473F20(this->MKMemo1, v22);
  v11 = 0;
  do
  {
    Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * (unsigned __int16)v11 + 1952));
    v12 = sub_404F58(v22, v20);
    System::__linkproc__ WriteLn(v12);
    ++v11;
  }
  while ( (_WORD)v11 != 16 );
  for ( i = 0; i != 16; ++i )
  {
    v14 = *(_DWORD *)(this + 4 * i + 1952);
    if ( (*(unsigned __int8 (__fastcall **)(int))(*(_DWORD *)v14 + 80))(v14) == 1 )
      LOBYTE(v15) = 49;
    else
      LOBYTE(v15) = 48;
    v16 = System::__linkproc__ Write0Char(v22, v15);
    System::__linkproc__ WriteLn(v16);
  }
  System::__linkproc__ Close(v22);
  if ( !(_BYTE)v10 )
    System::__linkproc__ Erase(v22);
  __writefsdword(0, v18[0]);
  v19 = (int *)&loc_47CA47;
  System::__linkproc__ LStrArrayClr(&v20, 2);
  System::__linkproc__ LStrClr(&v23);
  return v10;
}
```

## `MenuSaveAsClick` — `TFormPerforator000000` @ `0x47cadc`

- Привязан: `FormPerforator000000/MainMenu1/N1/MenuSaveAs` (TMenuItem) → `OnClick` — Caption: `Сохранить &как...`; Hint: `Записать микропрограмму в файл с новым именем`
- Компоненты: `SaveDialog1`, `Edit1`
- Строки:
  - `" уже существует. Заменить?`
  - `Что делать?`
  - ` - `
  - `При записи файла с микропрограммой произошла ошибка. На диске не хватает места или он не форматирован. `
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
  v9[1] = (unsigned int)&loc_47CC49;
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
      v4 = Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], v6, "Что делать?", 0x23u);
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
      System::__linkproc__ LStrAsg(this + 380, v14);
      System::__linkproc__ LStrCatN(&v13, 3, v7, " - ", *(this + 380));
      Controls::TControl::SetText((Controls::TControl *)this, v13);
      Stdctrls::TCustomEdit::SetModified(*this->Edit1, 0);
    }
    else
    {
      Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "При записи файла с микропрограммой произошла ошибка. На диске не хватает места или он не форматирован. ", "Ошибка", 0x10u);
    }
  }
  __writefsdword(0, v9[0]);
  v10 = (int *)&loc_47CC50;
  System::__linkproc__ LStrClr(&v13);
  System::__linkproc__ LStrArrayClr(&v14, 3);
  System::__linkproc__ LStrClr(&v17);
  return System::__linkproc__ LStrClr(&v18);
}
```

## `MenuSaveClick` — `TFormPerforator000000` @ `0x47cd14`

- Привязан: `FormPerforator000000/MainMenu1/N1/MenuSave` (TMenuItem) → `OnClick` — Caption: `&Сохранить`; ShortCut: `Ctrl+S`; Hint: `Записать микропрограмму из окна редактирования в файл`
- Строки:
  - `При записи файла с микропрограммой произошла ошибка. На диске не хватает места или он не форматирован. `
  - `Ошибка`

```c
int __fastcall MenuSaveClick(Controls::TControl *this, int a2)
{
  if ( !*((_DWORD *)this + 380) )
    return MenuSaveAsClick((Dialogs::TOpenDialog **)this, (int)this, a2);
  if ( (unsigned __int8)SaveAll((int)this, *((_DWORD *)this + 380)) )
    return Stdctrls::TCustomEdit::SetModified(*((Stdctrls::TCustomEdit **)this + 373), 0);
  return Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "При записи файла с микропрограммой произошла ошибка. На диске не хватает места или он не форматирован. ", "Ошибка", 0x10u);
}
```

## `MenuAboutClick` — `TFormPerforator000000` @ `0x47cddc`

- Привязан: `FormPerforator000000/MainMenu1/N15/MenuAbout` (TMenuItem) → `OnClick` — Caption: `О программе...`
- Строки:
  - `Имитатор микропрограммируемого микропроцессора\r\r\nВерсия 1.0   `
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
  v3[1] = (unsigned int)&loc_47CE38;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  System::__linkproc__ LStrCat3((int)&v5, "Имитатор микропрограммируемого микропроцессора\r\r\nВерсия 1.0   ", *(void **)(this + 3108));
  v1 = (const CHAR *)System::__linkproc__ LStrToPChar(v5);
  Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], v1, "О программе", 0);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_47CE3F;
  return System::__linkproc__ LStrClr(&v5);
}
```

## `FillBefore` — `TFormPerforator000000` @ `0x47ce98`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `pBusY1`, `pRSMK1`, `pRASC1`, `pALUBusY1`, `pPQ1`, `pPE1`, `pME1`, `pVE1`, `pFL1`, `pZ1`, `pF1`, `pOVR1`, `pC1`, `pPR01`, `pPR151`, `pPQ01`, `pPQ151`
- Строки:
  - `......      ....`
  - `....     ...`
  - `................`
  - `............`
  - `.`

```c
int __fastcall FillBefore(int this)
{
  int i; // ebx
  int j; // ebx
  unsigned int v5[2]; // [esp-14h] [ebp-1Ch] BYREF
  int *v6; // [esp-Ch] [ebp-14h]
  int v7; // [esp+0h] [ebp-8h] BYREF
  int v8; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v8 = 0;
  v7 = 0;
  v6 = &savedregs;
  v5[1] = (unsigned int)&loc_47D042;
  v5[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v5);
  if ( *(_BYTE *)(this + 1530) )
  {
    System::__linkproc__ LStrLAsg(&v8, "......      ....");
    System::__linkproc__ LStrLAsg(&v7, "....     ...");
  }
  else
  {
    System::__linkproc__ LStrLAsg(&v8, "................");
    System::__linkproc__ LStrLAsg(&v7, "............");
  }
  for ( i = 0; i != 16; ++i )
    Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * i + 1648), v8);
  for ( j = 1; j != 6; ++j )
    Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * j + 1604), v7);
  Controls::TControl::SetText(this->pBusY1, v7);
  Controls::TControl::SetText(this->pRSMK1, v7);
  Controls::TControl::SetText(this->pRASC1, v7);
  Controls::TControl::SetText(this->pALUBusY1, v8);
  Controls::TControl::SetText(this->pPQ1, v8);
  Controls::TControl::SetText(this->pPE1, (const int)".");
  Controls::TControl::SetText(this->pME1, (const int)".");
  Controls::TControl::SetText(this->pVE1, (const int)".");
  Controls::TControl::SetText(this->pFL1, (const int)".");
  Controls::TControl::SetText(this->pZ1, (const int)".");
  Controls::TControl::SetText(this->pF1, (const int)".");
  Controls::TControl::SetText(this->pOVR1, (const int)".");
  Controls::TControl::SetText(this->pC1, (const int)".");
  Controls::TControl::SetText(this->pPR01, (const int)".");
  Controls::TControl::SetText(this->pPR151, (const int)".");
  Controls::TControl::SetText(this->pPQ01, (const int)".");
  Controls::TControl::SetText(this->pPQ151, (const int)".");
  __writefsdword(0, v5[0]);
  v6 = (int *)&loc_47D049;
  return System::__linkproc__ LStrArrayClr(&v7, 2);
}
```

## `FillAfter` — `TFormPerforator000000` @ `0x47d0c4`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `pBusY2`, `pRSMK2`, `pRASC2`, `pALUBusY2`, `pPQ2`, `pPE2`, `pME2`, `pVE2`, `pFL2`, `pZ2`, `pF2`, `pOVR2`, `pC2`, `pPR02`, `pPR152`, `pPQ02`, `pPQ152`
- Строки:
  - `......      ....`
  - `....     ...`
  - `................`
  - `............`
  - `.`

```c
int __fastcall FillAfter(int this)
{
  int i; // ebx
  int j; // ebx
  unsigned int v5[2]; // [esp-14h] [ebp-1Ch] BYREF
  int *v6; // [esp-Ch] [ebp-14h]
  int v7; // [esp+0h] [ebp-8h] BYREF
  int v8; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v8 = 0;
  v7 = 0;
  v6 = &savedregs;
  v5[1] = (unsigned int)&loc_47D26E;
  v5[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v5);
  if ( *(_BYTE *)(this + 1530) )
  {
    System::__linkproc__ LStrLAsg(&v8, "......      ....");
    System::__linkproc__ LStrLAsg(&v7, "....     ...");
  }
  else
  {
    System::__linkproc__ LStrLAsg(&v8, "................");
    System::__linkproc__ LStrLAsg(&v7, "............");
  }
  for ( i = 0; i != 16; ++i )
    Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * i + 1712), v8);
  for ( j = 1; j != 6; ++j )
    Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * j + 1624), v7);
  Controls::TControl::SetText(this->pBusY2, v7);
  Controls::TControl::SetText(this->pRSMK2, v7);
  Controls::TControl::SetText(this->pRASC2, v7);
  Controls::TControl::SetText(this->pALUBusY2, v8);
  Controls::TControl::SetText(this->pPQ2, v8);
  Controls::TControl::SetText(this->pPE2, (const int)".");
  Controls::TControl::SetText(this->pME2, (const int)".");
  Controls::TControl::SetText(this->pVE2, (const int)".");
  Controls::TControl::SetText(this->pFL2, (const int)".");
  Controls::TControl::SetText(this->pZ2, (const int)".");
  Controls::TControl::SetText(this->pF2, (const int)".");
  Controls::TControl::SetText(this->pOVR2, (const int)".");
  Controls::TControl::SetText(this->pC2, (const int)".");
  Controls::TControl::SetText(this->pPR02, (const int)".");
  Controls::TControl::SetText(this->pPR152, (const int)".");
  Controls::TControl::SetText(this->pPQ02, (const int)".");
  Controls::TControl::SetText(this->pPQ152, (const int)".");
  __writefsdword(0, v5[0]);
  v6 = (int *)&loc_47D275;
  return System::__linkproc__ LStrArrayClr(&v7, 2);
}
```

## `MenuResetClick` — `TFormPerforator000000` @ `0x47d2f0`

- Привязан: `FormPerforator000000/MainMenu1/N12/MenuReset` (TMenuItem) → `OnClick` — Caption: `&Сброс`; ShortCut: `Ctrl+R`; Hint: `Выполнить сброс УУ`

```c
int __fastcall MenuResetClick(Controls::TWinControl *this)
{
  int result; // eax

  TFormPerforator000000_FormReset(this);
  result = *((_DWORD *)this + 136);
  if ( result == *((_DWORD *)this + 373) )
  {
    sub_473E3C(*((Controls::TWinControl **)this + 364));
    return sub_4825C8(this);
  }
  return result;
}
```

## `FormReset` — `TFormPerforator000000` @ `0x47d324`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `MKMemo1`, `pBusY1`, `pPE1`, `pME1`, `pVE1`, `pFL1`, `pRSMK1`, `pRASC1`, `pBusY2`, `pPE2`, `pME2`, `pVE2`, `pFL2`, `pRSMK2`, `pRASC2`, `pALUBusY1`, `pPQ1`, `pZ1`, `pF1`, `pOVR1`, `pC1`, `pPR01`, `pPR151`, `pPQ01`, `pPQ151`, `pALUBusY2`, `pPQ2`, `pZ2`, `pF2`, `pOVR2`, `pC2`, `pPR02`, `pPR152`, `pPQ02`, `pPQ152`, `lMKExec`, `pBeforeTitle`, `pAfterTitle`
- Строки:
  - `:`
  - `=>0:`
  - `До выполнения микрокоманды`
  - `После выполнения микрокоманды`

```c
int __fastcall FormReset(int this)
{
  int i; // esi
  int v3; // esi
  int j; // esi
  int k; // esi
  unsigned int v7[2]; // [esp-14h] [ebp-1Ch] BYREF
  int *v8; // [esp-Ch] [ebp-14h]
  int v9; // [esp+0h] [ebp-8h] BYREF
  int v10; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v10 = 0;
  v9 = 0;
  v8 = &savedregs;
  v7[1] = (unsigned int)&loc_47D9B2;
  v7[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v7);
  FillBefore(this);
  FillAfter(this);
  *(_BYTE *)(this + 1562) = 0;
  *(_BYTE *)(this + 1558) = 0;
  for ( i = 0; i != 6; ++i )
  {
    Sysutils::IntToStr(i);
    System::__linkproc__ LStrCat((int)&v10, ":");
    Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * i + 1776), v10);
  }
  v3 = *(unsigned __int8 *)(this + 1540);
  Sysutils::IntToStr(v3);
  System::__linkproc__ LStrCat((int)&v9, ":");
  Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * v3 + 1800), v9);
  Controls::TControl::SetText(*(Controls::TControl **)(this + 1776), (const int)"=>0:");
  Controls::TControl::SetText(*(Controls::TControl **)(this + 1800), (const int)"=>0:");
  *(_BYTE *)(this + 1540) = 0;
  *(_WORD *)(this + 1568) = -1;
  *(_WORD *)(this + 1570) = -1;
  *(_WORD *)(this + 1572) = -1;
  *(_WORD *)(this + 1574) = -1;
  sub_47394C(this->MKMemo1);
  for ( j = 0; j != 16; ++j )
  {
    Controls::TControl::SetColor(*(_DWORD *)(this + 4 * j + 1712), -16777201);
    Controls::TControl::SetColor(*(_DWORD *)(this + 4 * j + 1648), -16777201);
    *(_WORD *)(this + 2 * j + 1576) = -1;
  }
  for ( k = 1; k != 6; ++k )
  {
    Controls::TControl::SetColor(*(_DWORD *)(this + 4 * k + 1604), -16777201);
    Controls::TControl::SetColor(*(_DWORD *)(this + 4 * k + 1624), -16777201);
  }
  Controls::TControl::SetColor(this->pBusY1, -16777201);
  Controls::TControl::SetColor(this->pPE1, -16777201);
  Controls::TControl::SetColor(this->pME1, -16777201);
  Controls::TControl::SetColor(this->pVE1, -16777201);
  Controls::TControl::SetColor(this->pFL1, -16777201);
  Controls::TControl::SetColor(this->pRSMK1, -16777201);
  Controls::TControl::SetColor(this->pRASC1, -16777201);
  Controls::TControl::SetColor(this->pBusY2, -16777201);
  Controls::TControl::SetColor(this->pPE2, -16777201);
  Controls::TControl::SetColor(this->pME2, -16777201);
  Controls::TControl::SetColor(this->pVE2, -16777201);
  Controls::TControl::SetColor(this->pFL2, -16777201);
  Controls::TControl::SetColor(this->pRSMK2, -16777201);
  Controls::TControl::SetColor(this->pRASC2, -16777201);
  Controls::TControl::SetColor(this->pALUBusY1, -16777201);
  Controls::TControl::SetColor(this->pPQ1, -16777201);
  Controls::TControl::SetColor(this->pZ1, -16777201);
  Controls::TControl::SetColor(this->pF1, -16777201);
  Controls::TControl::SetColor(this->pOVR1, -16777201);
  Controls::TControl::SetColor(this->pC1, -16777201);
  Controls::TControl::SetColor(this->pPR01, -16777201);
  Controls::TControl::SetColor(this->pPR151, -16777201);
  Controls::TControl::SetColor(this->pPQ01, -16777201);
  Controls::TControl::SetColor(this->pPQ151, -16777201);
  Controls::TControl::SetColor(this->pALUBusY2, -16777201);
  Controls::TControl::SetColor(this->pPQ2, -16777201);
  Controls::TControl::SetColor(this->pZ2, -16777201);
  Controls::TControl::SetColor(this->pF2, -16777201);
  Controls::TControl::SetColor(this->pOVR2, -16777201);
  Controls::TControl::SetColor(this->pC2, -16777201);
  Controls::TControl::SetColor(this->pPR02, -16777201);
  Controls::TControl::SetColor(this->pPR152, -16777201);
  Controls::TControl::SetColor(this->pPQ02, -16777201);
  Controls::TControl::SetColor(this->pPQ152, -16777201);
  unknown_libname_834(this->pBusY1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPE1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pME1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pVE1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pFL1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pRSMK1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pRASC1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pBusY2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPE2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pME2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pVE2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pFL2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pRSMK2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pRASC2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pALUBusY1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPQ1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pZ1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pF1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pOVR1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pC1, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPR01, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPR151, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPQ01, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPQ151, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pALUBusY2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPQ2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pZ2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pF2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pOVR2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pC2, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPR02, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPR152, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPQ02, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->pPQ152, *(_DWORD *)(this->MKMemo1 + 104));
  unknown_libname_834(this->lMKExec, *(_DWORD *)(this->MKMemo1 + 104));
  Controls::TControl::SetText(this->lMKExec, 0);
  Controls::TControl::SetText(this->pBeforeTitle, (const int)"До выполнения микрокоманды");
  Controls::TControl::SetText(this->pAfterTitle, (const int)"После выполнения микрокоманды");
  sub_47BBE0(this);
  *(_BYTE *)(this + 1528) = 1;
  *(_BYTE *)(this + 1564) = 0;
  *(_BYTE *)(this + 1566) = 1;
  *(_BYTE *)(this + 1565) = 1;
  __writefsdword(0, v7[0]);
  v8 = (int *)&loc_47D9B9;
  return System::__linkproc__ LStrArrayClr(&v9, 2);
}
```

## `FormClose` — `TFormPerforator000000` @ `0x47de44`

- Привязан: `FormPerforator000000` (TFormPerforator000000) → `OnClose` — Caption: `Имитатор микропрограммируемого микропроцессора`
- Компоненты: `MKMemo1`, `MKMemo2`, `MKMemo3`, `MKMemo4`, `Edit1`
- Строки:
  - `В микропрограмму были внесены изменения. Сохранить?`
  - `Изменения в микропрограмме`

```c
int __fastcall FormClose(Stdctrls::TCustomEdit **this, int a2, _BYTE *a3)
{
  int result; // eax
  int v7; // eax

  if ( (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->MKMemo1)
    || (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->MKMemo2)
    || (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->MKMemo3)
    || (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->MKMemo4)
    || (result = Stdctrls::TCustomEdit::GetModified(*this->Edit1), (_BYTE)result) )
  {
    result = Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "В микропрограмму были внесены изменения. Сохранить?", "Изменения в микропрограмме", 0x23u)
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

## `MenuExecMKAndStepClick` — `TFormPerforator000000` @ `0x47df2c`

- Привязан: `FormPerforator000000/MainMenu1/N12/MenuExecMKAndStep` (TMenuItem) → `OnClick` — Caption: `&Микрокоманду`; ShortCut: `F8`; Hint: `Выполнить микрокоманду с автоматическим переходом к следующей`

```c
int __fastcall MenuExecMKAndStepClick(int result)
{
  if ( *(_DWORD *)(*(_DWORD *)(result + 920) + 620) == *(_DWORD *)(result + 1080) )
    return TFormPerforator000000_Model();
  return result;
}
```

## `Model` — `TFormPerforator000000` @ `0x47eb50`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Строки:
  - `Чтение по неопределенному адресу ОЗУ. Заполните регистр адреса ОЗУ. Выполнение такта прерывается.`
  - `Двусмысленная ситуация`
  - `В качестве одно из источников операндов вы определили шину адреса/данныхи одновременно выдаете на шину результат операции ОУ (^OE=0), то есть вы замкнули выходы ОУ на входы ОУ. Запретите выходы ОУ. Выполнение такта прерывается.`
  - `Зачем вам это нужно?`
  - `В качестве одно из источников операндов вы определили шину адреса/данных,но на шину ничего не выставлено. Попробуйте одновременно выполнять чтение ОЗУ или разрешите выходы регистра команд. Выполнение такта прерывается.`
  - `Попытка одновременной записи результата операции ОУ в ячейку памяти ОЗУ и регистр адреса ОЗУ. Измените режим работы ОЗУ. Выполнение такта прерывается.`
  - `Некорректная ситуация`
  - `Запись по неопределенному адресу ОЗУ. Сначала заполните регистр адреса ОЗУ. Выполнение такта прерывается.`
  - `Запись неопределенных данных в ОЗУ. Вы пытаетесь произвести запись в ячейку ОЗУ, но на шину адреса/данных ничего не выставлено.Разрешите выходы ОУ или РГК. Выполнение такта прерывается.`
  - `Попытка одновременной записи результата операции ОУ в регистр адреса ОЗУ и чтения ячейки ОЗУ. Измените режим работы ОЗУ. Выполнение такта прерывается.`
  - `Запись недопустимого адреса в РА ОЗУ. Адрес, записываемый в РА ОЗУ, превышает объем памяти ОЗУ. Выполнение такта прерывается.`
  - `Запись неопределенных данных в РА ОЗУ. Вы пытаетесь произвести запись в регистр адреса ОЗУ, но на шину адреса/данных ничего не выставлено.Разрешите выходы ОУ или РГК. Выполнение такта прерывается.`
  - `Вы запретили выдачу адреса на выходную шину адреса, поэтому невозможна выборка следующй микрокоманды. Разрешите выдачу адреса. Выполнение такта прерывается.`
  - `Ошибка адреса`
  - `Подача неопределенных данных на входы ПНА. Вы пытаетесь перейти по адресу из преобразователя начального адреса, но на шину адреса/данных ничего не выставлено.Выполните чтение из ОЗУ или разрешите выходы ОУ или РГК. Выполнение такта прерывается.`
  - `Подача неопределенных данных на входы ПНА. Вы пытаетесь перейти по адресу из преобразователя начального адреса, но в буферный регистр ПНА не было произведено ни одной записи. Выполните чтение из ОЗУ или разрешите выходы ОУ или РГК в одной из предыдущих микрокоманд. Выполнение такта прерывается.`
  - `Подача неопределенных данных на входы ПА. Вы пытаетесь перейти по адресу из преобразователя адреса, но на шину адреса/данных ничего не выставлено.Выполните чтение из ОЗУ или разрешите выходы ОУ или РГК. Выполнение такта прерывается.`
  - `Z`
  - `ZZZZZZZZZZZZZZZZ`
  - `До выполнения микрокоманды `
  - `После выполнения микрокоманды `

```c
__int16 __fastcall Model(Controls::TControl **this, int a2)
{
  Controls::TControl **v2; // ebx
  int v3; // edx
  __int16 v4; // si
  unsigned int v10; // eax
  unsigned int v11; // eax
  unsigned int v22; // eax
  int v23; // kr00_4
  int v24; // eax
  unsigned int v29; // eax
  unsigned int v36; // eax
  int v37; // kr08_4
  unsigned int v38; // eax
  int v39; // eax
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-Ch] [ebp-168h] BYREF
  void *v42; // [esp-8h] [ebp-164h]
  int *v43; // [esp-4h] [ebp-160h]
  void *v44; // [esp+0h] [ebp-15Ch]
  int v45[8]; // [esp+Ch] [ebp-150h] BYREF
  int v46; // [esp+2Ch] [ebp-130h] BYREF
  void *v47; // [esp+30h] [ebp-12Ch] BYREF
  int v48; // [esp+34h] [ebp-128h] BYREF
  void *v49; // [esp+38h] [ebp-124h] BYREF
  int v50; // [esp+3Ch] [ebp-120h] BYREF
  int v51[8]; // [esp+40h] [ebp-11Ch] BYREF
  int v52; // [esp+60h] [ebp-FCh] BYREF
  int v53; // [esp+64h] [ebp-F8h] BYREF
  int v54; // [esp+68h] [ebp-F4h] BYREF
  int v55; // [esp+6Ch] [ebp-F0h] BYREF
  int v56; // [esp+70h] [ebp-ECh] BYREF
  int v57; // [esp+74h] [ebp-E8h] BYREF
  int v58; // [esp+78h] [ebp-E4h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v59; // [esp+7Ch] [ebp-E0h] BYREF
  int v60; // [esp+80h] [ebp-DCh] BYREF
  int v61; // [esp+84h] [ebp-D8h] BYREF
  int v62; // [esp+88h] [ebp-D4h] BYREF
  int v63[8]; // [esp+8Ch] [ebp-D0h] BYREF
  int v64; // [esp+ACh] [ebp-B0h] BYREF
  int v65; // [esp+B0h] [ebp-ACh] BYREF
  int v66; // [esp+B4h] [ebp-A8h] BYREF
  int v67; // [esp+B8h] [ebp-A4h] BYREF
  int v68; // [esp+BCh] [ebp-A0h] BYREF
  int v69; // [esp+C0h] [ebp-9Ch] BYREF
  int v70; // [esp+C4h] [ebp-98h] BYREF
  int v71; // [esp+C8h] [ebp-94h] BYREF
  _DWORD v72[15]; // [esp+CCh] [ebp-90h] BYREF
  char v73; // [esp+109h] [ebp-53h]
  bool v74; // [esp+10Ah] [ebp-52h]
  bool v75; // [esp+10Bh] [ebp-51h]
  unsigned __int8 v76; // [esp+10Ch] [ebp-50h]
  unsigned __int8 v77; // [esp+10Dh] [ebp-4Fh]
  bool v78; // [esp+10Eh] [ebp-4Eh]
  bool v79; // [esp+10Fh] [ebp-4Dh]
  char v80; // [esp+110h] [ebp-4Ch]
  char v81; // [esp+111h] [ebp-4Bh]
  char v82; // [esp+112h] [ebp-4Ah]
  unsigned __int8 v83; // [esp+113h] [ebp-49h]
  char v84; // [esp+114h] [ebp-48h]
  char v85; // [esp+115h] [ebp-47h]
  char v86; // [esp+116h] [ebp-46h]
  unsigned __int8 v87; // [esp+117h] [ebp-45h]
  unsigned __int8 v88; // [esp+118h] [ebp-44h]
  unsigned __int8 v89; // [esp+119h] [ebp-43h]
  unsigned __int8 v90; // [esp+11Ah] [ebp-42h]
  char v91; // [esp+11Bh] [ebp-41h]
  unsigned __int8 v92; // [esp+11Ch] [ebp-40h]
  unsigned __int8 v93; // [esp+11Dh] [ebp-3Fh]
  __int16 v94; // [esp+11Eh] [ebp-3Eh]
  __int16 v95; // [esp+120h] [ebp-3Ch]
  __int16 v96; // [esp+122h] [ebp-3Ah]
  __int16 v97; // [esp+124h] [ebp-38h]
  __int16 v98; // [esp+128h] [ebp-34h]
  __int16 v99; // [esp+12Ah] [ebp-32h]
  __int16 v100; // [esp+12Ch] [ebp-30h]
  unsigned __int16 v101; // [esp+12Eh] [ebp-2Eh]
  __int16 v102; // [esp+130h] [ebp-2Ch]
  __int16 v103; // [esp+132h] [ebp-2Ah]
  __int16 v104; // [esp+134h] [ebp-28h]
  __int16 v105; // [esp+136h] [ebp-26h]
  __int16 v106; // [esp+13Ah] [ebp-22h]
  unsigned __int16 v107; // [esp+13Ch] [ebp-20h]
  bool v108; // [esp+13Eh] [ebp-1Eh]
  unsigned __int8 v109; // [esp+13Fh] [ebp-1Dh]
  __int16 v110; // [esp+140h] [ebp-1Ch]
  int v111; // [esp+142h] [ebp-1Ah]
  char v112; // [esp+147h] [ebp-15h]
  __int16 v113; // [esp+148h] [ebp-14h]
  char v114; // [esp+14Bh] [ebp-11h]
  char v115[8]; // [esp+14Ch] [ebp-10h] BYREF
  int v116; // [esp+154h] [ebp-8h]
  Controls::TControl **v117; // [esp+158h] [ebp-4h] BYREF
  int savedregs; // [esp+15Ch] [ebp+0h] BYREF

  v116 = a2;
  v117 = this;
  v2 = (Controls::TControl **)&v117;
  v43 = &savedregs;
  v42 = &loc_48094B;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  *((_BYTE *)this + 1566) = 0;
  v73 = 0;
  v106 = -1;
  v97 = -1;
  Controls::TControl::GetText(v117[323]);
  v4 = ((int (__fastcall *)(_DWORD, int))v117[779])(v72[14], v3);
  v103 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 2);
  v93 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 3);
  v92 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 4);
  v112 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 5);
  v114 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 6);
  v91 = ((unsigned int)Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 7) >> 1) & 3;
  v90 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 8);
  v89 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 9);
  v88 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 10);
  v104 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 12);
  v87 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 13);
  v86 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 14);
  v85 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 15);
  v84 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 16);
  v83 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 17);
  v82 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 18);
  v81 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[364], v4, 19);
  v113 = v88 | (2 * v89) | (4 * v90);
  if ( !(unsigned __int8)sub_47E8CC(&savedregs) )
  {
    if ( v113 == 3 )
    {
      if ( !*((_BYTE *)v117 + 1562) )
      {
        TFormPerforator000000_MenuProgramResetClick((Controls::TControl *)v117);
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "Чтение по неопределенному адресу ОЗУ. Заполните регистр адреса ОЗУ. Выполнение такта прерывается.", "Двусмысленная ситуация", 0x10u);
        goto LABEL_270;
      }
      v100 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(v117[243], *((__int16 *)v117 + 780), 2);
      v73 = 1;
      v97 = *((_WORD *)v117 + 780);
    }
    v102 = v103 & 7;
    v101 = ((unsigned int)v103 >> 6) & 7;
    v103 = ((unsigned int)v103 >> 3) & 7;
    Controls::TControl::GetText(v117[326]);
    v107 = ((int (__fastcall *)(_DWORD))v117[778])(v72[13]);
    _CF = (unsigned __int16)(v102 - 5) < 3u;
    _OF = __OFSUB__(v102 - 5, 3);
    _ZF = v102 == 8;
    _SF = (__int16)(v102 - 8) < 0;
    if ( (unsigned __int16)(v102 - 5) < 3u )
    {
      if ( !v114 )
      {
        TFormPerforator000000_MenuProgramResetClick((Controls::TControl *)v117);
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "В качестве одно из источников операндов вы определили шину адреса/данныхи одновременно выдаете на шину результат операции ОУ (^OE=0), то есть вы замкнули выходы ОУ на входы ОУ. Запретите выходы ОУ. Выполнение такта прерывается.", "Зачем вам это нужно?", 0x10u);
        goto LABEL_270;
      }
      _CF = 0;
      _OF = 0;
      _ZF = v73 == 0;
      _SF = v73 < 0;
      if ( !v73 )
      {
        TFormPerforator000000_MenuProgramResetClick((Controls::TControl *)v117);
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "В качестве одно из источников операндов вы определили шину адреса/данных,но на шину ничего не выставлено. Попробуйте одновременно выполнять чтение ОЗУ или разрешите выходы регистра команд. Выполнение такта прерывается.", "Двусмысленная ситуация", 0x10u);
        goto LABEL_270;
      }
    }
    switch ( v102 )
    {
      case 0:
        Controls::TControl::GetText(v117[v93 + 428]);
        HIWORD(v111) = ((int (__fastcall *)(_DWORD))v117[778])(v72[12]);
        LOWORD(v111) = v107;
        _CF = 0;
        _OF = 0;
        _ZF = 1;
        _SF = 0;
        v95 = *((_WORD *)v117 + v93 + 788);
        v94 = *((_WORD *)v117 + 785);
        break;
      case 1:
        Controls::TControl::GetText(v117[v93 + 428]);
        HIWORD(v111) = ((int (__fastcall *)(_DWORD))v117[778])(v72[11]);
        Controls::TControl::GetText(v117[v92 + 428]);
        LOWORD(v111) = ((int (__fastcall *)(_DWORD))v117[778])(v72[10]);
        v95 = *((_WORD *)v117 + v93 + 788);
        _CF = 0;
        _OF = 0;
        _ZF = 1;
        _SF = 0;
        v94 = *((_WORD *)v117 + v92 + 788);
        break;
      case 2:
        v111 = v107;
        v95 = -1;
        v94 = *((_WORD *)v117 + 785);
        break;
      case 3:
        HIWORD(v111) = 0;
        Controls::TControl::GetText(v117[v92 + 428]);
        LOWORD(v111) = ((int (__fastcall *)(_DWORD))v117[778])(v72[9]);
        v95 = -1;
        _CF = 0;
        _OF = 0;
        _ZF = 1;
        _SF = 0;
        v94 = *((_WORD *)v117 + v92 + 788);
        break;
      case 4:
        HIWORD(v111) = 0;
        Controls::TControl::GetText(v117[v93 + 428]);
        LOWORD(v111) = ((int (__fastcall *)(_DWORD))v117[778])(v72[8]);
        v95 = -1;
        _CF = 0;
        _OF = 0;
        _ZF = 1;
        _SF = 0;
        v94 = *((_WORD *)v117 + v93 + 788);
        break;
      case 5:
        HIWORD(v111) = v100;
        Controls::TControl::GetText(v117[v93 + 428]);
        LOWORD(v111) = ((int (__fastcall *)(_DWORD))v117[778])(v72[7]);
        v95 = v97;
        _CF = 0;
        _OF = 0;
        _ZF = 1;
        _SF = 0;
        v94 = *((_WORD *)v117 + v93 + 788);
        break;
      case 6:
        HIWORD(v111) = v100;
        LOWORD(v111) = v107;
        v95 = v97;
        v94 = *((_WORD *)v117 + 785);
        break;
      case 7:
        HIWORD(v111) = v100;
        LOWORD(v111) = 0;
        v95 = v97;
        v94 = -1;
        break;
      default:
        break;
    }
    v109 = 0;
    v108 = 0;
    switch ( v103 )
    {
      case 0:
        HIWORD(ExceptionList) = v103;
        LOWORD(ExceptionList) = (unsigned __int16)&v117;
        __asm { pushfw }
        v110 = v111 + (v112 != 0) + HIWORD(v111);
        v109 = __CFADD__(v112 != 0, HIWORD(v111)) | __CFADD__((_WORD)v111, (v112 != 0) + HIWORD(v111));
        v108 = __OFADD__(v112 != 0, HIWORD(v111)) | __OFADD__((_WORD)v111, (v112 != 0) + HIWORD(v111));
        __asm { popfw }
        LOWORD(v2) = (unsigned __int16)&v117;
        break;
      case 1:
        HIWORD(ExceptionList) = v103;
        LOWORD(ExceptionList) = (unsigned __int16)&v117;
        __asm { pushfw }
        v110 = v111 - ((v112 == 0) + HIWORD(v111));
        v109 = (unsigned __int16)v111 < (unsigned __int16)((v112 == 0) + HIWORD(v111));
        v108 = __OFSUB__((_WORD)v111, (v112 == 0) + HIWORD(v111));
        __asm { popfw }
        LOWORD(v2) = (unsigned __int16)&v117;
        break;
      case 2:
        HIWORD(ExceptionList) = v103;
        LOWORD(ExceptionList) = (unsigned __int16)&v117;
        __asm { pushfw }
        v110 = HIWORD(v111) - ((v112 == 0) + (_WORD)v111);
        v109 = HIWORD(v111) < (unsigned __int16)((v112 == 0) + (_WORD)v111);
        v108 = __OFSUB__(HIWORD(v111), (v112 == 0) + (_WORD)v111);
        __asm { popfw }
        LOWORD(v2) = (unsigned __int16)&v117;
        break;
      case 3:
        v110 = v111 | HIWORD(v111);
        break;
      case 4:
        v110 = v111 & HIWORD(v111);
        break;
      case 5:
        v110 = v111 & ~HIWORD(v111);
        break;
      case 6:
        v110 = v111 ^ HIWORD(v111);
        break;
      case 7:
        v110 = ~(v111 ^ HIWORD(v111));
        break;
      default:
        break;
    }
    v10 = (unsigned int)v110 >> 15;
    v78 = v110 < 0;
    v79 = v110 == 0;
    if ( !v114 )
    {
      if ( v101 == 2 )
      {
        Controls::TControl::GetText(*((Controls::TControl **)*v2 + v93 + 428));
        v10 = (*((int (__fastcall **)(_DWORD))*v2 + 778))(v72[6]);
        v99 = v10;
      }
      else
      {
        v99 = v110;
      }
      v100 = v99;
      v73 = 1;
      if ( HIWORD(v111) == v110 || (_WORD)v111 == v110 )
      {
        if ( HIWORD(v111) == v110 && (_WORD)v111 == v110 )
        {
          if ( v95 < 0 )
            v97 = v94;
          else
            v97 = v95;
        }
        else if ( HIWORD(v111) == v110 )
        {
          v97 = v95;
        }
        else
        {
          v97 = v94;
        }
      }
      else
      {
        v97 = -1;
      }
    }
    LOWORD(v10) = v101;
    v11 = v10 - 4;
    _CF = (unsigned __int16)v11 < 2u;
    LOWORD(v11) = v11 - 2;
    if ( _CF )
    {
      v76 = v107 & 1;
      v77 = v110 & 1;
      _CF = v91 == 0;
      _OF = __OFSUB__(v91, 1);
      LOBYTE(v11) = v91 - 1;
      _ZF = v91 == 1;
      _SF = (char)(v91 - 1) < 0;
      if ( v91 )
      {
        if ( v91 == 1 )
        {
          __asm { pushfw }
          LOWORD(ExceptionList) = v11;
          v110 = __ROR2__(v110, 1);
          v107 = __ROR2__(v107, 1);
          __asm { popfw }
        }
        else
        {
          _OF = __OFSUB__((_BYTE)v11, 1);
          _ZF = v91 == 2;
          _SF = (char)(v91 - 2) < 0;
          if ( v91 == 2 )
          {
            __asm { pushfw }
            LOWORD(ExceptionList) = HIWORD(v11);
            LOWORD(v11) = v110;
            v22 = v11 << 16;
            LOWORD(v22) = v107;
            v23 = __ROR4__(v22, 1);
            v110 = HIWORD(v23);
            v107 = v23;
            __asm { popfw }
          }
          else
          {
            _OF = __OFSUB__(v91 - 2, 1);
            _ZF = v91 == 3;
            _SF = (char)(v91 - 3) < 0;
            if ( v91 == 3 )
            {
              __asm { pushfw }
              LOWORD(ExceptionList) = HIWORD(v11);
              LOWORD(v11) = v110;
              v24 = v11 << 16;
              LOWORD(v24) = v107;
              v110 = (unsigned int)(v24 >> 1) >> 16;
              v107 = v24 >> 1;
              __asm { popfw }
            }
          }
        }
      }
      else
      {
        __asm { pushfw }
        LOWORD(ExceptionList) = v11;
        v110 = (unsigned __int16)v110 >> 1;
        v107 >>= 1;
        __asm { popfw }
      }
      v74 = (v107 & 0x8000) != 0;
      v75 = v110 < 0;
    }
    if ( (unsigned __int16)(v101 - 6) < 2u )
    {
      v74 = (v107 & 0x8000) != 0;
      v29 = (unsigned int)v110 >> 15;
      v75 = v110 < 0;
      _CF = v91 == 0;
      _OF = __OFSUB__(v91, 1);
      LOBYTE(v29) = v91 - 1;
      _ZF = v91 == 1;
      _SF = (char)(v91 - 1) < 0;
      if ( v91 )
      {
        if ( v91 == 1 )
        {
          __asm { pushfw }
          LOWORD(ExceptionList) = v29;
          v110 = __ROL2__(v110, 1);
          v107 = __ROL2__(v107, 1);
          __asm { popfw }
        }
        else
        {
          _OF = __OFSUB__((_BYTE)v29, 1);
          _ZF = v91 == 2;
          _SF = (char)(v91 - 2) < 0;
          if ( v91 == 2 )
          {
            __asm { pushfw }
            LOWORD(ExceptionList) = HIWORD(v29);
            LOWORD(v29) = v110;
            v36 = v29 << 16;
            LOWORD(v36) = v107;
            v37 = __ROL4__(v36, 1);
            v110 = HIWORD(v37);
            v107 = v37;
            __asm { popfw }
          }
          else
          {
            _OF = __OFSUB__(v91 - 2, 1);
            _ZF = v91 == 3;
            _SF = (char)(v91 - 3) < 0;
            if ( v91 == 3 )
            {
              __asm { pushfw }
              LOWORD(ExceptionList) = HIWORD(v29);
              LOWORD(v29) = v110;
              v38 = v29 << 16;
              LOWORD(v38) = v107;
              v110 = v38 >> 15;
              v107 *= 2;
              __asm { popfw }
            }
          }
        }
      }
      else
      {
        v110 *= 2;
        v107 *= 2;
      }
      v76 = v107 & 1;
      v77 = v110 & 1;
    }
    if ( v113 == 4 || v113 == 6 )
    {
      *((_WORD *)*v2 + 780) = v100;
      *((_BYTE *)*v2 + 1562) = 1;
    }
    switch ( v113 )
    {
      case 0:
        TFormPerforator000000_MenuProgramResetClick(*v2);
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "Попытка одновременной записи результата операции ОУ в ячейку памяти ОЗУ и регистр адреса ОЗУ. Измените режим работы ОЗУ. Выполнение такта прерывается.", "Некорректная ситуация", 0x10u);
        break;
      case 1:
        if ( v73 )
        {
          if ( *((_BYTE *)*v2 + 1562) )
            goto LABEL_80;
          TFormPerforator000000_MenuProgramResetClick(*v2);
          Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "Запись по неопределенному адресу ОЗУ. Сначала заполните регистр адреса ОЗУ. Выполнение такта прерывается.", "Двусмысленная ситуация", 0x10u);
        }
        else
        {
          TFormPerforator000000_MenuProgramResetClick(*v2);
          Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "Запись неопределенных данных в ОЗУ. Вы пытаетесь произвести запись в ячейку ОЗУ, но на шину адреса/данных ничего не выставлено.Разрешите выходы ОУ или РГК. Выполнение такта прерывается.", "Двусмысленная ситуация", 0x10u);
        }
        break;
      case 2:
        TFormPerforator000000_MenuProgramResetClick(*v2);
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "Попытка одновременной записи результата операции ОУ в регистр адреса ОЗУ и чтения ячейки ОЗУ. Измените режим работы ОЗУ. Выполнение такта прерывается.", "Некорректная ситуация", 0x10u);
        break;
      case 4:
      case 6:
        if ( v73 )
        {
          if ( *((__int16 *)*v2 + 780) <= 255 )
            goto LABEL_80;
          TFormPerforator000000_MenuProgramResetClick(*v2);
          Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "Запись недопустимого адреса в РА ОЗУ. Адрес, записываемый в РА ОЗУ, превышает объем памяти ОЗУ. Выполнение такта прерывается.", "Некорректная ситуация", 0x10u);
        }
        else
        {
          TFormPerforator000000_MenuProgramResetClick(*v2);
          Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "Запись неопределенных данных в РА ОЗУ. Вы пытаетесь произвести запись в регистр адреса ОЗУ, но на шину адреса/данных ничего не выставлено.Разрешите выходы ОУ или РГК. Выполнение такта прерывается.", "Двусмысленная ситуация", 0x10u);
        }
        break;
      default:
LABEL_80:
        if ( v84 == 1 )
        {
          v80 = 1;
        }
        else
        {
          if ( *((_BYTE *)*v2 + 1563) )
          {
            if ( v86 )
            {
              switch ( v86 )
              {
                case 1:
                  Controls::TControl::GetText(*((Controls::TControl **)*v2 + 329));
                  v80 = sub_46EE5C(v72[4]);
                  break;
                case 2:
                  Controls::TControl::GetText(*((Controls::TControl **)*v2 + 330));
                  v80 = sub_46EE5C(v72[3]);
                  break;
                case 3:
                  Controls::TControl::GetText(*((Controls::TControl **)*v2 + 331));
                  v80 = sub_46EE5C(v72[2]);
                  break;
              }
            }
            else
            {
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 328));
              v80 = sub_46EE5C(v72[5]);
            }
          }
          else if ( v86 )
          {
            switch ( v86 )
            {
              case 1:
                v80 = v78;
                break;
              case 2:
                v80 = v108;
                break;
              case 3:
                v80 = v109;
                break;
            }
          }
          else
          {
            v80 = v79;
          }
          if ( !v85 )
            v80 = v80 == 0;
        }
        if ( v82 )
        {
          Controls::TControl::GetText(*((Controls::TControl **)*v2 + 317));
          v98 = (*((int (__fastcall **)(_DWORD))*v2 + 779))(v72[1]);
        }
        else
        {
          v98 = v104;
        }
        if ( v81 == 1 )
        {
          TFormPerforator000000_MenuProgramResetClick(*v2);
          Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "Вы запретили выдачу адреса на выходную шину адреса, поэтому невозможна выборка следующй микрокоманды. Разрешите выдачу адреса. Выполнение такта прерывается.", "Ошибка адреса", 0x10u);
        }
        else if ( (v87 == 8 && v98 || v87 == 10 && v80 == 1 || v87 == 13 && !v80 || v87 == 15 && !v80 && v98)
               && !*((_BYTE *)*v2 + 1540) )
        {
          sub_47E4A4(&savedregs);
        }
        else
        {
          Controls::TControl::GetText(*((Controls::TControl **)*v2 + 316));
          v105 = (*((int (__fastcall **)(_DWORD))*v2 + 779))(v72[0]);
          switch ( v87 )
          {
            case 0u:
              sub_47DA28(*v2);
              sub_47E5A0(&savedregs);
              sub_47DF48(&savedregs);
              v105 = 0;
              sub_47E384(&savedregs);
              goto LABEL_208;
            case 1u:
              if ( v80 == 1 )
              {
                if ( (unsigned __int8)sub_47E89C(&savedregs) )
                  goto LABEL_270;
                goto LABEL_146;
              }
              if ( (unsigned __int8)sub_47E89C(&savedregs) )
                goto LABEL_270;
              goto LABEL_207;
            case 2u:
              if ( *((_BYTE *)*v2 + 1563) )
              {
                if ( !*((_BYTE *)*v2 + 1558) )
                  goto LABEL_128;
                v104 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(
                         *((_DWORD *)*v2 + 244),
                         (unsigned __int8)HIBYTE(*((_WORD *)*v2 + 778)),
                         2);
              }
              else
              {
                if ( !v73 )
                {
                  TFormPerforator000000_MenuProgramResetClick(*v2);
                  Forms::TApplication::MessageBox(
                    *(Forms::TApplication **)off_48A430[0],
                    "Подача неопределенных данных на входы ПНА. Вы пытаетесь перейти по адресу из преобразователя начального адреса, но на шину адреса/данных ничего не выставлено.Выполните чтение из ОЗУ или разрешите выходы ОУ или РГК. Выполнение такта прерывается.",
                    "Двусмысленная ситуация",
                    0x10u);
                  goto LABEL_270;
                }
                v104 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(*((_DWORD *)*v2 + 244), HIBYTE(v100), 2);
              }
              if ( (unsigned __int8)sub_47E89C(&savedregs) )
                goto LABEL_270;
              v105 = v104;
              sub_47E3E4(&savedregs);
              goto LABEL_208;
            case 3u:
              if ( v80 == 1 )
              {
                if ( (unsigned __int8)sub_47E89C(&savedregs) )
                  goto LABEL_270;
                v105 = v104;
              }
              else if ( (unsigned __int8)sub_47E89C(&savedregs) )
              {
                goto LABEL_270;
              }
              goto LABEL_207;
            case 4u:
              if ( (unsigned __int8)sub_47E89C(&savedregs) )
                goto LABEL_270;
              if ( v80 == 1 )
              {
                v98 = v104;
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 317), 0xFFFF);
              }
              sub_47E03C(&savedregs);
              sub_47E384(&savedregs);
              goto LABEL_208;
            case 5u:
              if ( v80 == 1 )
              {
                if ( (unsigned __int8)sub_47E89C(&savedregs) )
                  goto LABEL_270;
LABEL_146:
                sub_47E03C(&savedregs);
                v105 = v104;
              }
              else
              {
                if ( (unsigned __int8)sub_47E89C(&savedregs) )
                  goto LABEL_270;
                sub_47E03C(&savedregs);
                v105 = v98;
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 317), 65280);
              }
              goto LABEL_207;
            case 6u:
              if ( *((_BYTE *)*v2 + 1563) )
              {
                if ( !*((_BYTE *)*v2 + 1558) )
                {
LABEL_128:
                  TFormPerforator000000_MenuProgramResetClick(*v2);
                  Forms::TApplication::MessageBox(
                    *(Forms::TApplication **)off_48A430[0],
                    "Подача неопределенных данных на входы ПНА. Вы пытаетесь перейти по адресу из преобразователя начального адреса, но в буферный регистр ПНА не было произведено ни одной записи. Выполните чтение из ОЗУ или разрешите выходы ОУ или РГК в одной из предыдущих микрокоманд. Выполнение такта прерывается.",
                    "Двусмысленная ситуация",
                    0x10u);
                  goto LABEL_270;
                }
                v104 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(
                         *((_DWORD *)*v2 + 245),
                         (unsigned __int8)*((_WORD *)*v2 + 778),
                         2);
              }
              else
              {
                if ( !v73 )
                {
                  TFormPerforator000000_MenuProgramResetClick(*v2);
                  Forms::TApplication::MessageBox(
                    *(Forms::TApplication **)off_48A430[0],
                    "Подача неопределенных данных на входы ПА. Вы пытаетесь перейти по адресу из преобразователя адреса, но на шину адреса/данных ничего не выставлено.Выполните чтение из ОЗУ или разрешите выходы ОУ или РГК. Выполнение такта прерывается.",
                    "Двусмысленная ситуация",
                    0x10u);
                  goto LABEL_270;
                }
                v104 = Reqmulti::TMultipartContentParser::ParseMultipartHeaders(
                         *((_DWORD *)*v2 + 245),
                         (unsigned __int8)v100,
                         2);
              }
              if ( v80 == 1 )
              {
                if ( (unsigned __int8)sub_47E89C(&savedregs) )
                  goto LABEL_270;
                v105 = v104;
              }
              else if ( (unsigned __int8)sub_47E89C(&savedregs) )
              {
                goto LABEL_270;
              }
              sub_47E444(&savedregs);
              goto LABEL_208;
            case 7u:
              if ( v80 == 1 )
              {
                if ( (unsigned __int8)sub_47E89C(&savedregs) )
                  goto LABEL_270;
                v105 = v104;
              }
              else
              {
                if ( (unsigned __int8)sub_47E89C(&savedregs) )
                  goto LABEL_270;
                v105 = v98;
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 317), 65280);
              }
              goto LABEL_207;
            case 8u:
              if ( v98 )
              {
                ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)&savedregs;
                sub_47E1B0(&savedregs);
                if ( (unsigned __int8)sub_47E89C(ExceptionList) )
                  goto LABEL_270;
                v105 = sub_47E1B0(&savedregs);
                sub_47E358(&savedregs);
                --v98;
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 317), 0xFFFF);
                goto LABEL_207;
              }
              if ( (unsigned __int8)sub_47E89C(&savedregs) )
                goto LABEL_270;
              goto LABEL_206;
            case 9u:
              if ( v98 )
              {
                if ( (unsigned __int8)sub_47E89C(&savedregs) )
                  goto LABEL_270;
                v105 = v104;
                --v98;
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 317), 0xFFFF);
              }
              else if ( (unsigned __int8)sub_47E89C(&savedregs) )
              {
                goto LABEL_270;
              }
              goto LABEL_207;
            case 0xAu:
              if ( v80 == 1 )
              {
                ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)&savedregs;
                sub_47E1B0(&savedregs);
                if ( (unsigned __int8)sub_47E89C(ExceptionList) )
                  goto LABEL_270;
                v105 = sub_47E21C(&savedregs);
              }
              else if ( (unsigned __int8)sub_47E89C(&savedregs) )
              {
                goto LABEL_270;
              }
              goto LABEL_207;
            case 0xBu:
              if ( v80 == 1 )
              {
                if ( (unsigned __int8)sub_47E89C(&savedregs) )
                  goto LABEL_270;
                v105 = v104;
                sub_47E21C(&savedregs);
              }
              else if ( (unsigned __int8)sub_47E89C(&savedregs) )
              {
                goto LABEL_270;
              }
              goto LABEL_207;
            case 0xCu:
              if ( (unsigned __int8)sub_47E89C(&savedregs) )
                goto LABEL_270;
              v98 = v104;
              Controls::TControl::SetColor(*((_DWORD *)*v2 + 317), 0xFFFF);
              sub_47E384(&savedregs);
              goto LABEL_208;
            case 0xDu:
              if ( v80 == 1 )
              {
                if ( (unsigned __int8)sub_47E89C(&savedregs) )
                  goto LABEL_270;
                goto LABEL_206;
              }
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)&savedregs;
              sub_47E1B0(&savedregs);
              if ( (unsigned __int8)sub_47E89C(ExceptionList) )
                goto LABEL_270;
              v105 = sub_47E1B0(&savedregs);
              sub_47E358(&savedregs);
              goto LABEL_207;
            case 0xEu:
              if ( !(unsigned __int8)sub_47E89C(&savedregs) )
                goto LABEL_207;
              goto LABEL_270;
            case 0xFu:
              if ( v98 )
              {
                if ( v80 == 1 )
                {
                  if ( (unsigned __int8)sub_47E89C(&savedregs) )
                    goto LABEL_270;
                  sub_47E21C(&savedregs);
                }
                else
                {
                  ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)&savedregs;
                  sub_47E1B0(&savedregs);
                  if ( (unsigned __int8)sub_47E89C(ExceptionList) )
                    goto LABEL_270;
                  v105 = sub_47E1B0(&savedregs);
                  sub_47E358(&savedregs);
                }
                --v98;
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 317), 0xFFFF);
              }
              else
              {
                if ( v80 == 1 )
                {
                  if ( (unsigned __int8)sub_47E89C(&savedregs) )
                    goto LABEL_270;
                }
                else
                {
                  if ( (unsigned __int8)sub_47E89C(&savedregs) )
                    goto LABEL_270;
                  v105 = v104;
                }
LABEL_206:
                sub_47E21C(&savedregs);
              }
LABEL_207:
              sub_47E384(&savedregs);
LABEL_208:
              if ( v113 == 1 )
                sub_473244(*((Stdctrls::TCustomEdit **)*v2 + 243), *((__int16 *)*v2 + 780), 2, v100);
              if ( v82 )
              {
                (*((void (__fastcall **)(_DWORD, int *))*v2 + 780))(v98, &v70);
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 317), v70);
              }
              else
              {
                (*((void (__fastcall **)(_DWORD, int *))*v2 + 780))(v104, &v71);
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 317), v71);
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 317), 0xFFFF);
              }
              (*((void (__fastcall **)(_DWORD, int *))*v2 + 780))(v105, &v69);
              Controls::TControl::SetText(*((Controls::TControl **)*v2 + 323), v69);
              (*((void (__fastcall **)(int, int *))*v2 + 780))(v83 + v105, &v68);
              Controls::TControl::SetText(*((Controls::TControl **)*v2 + 316), v68);
              if ( v73 )
              {
                *((_WORD *)*v2 + 778) = v100;
                *((_WORD *)*v2 + 786) = v97;
                *((_BYTE *)*v2 + 1558) = 1;
              }
              else
              {
                *((_BYTE *)*v2 + 1558) = 0;
              }
              sub_46EFA0(v109, 1, &v67, v44, v43, v42);
              Controls::TControl::SetText(*((Controls::TControl **)*v2 + 331), v67);
              sub_46EFA0(v108, 1, &v66, v44, v43, v42);
              Controls::TControl::SetText(*((Controls::TControl **)*v2 + 330), v66);
              sub_46EFA0(v78, 1, &v65, v44, v43, v42);
              Controls::TControl::SetText(*((Controls::TControl **)*v2 + 329), v65);
              sub_46EFA0(v79, 1, &v64, v44, v43, v42);
              Controls::TControl::SetText(*((Controls::TControl **)*v2 + 328), v64);
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 331));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v63[7];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 347));
              System::__linkproc__ LStrCmp(ExceptionList, v63[6]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 331), 0xFFFF);
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 330));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v63[5];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 346));
              System::__linkproc__ LStrCmp(ExceptionList, v63[4]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 330), 0xFFFF);
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 329));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v63[3];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 345));
              System::__linkproc__ LStrCmp(ExceptionList, v63[2]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 329), 0xFFFF);
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 328));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v63[1];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 344));
              System::__linkproc__ LStrCmp(ExceptionList, v63[0]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 328), 0xFFFF);
              switch ( v102 )
              {
                case 0:
                  Controls::TControl::SetColor(*((_DWORD *)*v2 + v93 + 428), 65280);
                  Controls::TControl::SetColor(*((_DWORD *)*v2 + 326), 65280);
                  break;
                case 1:
                  Controls::TControl::SetColor(*((_DWORD *)*v2 + v93 + 428), 65280);
                  Controls::TControl::SetColor(*((_DWORD *)*v2 + v92 + 428), 65280);
                  break;
                case 2:
                case 6:
                  Controls::TControl::SetColor(*((_DWORD *)*v2 + 326), 65280);
                  break;
                case 3:
                  Controls::TControl::SetColor(*((_DWORD *)*v2 + v92 + 428), 65280);
                  break;
                case 4:
                case 5:
                  Controls::TControl::SetColor(*((_DWORD *)*v2 + v93 + 428), 65280);
                  break;
                default:
                  break;
              }
              if ( HIWORD(v111) == v110 || (_WORD)v111 == v110 )
              {
                if ( HIWORD(v111) == v110 && (_WORD)v111 == v110 )
                {
                  if ( v95 < 0 )
                    v96 = v94;
                  else
                    v96 = v95;
                }
                else if ( HIWORD(v111) == v110 )
                {
                  v96 = v95;
                }
                else
                {
                  v96 = v94;
                }
              }
              else
              {
                v96 = -1;
              }
              switch ( v101 )
              {
                case 0u:
                  (*((void (__fastcall **)(_DWORD, int *))*v2 + 781))(v110, &v62);
                  Controls::TControl::SetText(*((Controls::TControl **)*v2 + 326), v62);
                  Controls::TControl::SetColor(*((_DWORD *)*v2 + 326), 0xFFFF);
                  *((_WORD *)*v2 + 785) = v96;
                  break;
                case 2u:
                case 3u:
                case 5u:
                case 7u:
                  (*((void (__fastcall **)(_DWORD, int *))*v2 + 781))(v110, &v61);
                  Controls::TControl::SetText(*((Controls::TControl **)*v2 + v92 + 428), v61);
                  Controls::TControl::SetColor(*((_DWORD *)*v2 + v92 + 428), 0xFFFF);
                  *((_WORD *)*v2 + v92 + 788) = v96;
                  break;
                case 4u:
                case 6u:
                  (*((void (__fastcall **)(_DWORD, int *))*v2 + 781))(v110, &v60);
                  Controls::TControl::SetText(*((Controls::TControl **)*v2 + v92 + 428), v60);
                  Controls::TControl::SetColor(*((_DWORD *)*v2 + v92 + 428), 0xFFFF);
                  *((_WORD *)*v2 + v92 + 788) = v96;
                  Controls::TControl::GetText(*((Controls::TControl **)*v2 + 326));
                  ExceptionList = v59;
                  (*((void (__fastcall **)(_DWORD, int *))*v2 + 781))((__int16)v107, &v58);
                  System::__linkproc__ LStrCmp(ExceptionList, v58);
                  if ( !_ZF )
                    *((_WORD *)*v2 + 785) = -1;
                  (*((void (__fastcall **)(_DWORD, int *))*v2 + 781))((__int16)v107, &v57);
                  Controls::TControl::SetText(*((Controls::TControl **)*v2 + 326), v57);
                  Controls::TControl::SetColor(*((_DWORD *)*v2 + 326), 0xFFFF);
                  break;
                default:
                  break;
              }
              if ( v101 >= 4u )
              {
                sub_46EFA0(v76, 1, &v56, v44, v43, v42);
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 334), v56);
                sub_46EFA0(v77, 1, &v55, v44, v43, v42);
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 332), v55);
                sub_46EFA0(v74, 1, &v54, v44, v43, v42);
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 335), v54);
                sub_46EFA0(v75, 1, &v53, v44, v43, v42);
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 333), v53);
              }
              else
              {
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 334), (const int)"Z");
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 332), (const int)"Z");
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 335), (const int)"Z");
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 333), (const int)"Z");
              }
              if ( v114 )
              {
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 327), (const int)"ZZZZZZZZZZZZZZZZ");
              }
              else
              {
                (*((void (__fastcall **)(_DWORD, int *))*v2 + 781))(v99, &v52);
                Controls::TControl::SetText(*((Controls::TControl **)*v2 + 327), v52);
              }
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 335));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v51[7];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 351));
              System::__linkproc__ LStrCmp(ExceptionList, v51[6]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 335), 0xFFFF);
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 334));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v51[5];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 350));
              System::__linkproc__ LStrCmp(ExceptionList, v51[4]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 334), 0xFFFF);
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 333));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v51[3];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 349));
              System::__linkproc__ LStrCmp(ExceptionList, v51[2]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 333), 0xFFFF);
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 332));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v51[1];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 348));
              System::__linkproc__ LStrCmp(ExceptionList, v51[0]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 332), 0xFFFF);
              sub_473060(&v49);
              System::__linkproc__ LStrCat3((int)&v50, "До выполнения микрокоманды ", v49);
              Controls::TControl::SetText(*((Controls::TControl **)*v2 + 336), v50);
              sub_473060(&v47);
              System::__linkproc__ LStrCat3((int)&v48, "После выполнения микрокоманды ", v47);
              Controls::TControl::SetText(*((Controls::TControl **)*v2 + 337), v48);
              v39 = *(_DWORD *)(*((_DWORD *)*v2 + 364) + 544);
              (*(void (__fastcall **)(int, _DWORD, int *))(*(_DWORD *)v39 + 12))(v39, v4, &v46);
              Controls::TControl::SetText(*((Controls::TControl **)*v2 + 363), v46);
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 319));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v45[7];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 355));
              System::__linkproc__ LStrCmp(ExceptionList, v45[6]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 319), 0xFFFF);
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 320));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v45[5];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 356));
              System::__linkproc__ LStrCmp(ExceptionList, v45[4]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 320), 0xFFFF);
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 321));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v45[3];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 357));
              System::__linkproc__ LStrCmp(ExceptionList, v45[2]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 321), 0xFFFF);
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 322));
              ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v45[1];
              Controls::TControl::GetText(*((Controls::TControl **)*v2 + 358));
              System::__linkproc__ LStrCmp(ExceptionList, v45[0]);
              if ( !_ZF )
                Controls::TControl::SetColor(*((_DWORD *)*v2 + 322), 0xFFFF);
              sub_473588(*((Controls::TWinControl **)*v2 + 364));
              sub_4738D4(*((Controls::TWinControl **)*v2 + 364));
              v106 = v87;
              *((_BYTE *)*v2 + 1566) = 1;
              break;
            default:
              goto LABEL_208;
          }
        }
        break;
    }
  }
LABEL_270:
  __writefsdword(0, (unsigned int)v42);
  v44 = &loc_480955;
  System::__linkproc__ LStrArrayClr(v45, 8);
  System::__linkproc__ LStrArrayClr(&v46, 5);
  System::__linkproc__ LStrArrayClr(v51, 8);
  System::__linkproc__ LStrArrayClr(&v52, 7);
  System::__linkproc__ LStrClr(&v59);
  System::__linkproc__ LStrArrayClr(&v60, 3);
  System::__linkproc__ LStrArrayClr(v63, 8);
  System::__linkproc__ LStrArrayClr(&v64, 8);
  System::__linkproc__ LStrArrayClr(v72, 15);
  System::__linkproc__ LStrArrayClr(v115, 2);
  return v106;
}
```

## `MenuCutClick` — `TFormPerforator000000` @ `0x48139c`

- Привязан: `FormPerforator000000/MainMenu1/N6/MenuCut` (TMenuItem) → `OnClick` — Caption: `&Вырезать`; ShortCut: `Ctrl+X`; Hint: `Вырезать выделенную часть микропрограммы в буфер`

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
  v5[1] = (unsigned int)&loc_481435;
  v5[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v5);
  v2 = *((Controls::TControl **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_472784(v2);
    if ( *((_DWORD *)this + 364) == *((_DWORD *)this + 136) )
    {
      sub_473E78(*((_DWORD *)this + 364), *((__int16 *)this + 1552), &v7);
      sub_482C1C((int)this, v7);
    }
  }
  v3 = *((Stdctrls::TCustomEdit **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v3, cls_StdCtrls_TEdit) )
  {
    Stdctrls::TCustomEdit::CutToClipboard(v3);
    sub_4825C8(this);
  }
  __writefsdword(0, v5[0]);
  v6 = (int *)&loc_48143C;
  return System::__linkproc__ LStrClr(&v7);
}
```

## `MenuCopyClick` — `TFormPerforator000000` @ `0x481444`

- Привязан: `FormPerforator000000/MainMenu1/N6/MenuCopy` (TMenuItem) → `OnClick` — Caption: `&Копировать`; ShortCut: `Ctrl+C`; Hint: `Копировать выделенную часть микропрограммы  в буфер`

```c
int __fastcall MenuCopyClick(Controls::TWinControl *this)
{
  int v2; // esi
  Stdctrls::TCustomEdit *v3; // esi
  int result; // eax

  v2 = *((_DWORD *)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
    sub_472520(v2);
  v3 = *((Stdctrls::TCustomEdit **)this + 136);
  result = System::__linkproc__ IsClass(v3, cls_StdCtrls_TEdit);
  if ( (_BYTE)result )
  {
    Stdctrls::TCustomEdit::CopyToClipboard(v3);
    return sub_4825C8(this);
  }
  return result;
}
```

## `MenuPasteClick` — `TFormPerforator000000` @ `0x481490`

- Привязан: `FormPerforator000000/MainMenu1/N6/MenuPaste` (TMenuItem) → `OnClick` — Caption: `Вст&авить`; ShortCut: `Ctrl+V`; Hint: `Вставить фрагмент микропрограммы из буфера`

```c
int __fastcall MenuPasteClick(Controls::TWinControl *this)
{
  Controls::TControl *v2; // esi
  __int16 v3; // ax
  Stdctrls::TCustomEdit *v4; // esi
  unsigned int v6[2]; // [esp-18h] [ebp-1Ch] BYREF
  int *v7; // [esp-10h] [ebp-14h]
  int v8; // [esp+0h] [ebp-4h] BYREF
  int savedregs; // [esp+4h] [ebp+0h] BYREF

  v8 = 0;
  v7 = &savedregs;
  v6[1] = (unsigned int)&loc_48153A;
  v6[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v6);
  v2 = *((Controls::TControl **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_472798(v2);
    if ( *((_DWORD *)this + 364) == *((_DWORD *)this + 136) )
    {
      v3 = sub_47357C(*((_DWORD *)this + 364));
      *((_WORD *)this + 1552) = v3;
      sub_473E78(*((_DWORD *)this + 364), v3, &v8);
      sub_482C1C((int)this, v8);
    }
  }
  v4 = *((Stdctrls::TCustomEdit **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v4, cls_StdCtrls_TEdit) )
  {
    Stdctrls::TCustomEdit::PasteFromClipboard(v4);
    sub_4825C8(this);
  }
  __writefsdword(0, v6[0]);
  v7 = (int *)&loc_481541;
  return System::__linkproc__ LStrClr(&v8);
}
```

## `MenuClearClick` — `TFormPerforator000000` @ `0x481548`

- Привязан: `FormPerforator000000/MainMenu1/N6/MenuClear` (TMenuItem) → `OnClick` — Caption: `&Очистить`; ShortCut: `Delete`; Hint: `Обнулить выделенную часть микропрограммы`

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
  v4[1] = (unsigned int)&loc_481608;
  v4[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v4);
  v2 = *((Controls::TControl **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_47209C(v2);
    if ( *((_DWORD *)this + 364) == *((_DWORD *)this + 136) )
    {
      sub_473E78(*((_DWORD *)this + 364), *((__int16 *)this + 1552), &v6);
      sub_482C1C((int)this, v6);
    }
  }
  if ( (unsigned __int8)System::__linkproc__ IsClass(*((_DWORD *)this + 136), cls_StdCtrls_TEdit) )
  {
    if ( !(*(int (__fastcall **)(_DWORD))(**((_DWORD **)this + 373) + 204))(*((_DWORD *)this + 373)) )
      (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + 373) + 216))(*((_DWORD *)this + 373), 1);
    Stdctrls::TCustomEdit::ClearSelection(*((Stdctrls::TCustomEdit **)this + 136));
    sub_4825C8(this);
  }
  __writefsdword(0, v4[0]);
  v5 = (int *)&loc_48160F;
  return System::__linkproc__ LStrClr(&v6);
}
```

## `MenuDelLineClick` — `TFormPerforator000000` @ `0x481614`

- Привязан: `FormPerforator000000/MainMenu1/N6/MenuDelLine` (TMenuItem) → `OnClick` — Caption: `&Удалить строку`; ShortCut: `Ctrl+Y`; Hint: `Удалить текущую микрокоманду`
- Компоненты: `MKMemo1`

```c
int __fastcall MenuDelLineClick(int this)
{
  Controls::TControl *v2; // esi
  unsigned int v4[2]; // [esp-14h] [ebp-18h] BYREF
  int *v5; // [esp-Ch] [ebp-10h]
  int v6; // [esp+0h] [ebp-4h] BYREF
  int savedregs; // [esp+4h] [ebp+0h] BYREF

  v6 = 0;
  v5 = &savedregs;
  v4[1] = (unsigned int)&loc_481688;
  v4[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v4);
  v2 = *(Controls::TControl **)(this + 544);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_472A80(v2);
    if ( this->MKMemo1 == *(_DWORD *)(this + 544) )
    {
      sub_473E78(this->MKMemo1, *(__int16 *)(this + 3104), &v6);
      sub_482C1C(this, v6);
    }
  }
  __writefsdword(0, v4[0]);
  v5 = (int *)&loc_48168F;
  return System::__linkproc__ LStrClr(&v6);
}
```

## `MenuInsLineClick` — `TFormPerforator000000` @ `0x481694`

- Привязан: `FormPerforator000000/MainMenu1/N6/MenuInsLine` (TMenuItem) → `OnClick` — Caption: `Вставить &пустую строку`; ShortCut: `Ctrl+Enter`; Hint: `Вставить пустую микрокоманду на место текущей`
- Компоненты: `MKMemo1`

```c
int __fastcall MenuInsLineClick(int this)
{
  Controls::TControl *v2; // esi
  unsigned int v4[2]; // [esp-14h] [ebp-18h] BYREF
  int *v5; // [esp-Ch] [ebp-10h]
  int v6; // [esp+0h] [ebp-4h] BYREF
  int savedregs; // [esp+4h] [ebp+0h] BYREF

  v6 = 0;
  v5 = &savedregs;
  v4[1] = (unsigned int)&loc_481708;
  v4[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v4);
  v2 = *(Controls::TControl **)(this + 544);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_472CF0(v2);
    if ( this->MKMemo1 == *(_DWORD *)(this + 544) )
    {
      sub_473E78(this->MKMemo1, *(__int16 *)(this + 3104), &v6);
      sub_482C1C(this, v6);
    }
  }
  __writefsdword(0, v4[0]);
  v5 = (int *)&loc_48170F;
  return System::__linkproc__ LStrClr(&v6);
}
```

## `MenuSetBreakpointClick` — `TFormPerforator000000` @ `0x481714`

- Привязан: `FormPerforator000000/MainMenu1/N12/MenuSetBreakpoint` (TMenuItem) → `OnClick` — Caption: `&Точка останова`; ShortCut: `Ctrl+F8`; Hint: `Задать точку останова`

```c
int __fastcall MenuSetBreakpointClick(int result)
{
  if ( *(_DWORD *)(result + 544) == *(_DWORD *)(result + 1456) )
    return sub_47375C(*(Stdctrls::TCustomEdit **)(result + 544));
  return result;
}
```

## `MenuExecMPClick` — `TFormPerforator000000` @ `0x48172c`

- Привязан: `FormPerforator000000/MainMenu1/N12/MenuExecMP` (TMenuItem) → `OnClick` — Caption: `Микро&программу`; ShortCut: `Ctrl+F9`; Hint: `Выполнить микропрограмму`

```c
int __fastcall MenuExecMPClick(Controls::TControl *this)
{
  int ClientHeight; // eax
  int v3; // eax
  int v4; // edx
  int v5; // edx
  int result; // eax

  if ( *(_DWORD *)(*((_DWORD *)this + 230) + 620) == *((_DWORD *)this + 270)
    && !(unsigned __int8)System::__linkproc__ CallDynaInst(*((_DWORD *)this + 364)) )
  {
    (*(void (__fastcall **)(_DWORD))(**((_DWORD **)this + 364) + 196))(*((_DWORD *)this + 364));
  }
  if ( !*(_BYTE *)(*((_DWORD *)this + 273) + 87) )
  {
    ClientHeight = Controls::TControl::GetClientHeight(this);
    v3 = sub_46EE54(20, ClientHeight - 412);
    sub_46F85C(*((Controls::TWinControl **)this + 364), v3);
    Controls::TControl::SetTop(
      *((Controls::TControl **)this + 373),
      *(_DWORD *)(*((_DWORD *)this + 364) + 76) + *(_DWORD *)(*((_DWORD *)this + 364) + 68));
    Controls::TControl::SetTop(
      *((Controls::TControl **)this + 365),
      *(_DWORD *)(*((_DWORD *)this + 373) + 76) + *(_DWORD *)(*((_DWORD *)this + 373) + 68));
    Controls::TControl::SetTop(
      *((Controls::TControl **)this + 273),
      *(_DWORD *)(*((_DWORD *)this + 365) + 76) + *(_DWORD *)(*((_DWORD *)this + 365) + 68));
    Controls::TControl::SetVisible(*((Controls::TControl **)this + 273), 1);
  }
  unknown_libname_624(*((_DWORD *)this + 231), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 218), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 219), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 250), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 192), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 255), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 258), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 193), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 203), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 210), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 221), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 212), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 254), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 223), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 196), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 200), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 229), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 252), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 204), 0);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + 239) + 100))(*((_DWORD *)this + 239), v4);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 241) + 100))(*((_DWORD *)this + 241), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 234) + 100))(*((_DWORD *)this + 234), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 233) + 100))(*((_DWORD *)this + 233), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 235) + 100))(*((_DWORD *)this + 235), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 236) + 100))(*((_DWORD *)this + 236), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 237) + 100))(*((_DWORD *)this + 237), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 238) + 100))(*((_DWORD *)this + 238), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 240) + 100))(*((_DWORD *)this + 240), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 377) + 100))(*((_DWORD *)this + 377), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 259) + 100))(*((_DWORD *)this + 259), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 242) + 100))(*((_DWORD *)this + 242), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 261), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 262), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 263), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 264), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 373) + 100))(*((_DWORD *)this + 373), 0);
  LOBYTE(v5) = 1;
  result = unknown_libname_548(*((_DWORD *)this + 222), v5);
  *((_BYTE *)this + 1565) = 1;
  return result;
}
```

## `Timer1Timer` — `TFormPerforator000000` @ `0x4819d8`

- Привязан: `FormPerforator000000/Timer1` (TTimer) → `OnTimer`

```c
unsigned int __fastcall Timer1Timer(unsigned int result, int a2)
{
  unsigned int v2; // ebx
  bool v3; // cf

  v2 = result;
  if ( *(_BYTE *)(result + 1566) )
  {
    if ( Model((Controls::TControl **)result, a2) == 2 && !*(_BYTE *)(v2 + 1564) )
      *(_BYTE *)(v2 + 1565) = 0;
    result = sub_473968(*(_DWORD *)(v2 + 1456));
    v3 = result < 0xFF;
    if ( result <= 0xFF )
      v3 = _bittest((const signed __int32 *)(*(_DWORD *)(v2 + 1456) + 2188), result);
    if ( v3 )
      return TFormPerforator000000_MenuProgramResetClick((Controls::TControl *)v2);
  }
  return result;
}
```

## `MenuProgramResetClick` — `TFormPerforator000000` @ `0x481a34`

- Привязан: `FormPerforator000000/MainMenu1/N12/MenuProgramReset` (TMenuItem) → `OnClick` — Caption: `&Остановку выполнения`; ShortCut: `Ctrl+F2`; Hint: `Остановить выполнение микропрограммы`

```c
int __fastcall MenuProgramResetClick(Controls::TControl *this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx
  int v5; // edx
  int v6; // esi

  unknown_libname_624(*((_DWORD *)this + 231), 1);
  unknown_libname_548(*((_DWORD *)this + 222), 0);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + 373) + 100))(*((_DWORD *)this + 373), v2);
  *((_BYTE *)this + 1564) = 0;
  *((_BYTE *)this + 1565) = 1;
  *((_BYTE *)this + 1566) = 1;
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 192), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 255), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 258), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 193), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 250), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 196), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 200), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 229), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 252), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 204), 1);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 223), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 239) + 100))(*((_DWORD *)this + 239), 0);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + 241) + 100))(*((_DWORD *)this + 241), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + 233) + 100))(*((_DWORD *)this + 233), v4);
  LOBYTE(v5) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + 237) + 100))(*((_DWORD *)this + 237), v5);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 264), 1);
  v6 = *((_DWORD *)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v6, cls_Newmemo_TMKMemo) )
    sub_473D34(v6);
  return TFormPerforator000000_PageControl1Change(this);
}
```

## `MenuHiSpeedClick` — `TFormPerforator000000` @ `0x481b74`

- Привязан: `FormPerforator000000/MainMenu1/N3/MenuHiSpeed` (TMenuItem) → `OnClick` — Caption: `&Высокая`; Hint: `Высокая скорость выполнения`
- Компоненты: `Timer1`

```c
int __fastcall MenuHiSpeedClick(int this, int a2)
{
  Menus::TMenuItem *v3; // eax

  v3 = (Menus::TMenuItem *)System::__linkproc__ AsClass(a2, cls_Menus_TMenuItem);
  Menus::TMenuItem::SetChecked(v3, 1);
  return unknown_libname_549(this->Timer1, 50);
}
```

## `MenuMedSpeedClick` — `TFormPerforator000000` @ `0x481ba4`

- Привязан: `FormPerforator000000/MainMenu1/N3/MenuMedSpeed` (TMenuItem) → `OnClick` — Caption: `&Средняя`; Hint: `Средняя скорость выполнения`
- Компоненты: `Timer1`

```c
int __fastcall MenuMedSpeedClick(int this, int a2)
{
  Menus::TMenuItem *v3; // eax

  v3 = (Menus::TMenuItem *)System::__linkproc__ AsClass(a2, cls_Menus_TMenuItem);
  Menus::TMenuItem::SetChecked(v3, 1);
  return unknown_libname_549(this->Timer1, 500);
}
```

## `MenuLoSpeedClick` — `TFormPerforator000000` @ `0x481bd4`

- Привязан: `FormPerforator000000/MainMenu1/N3/MenuLoSpeed` (TMenuItem) → `OnClick` — Caption: `&Низкая`; Hint: `Низкая скорость выполнения`
- Компоненты: `Timer1`

```c
int __fastcall MenuLoSpeedClick(int this, int a2)
{
  Menus::TMenuItem *v3; // eax

  v3 = (Menus::TMenuItem *)System::__linkproc__ AsClass(a2, cls_Menus_TMenuItem);
  Menus::TMenuItem::SetChecked(v3, 1);
  return unknown_libname_549(this->Timer1, 1000);
}
```

## `SBOpenClick` — `TFormPerforator000000` @ `0x481c04`

- Привязан: `FormPerforator000000/Panel39/SBOpen` (TSpeedButton) → `OnClick`

```c
// attributes: thunk
int __usercall SBOpenClick@<eax>(Dialogs::TOpenDialog **this@<eax>, int a2@<ebx>, int a3@<esi>)
{
  return MenuOpenClick(this, a2, a3);
}
```

## `SBSaveClick` — `TFormPerforator000000` @ `0x481c0c`

- Привязан: `FormPerforator000000/Panel39/SBSave` (TSpeedButton) → `OnClick` — Hint: `Сохранить микропрограмму|Записать микропрограмму из окна редактирования в файл`

```c
// attributes: thunk
int __fastcall SBSaveClick(Controls::TControl *this, int a2)
{
  return MenuSaveClick(this, a2);
}
```

## `SBCopyClick` — `TFormPerforator000000` @ `0x481c14`

- Привязан: `FormPerforator000000/Panel39/SBCopy` (TSpeedButton) → `OnClick` — Hint: `Копировать в буфер|Копировать выделенной части микропрограммы в буфер`

```c
// attributes: thunk
int __fastcall SBCopyClick(Controls::TWinControl *this)
{
  return MenuCopyClick(this);
}
```

## `SBPasteClick` — `TFormPerforator000000` @ `0x481c1c`

- Привязан: `FormPerforator000000/Panel39/SBPaste` (TSpeedButton) → `OnClick` — Hint: `Вставить из буфера|Вставка части микропрограммы из буфера в текущую позицию`

```c
// attributes: thunk
int __fastcall SBPasteClick(Controls::TWinControl *this)
{
  return MenuPasteClick(this);
}
```

## `SBCutClick` — `TFormPerforator000000` @ `0x481c24`

- Привязан: `FormPerforator000000/Panel39/SBCut` (TSpeedButton) → `OnClick` — Hint: `Вырезать в буфер|Вырезать выделенную часть микропрограммы в буфер`

```c
// attributes: thunk
int __fastcall SBCutClick(Controls::TWinControl *this)
{
  return MenuCutClick(this);
}
```

## `SBClearClick` — `TFormPerforator000000` @ `0x481c2c`

- Привязан: `FormPerforator000000/Panel39/SBClear` (TSpeedButton) → `OnClick` — Hint: `Очистить выделенное|Обнулить выделенную часть микропрограммы`

```c
// attributes: thunk
int __fastcall SBClearClick(Controls::TWinControl *this)
{
  return MenuClearClick(this);
}
```

## `SBPlayClick` — `TFormPerforator000000` @ `0x481c34`

- Привязан: `FormPerforator000000/Panel39/SBPlay` (TSpeedButton) → `OnClick` — Hint: `Выполнить микропрограмму`

```c
// attributes: thunk
int __fastcall SBPlayClick(Controls::TControl *this)
{
  return MenuExecMPClick(this);
}
```

## `SBStepClick` — `TFormPerforator000000` @ `0x481c3c`

- Привязан: `FormPerforator000000/Panel39/SBStep` (TSpeedButton) → `OnClick` — Hint: `Выполнить микрокоманду|Выполнить микрокоманду с автоматическим переходом к следующей`

```c
// attributes: thunk
int __fastcall SBStepClick(int this)
{
  return MenuExecMKAndStepClick(this);
}
```

## `SBPauseClick` — `TFormPerforator000000` @ `0x481c44`

- Привязан: `FormPerforator000000/Panel39/SBPause` (TSpeedButton) → `OnClick` — Hint: `Остановить выполнение микропрограммы`

```c
// attributes: thunk
int __fastcall SBPauseClick(Controls::TControl *this)
{
  return MenuProgramResetClick(this);
}
```

## `SBBreakPointClick` — `TFormPerforator000000` @ `0x481c4c`

- Привязан: `FormPerforator000000/Panel39/SBBreakPoint` (TSpeedButton) → `OnClick` — Hint: `Точка останова|Поставить точку останова в текущей позиции`

```c
// attributes: thunk
int __fastcall SBBreakPointClick(int this)
{
  return MenuSetBreakpointClick(this);
}
```

## `MKMemo1DblClick` — `TFormPerforator000000` @ `0x481c54`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/MKMemo1` (TMKMemo) → `OnDblClick` — Hint: `Щелкните здесь два раза|Микропрограмма УУ`

```c
Controls::TControl *__fastcall MKMemo1DblClick(Controls::TControl *result)
{
  if ( !*(_BYTE *)(*((_DWORD *)result + 222) + 64) )
  {
    if ( *(_BYTE *)(*((_DWORD *)result + 273) + 87) )
      return (Controls::TControl *)MenuEnterMKClick(result);
    else
      return (Controls::TControl *)MenuExecMKClick((Menus::TMenuItem **)result);
  }
  return result;
}
```

## `SwitchModeClick` — `TFormPerforator000000` @ `0x481c7c`

- Привязан: `FormPerforator000000/MainMenu1/N9/SwitchMode` (TMenuItem) → `OnClick` — Caption: `&Переключить`; ShortCut: `Ctrl+Tab`

```c
// attributes: thunk
Controls::TControl *__fastcall SwitchModeClick(Controls::TControl *this)
{
  return MKMemo1DblClick(this);
}
```

## `SBSwitchClick` — `TFormPerforator000000` @ `0x481c84`

- Привязан: `FormPerforator000000/Panel39/SBSwitch` (TSpeedButton) → `OnClick`

```c
int __fastcall SBSwitchClick(_DWORD *this)
{
  Controls::TControl *v2; // esi
  int result; // eax

  if ( *(_DWORD *)(this[230] + 620) == this[231] )
  {
    v2 = (Controls::TControl *)this[136];
    result = System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo);
    if ( (_BYTE)result )
      return sub_473970(v2);
  }
  else
  {
    result = this[273];
    if ( *(_BYTE *)(result + 87) == 1 )
      return TFormPerforator000000_SwitchCSRegs(this);
  }
  return result;
}
```

## `SwitchCSRegs` — `TFormPerforator000000` @ `0x481cd4`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `pBusY1`, `pRSMK1`, `pRASC1`, `pPQ1`, `pALUBusY1`, `pBusY2`, `pRSMK2`, `pRASC2`, `pPQ2`, `pALUBusY2`

```c
int __fastcall SwitchCSRegs(int this)
{
  int v2; // esi
  int v3; // eax
  int v4; // eax
  Controls::TControl *v5; // esi
  int v6; // eax
  Controls::TControl *v7; // esi
  int v8; // eax
  Controls::TControl *v9; // esi
  int v10; // eax
  Controls::TControl *v11; // esi
  int v12; // eax
  Controls::TControl *v13; // esi
  int v14; // eax
  int v15; // esi
  int v16; // eax
  int v17; // eax
  Controls::TControl *v18; // esi
  int v19; // eax
  Controls::TControl *v20; // esi
  int v21; // eax
  Controls::TControl *v22; // esi
  int v23; // eax
  Controls::TControl *v24; // esi
  int v25; // eax
  Controls::TControl *v26; // esi
  int v27; // eax
  unsigned int v29[2]; // [esp-Ch] [ebp-8Ch] BYREF
  int *v30; // [esp-4h] [ebp-84h]
  int v31; // [esp+8h] [ebp-78h] BYREF
  int v32; // [esp+Ch] [ebp-74h] BYREF
  int v33; // [esp+10h] [ebp-70h] BYREF
  int v34; // [esp+14h] [ebp-6Ch] BYREF
  int v35; // [esp+18h] [ebp-68h] BYREF
  int v36; // [esp+1Ch] [ebp-64h] BYREF
  int v37; // [esp+20h] [ebp-60h] BYREF
  int v38; // [esp+24h] [ebp-5Ch] BYREF
  int v39; // [esp+28h] [ebp-58h] BYREF
  int v40; // [esp+2Ch] [ebp-54h] BYREF
  int v41; // [esp+30h] [ebp-50h] BYREF
  int v42; // [esp+34h] [ebp-4Ch] BYREF
  int v43; // [esp+38h] [ebp-48h] BYREF
  int v44; // [esp+3Ch] [ebp-44h] BYREF
  _DWORD v45[2]; // [esp+40h] [ebp-40h] BYREF
  int v46; // [esp+48h] [ebp-38h] BYREF
  int v47; // [esp+4Ch] [ebp-34h] BYREF
  int v48; // [esp+50h] [ebp-30h] BYREF
  int v49; // [esp+54h] [ebp-2Ch] BYREF
  int v50; // [esp+58h] [ebp-28h] BYREF
  int v51; // [esp+5Ch] [ebp-24h] BYREF
  int v52; // [esp+60h] [ebp-20h] BYREF
  int v53; // [esp+64h] [ebp-1Ch] BYREF
  int v54; // [esp+68h] [ebp-18h] BYREF
  int v55; // [esp+6Ch] [ebp-14h] BYREF
  int v56; // [esp+70h] [ebp-10h] BYREF
  int v57; // [esp+74h] [ebp-Ch] BYREF
  int v58; // [esp+78h] [ebp-8h] BYREF
  _BYTE *v59; // [esp+7Ch] [ebp-4h] BYREF
  int savedregs; // [esp+80h] [ebp+0h] BYREF

  v30 = &savedregs;
  v29[1] = (unsigned int)&loc_482162;
  v29[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v29);
  if ( *(_BYTE *)(this + 1530) )
  {
    *(_DWORD *)(this + 3120) = sub_479338;
    *(_DWORD *)(this + 3124) = sub_479234;
  }
  else
  {
    *(_DWORD *)(this + 3120) = sub_4792A4;
    *(_DWORD *)(this + 3124) = sub_4791A0;
  }
  *(_BYTE *)(this + 1530) ^= 1u;
  Controls::TControl::GetText(*(Controls::TControl **)(this + 1652));
  if ( *v59 == 46 )
  {
    FillBefore(this);
  }
  else
  {
    v2 = 0;
    do
    {
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * (__int16)v2 + 1648));
      v3 = (*(int (__fastcall **)(int))(this + 3112))(v57);
      (*(void (__fastcall **)(int, int *))(this + 3124))(v3, &v58);
      Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * (__int16)v2++ + 1648), v58);
    }
    while ( (_WORD)v2 != 16 );
    LOWORD(v2) = 1;
    do
    {
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * (__int16)v2 + 1604));
      v4 = (*(int (__fastcall **)(int))(this + 3116))(v55);
      (*(void (__fastcall **)(int, int *))(this + 3120))(v4, &v56);
      Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * (__int16)v2++ + 1604), v56);
    }
    while ( (_WORD)v2 != 6 );
    v5 = this->pBusY1;
    Controls::TControl::GetText(v5);
    v6 = (*(int (__fastcall **)(int))(this + 3116))(v53);
    (*(void (__fastcall **)(int, int *))(this + 3120))(v6, &v54);
    Controls::TControl::SetText(v5, v54);
    v7 = this->pRSMK1;
    Controls::TControl::GetText(v7);
    v8 = (*(int (__fastcall **)(int))(this + 3116))(v51);
    (*(void (__fastcall **)(int, int *))(this + 3120))(v8, &v52);
    Controls::TControl::SetText(v7, v52);
    v9 = this->pRASC1;
    Controls::TControl::GetText(v9);
    v10 = (*(int (__fastcall **)(int))(this + 3116))(v49);
    (*(void (__fastcall **)(int, int *))(this + 3120))(v10, &v50);
    Controls::TControl::SetText(v9, v50);
    v11 = this->pPQ1;
    Controls::TControl::GetText(v11);
    v12 = (*(int (__fastcall **)(int))(this + 3112))(v47);
    (*(void (__fastcall **)(int, int *))(this + 3124))(v12, &v48);
    Controls::TControl::SetText(v11, v48);
    v13 = this->pALUBusY1;
    Controls::TControl::GetText(v13);
    v14 = (*(int (__fastcall **)(_DWORD))(this + 3112))(v45[1]);
    (*(void (__fastcall **)(int, int *))(this + 3124))(v14, &v46);
    Controls::TControl::SetText(v13, v46);
  }
  Controls::TControl::GetText(*(Controls::TControl **)(this + 1716));
  if ( *(_BYTE *)v45[0] == 46 )
  {
    FillAfter(this);
  }
  else
  {
    v15 = 0;
    do
    {
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * (__int16)v15 + 1712));
      v16 = (*(int (__fastcall **)(int))(this + 3112))(v43);
      (*(void (__fastcall **)(int, int *))(this + 3124))(v16, &v44);
      Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * (__int16)v15++ + 1712), v44);
    }
    while ( (_WORD)v15 != 16 );
    LOWORD(v15) = 1;
    do
    {
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * (__int16)v15 + 1624));
      v17 = (*(int (__fastcall **)(int))(this + 3116))(v41);
      (*(void (__fastcall **)(int, int *))(this + 3120))(v17, &v42);
      Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * (__int16)v15++ + 1624), v42);
    }
    while ( (_WORD)v15 != 6 );
    v18 = this->pBusY2;
    Controls::TControl::GetText(v18);
    v19 = (*(int (__fastcall **)(int))(this + 3116))(v39);
    (*(void (__fastcall **)(int, int *))(this + 3120))(v19, &v40);
    Controls::TControl::SetText(v18, v40);
    v20 = this->pRSMK2;
    Controls::TControl::GetText(v20);
    v21 = (*(int (__fastcall **)(int))(this + 3116))(v37);
    (*(void (__fastcall **)(int, int *))(this + 3120))(v21, &v38);
    Controls::TControl::SetText(v20, v38);
    v22 = this->pRASC2;
    Controls::TControl::GetText(v22);
    v23 = (*(int (__fastcall **)(int))(this + 3116))(v35);
    (*(void (__fastcall **)(int, int *))(this + 3120))(v23, &v36);
    Controls::TControl::SetText(v22, v36);
    v24 = this->pPQ2;
    Controls::TControl::GetText(v24);
    v25 = (*(int (__fastcall **)(int))(this + 3112))(v33);
    (*(void (__fastcall **)(int, int *))(this + 3124))(v25, &v34);
    Controls::TControl::SetText(v24, v34);
    v26 = this->pALUBusY2;
    Controls::TControl::GetText(v26);
    v27 = (*(int (__fastcall **)(int))(this + 3112))(v31);
    (*(void (__fastcall **)(int, int *))(this + 3124))(v27, &v32);
    Controls::TControl::SetText(v26, v32);
  }
  if ( *(_BYTE *)(this + 1530) )
  {
    *(_DWORD *)(this + 3112) = sub_479148;
    *(_DWORD *)(this + 3116) = sub_47924C;
  }
  else
  {
    *(_DWORD *)(this + 3112) = sub_47922C;
    *(_DWORD *)(this + 3116) = sub_479330;
  }
  __writefsdword(0, v29[0]);
  v30 = (int *)&loc_48216C;
  System::__linkproc__ LStrClr(&v31);
  System::__linkproc__ LStrClr(&v32);
  System::__linkproc__ LStrClr(&v33);
  System::__linkproc__ LStrClr(&v34);
  System::__linkproc__ LStrClr(&v35);
  System::__linkproc__ LStrClr(&v36);
  System::__linkproc__ LStrClr(&v37);
  System::__linkproc__ LStrClr(&v38);
  System::__linkproc__ LStrClr(&v39);
  System::__linkproc__ LStrClr(&v40);
  System::__linkproc__ LStrClr(&v41);
  System::__linkproc__ LStrClr(&v42);
  System::__linkproc__ LStrClr(&v43);
  System::__linkproc__ LStrClr(&v44);
  System::__linkproc__ LStrArrayClr(v45, 2);
  System::__linkproc__ LStrClr(&v46);
  System::__linkproc__ LStrClr(&v47);
  System::__linkproc__ LStrClr(&v48);
  System::__linkproc__ LStrClr(&v49);
  System::__linkproc__ LStrClr(&v50);
  System::__linkproc__ LStrClr(&v51);
  System::__linkproc__ LStrClr(&v52);
  System::__linkproc__ LStrClr(&v53);
  System::__linkproc__ LStrClr(&v54);
  System::__linkproc__ LStrClr(&v55);
  System::__linkproc__ LStrClr(&v56);
  System::__linkproc__ LStrClr(&v57);
  System::__linkproc__ LStrClr(&v58);
  return System::__linkproc__ LStrClr(&v59);
}
```

## `MenuEditRAMClick` — `TFormPerforator000000` @ `0x482174`

- Привязан: `FormPerforator000000/MainMenu1/N9/MenuEditRAM` (TMenuItem) → `OnClick` — Caption: `Редактирования ОЗУ, ПНА и ПА`; ShortCut: `Alt+3`
- Компоненты: `PageControl1`, `TabSheet2`, `MenuEditRAM`, `MenuExecMKAndStep`, `MenuExecMP`, `MenuReset`, `MenuSwitchCS`, `MenuProgramReset`, `MenuSetBreakpoint`, `SwitchMode`, `SBPlay`, `SBStep`, `SpeedButton1`, `SBPause`, `SBSwitch`, `SBBreakPoint`, `MenuDelLine`, `MenuInsLine`

```c
int __fastcall MenuEditRAMClick(int this)
{
  int v2; // edx
  int v3; // esi
  int result; // eax

  Comctrls::TPageControl::SetActivePage(this->PageControl1, this->TabSheet2);
  Menus::TMenuItem::SetChecked(this->MenuEditRAM, 1);
  Menus::TMenuItem::SetEnabled(this->MenuExecMKAndStep, 0);
  Menus::TMenuItem::SetEnabled(this->MenuExecMP, 0);
  Menus::TMenuItem::SetEnabled(this->MenuReset, 1);
  Menus::TMenuItem::SetEnabled(this->MenuSwitchCS, 1);
  Menus::TMenuItem::SetEnabled(this->MenuProgramReset, 0);
  Menus::TMenuItem::SetEnabled(this->MenuSetBreakpoint, 0);
  Menus::TMenuItem::SetEnabled(this->SwitchMode, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBPlay + 100))(this->SBPlay, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBStep + 100))(this->SBStep, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SpeedButton1 + 100))(this->SpeedButton1, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBPause + 100))(this->SBPause, 0);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->SBSwitch + 100))(this->SBSwitch, v2);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->SBBreakPoint + 100))(this->SBBreakPoint, 0);
  Menus::TMenuItem::SetChecked(this->MenuEditRAM, 1);
  Menus::TMenuItem::SetEnabled(this->MenuDelLine, 1);
  Menus::TMenuItem::SetEnabled(this->MenuInsLine, 1);
  v3 = *(_DWORD *)(this + 544);
  result = System::__linkproc__ IsClass(v3, cls_Newmemo_TMKMemo);
  if ( (_BYTE)result )
    return sub_473D34(v3);
  return result;
}
```

## `MenuSwitchConveyerClick` — `TFormPerforator000000` @ `0x482288`

- Привязан: `FormPerforator000000/MainMenu1/N9/MenuSwitchConveyer` (TMenuItem) → `OnClick` — Caption: `&Конвейер микрокоманд`
- Компоненты: `MenuSwitchConveyer`

```c
int __fastcall MenuSwitchConveyerClick(int this)
{
  int result; // eax

  Menus::TMenuItem::SetChecked(this->MenuSwitchConveyer, *(_BYTE *)(this->MenuSwitchConveyer + 56) != 1);
  *(_WORD *)(this + 1556) = 0;
  *(_BYTE *)(this + 1558) = 0;
  result = this->MenuSwitchConveyer;
  if ( *(_BYTE *)(result + 56) )
    *(_BYTE *)(this + 1563) = 1;
  else
    *(_BYTE *)(this + 1563) = 0;
  return result;
}
```

## `TabSheet1Enter` — `TFormPerforator000000` @ `0x4822cc`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `Panel1`

```c
int __fastcall TabSheet1Enter(Menus::TMenuItem **this)
{
  if ( *((_BYTE *)*this->Panel1 + 87) )
    MenuExecMKClick(this);
  else
    MenuEnterMKClick((Controls::TControl *)this);
  return sub_47BBE0(this);
}
```

## `MenuSwitchCSClick` — `TFormPerforator000000` @ `0x4822f4`

- Привязан: `FormPerforator000000/MainMenu1/N12/MenuSwitchCS` (TMenuItem) → `OnClick` — Caption: `Переключение системы с&числения`

```c
// attributes: thunk
int __fastcall MenuSwitchCSClick(_DWORD *this)
{
  return SBSwitchClick(this);
}
```

## `FormResize` — `TFormPerforator000000` @ `0x4822fc`

- Привязан: `FormPerforator000000` (TFormPerforator000000) → `OnResize` — Caption: `Имитатор микропрограммируемого микропроцессора`
- Компоненты: `MKMemo1`, `Panel1`, `MKMemo2`, `MKMemo3`, `MKMemo4`, `Edit1`, `pHelp`

```c
int __fastcall FormResize(Controls::TWinControl **this)
{
  int SystemMetrics; // eax
  int ClientWidth; // eax
  int ClientHeight; // eax
  int v5; // eax
  int v6; // eax
  int v7; // eax
  int v8; // eax
  int v9; // eax
  int v11; // [esp-4h] [ebp-8h]

  SystemMetrics = GetSystemMetrics(2);
  v11 = 95 - sub_46EE54(SystemMetrics - 16, 0);
  ClientWidth = Controls::TControl::GetClientWidth((Controls::TControl *)this);
  Controls::TControl::SetWidth(*this->MKMemo1, ClientWidth - v11 - 60);
  if ( *((_BYTE *)*this->Panel1 + 87) )
  {
    ClientHeight = Controls::TControl::GetClientHeight((Controls::TControl *)this);
    v5 = sub_46EE54(20, ClientHeight - 412);
    sub_46F85C(*this->MKMemo1, v5);
  }
  else
  {
    v6 = Controls::TControl::GetClientHeight((Controls::TControl *)this);
    sub_46F85C(*this->MKMemo1, v6 - 130);
  }
  v7 = Controls::TControl::GetClientHeight((Controls::TControl *)this);
  sub_46F85C(*this->MKMemo2, v7 - 65);
  v8 = Controls::TControl::GetClientHeight((Controls::TControl *)this);
  sub_46F85C(*this->MKMemo3, v8 - 65);
  v9 = Controls::TControl::GetClientHeight((Controls::TControl *)this);
  sub_46F85C(*this->MKMemo4, v9 - 65);
  Controls::TControl::SetTop(*this->Edit1, *((_DWORD *)*this->MKMemo1 + 19) + *((_DWORD *)*this->MKMemo1 + 17));
  Controls::TControl::SetTop(*this->pHelp, *((_DWORD *)*this->Edit1 + 19) + *((_DWORD *)*this->Edit1 + 17));
  return Controls::TControl::SetTop(*this->Panel1, *((_DWORD *)*this->pHelp + 19) + *((_DWORD *)*this->pHelp + 17));
}
```

## `MenuReportClick` — `TFormPerforator000000` @ `0x482418`

- Привязан: `FormPerforator000000/MainMenu1/N1/MenuReport` (TMenuItem) → `OnClick` — Caption: `Создать отчет по ЛР...`; Hint: `Создать отчет по лабораторной работе`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall MenuReportClick(int this, int a2)
{
  unsigned int v3[4]; // [esp-Ch] [ebp-10h] BYREF
  int savedregs; // [esp+4h] [ebp+0h] BYREF

  v3[2] = (unsigned int)&savedregs;
  v3[1] = (unsigned int)&loc_482446;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  TFormPerforator000000_Action1Execute(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a2);
  __writefsdword(0, v3[0]);
  return 0;
}
```

## `PageControl1Change` — `TFormPerforator000000` @ `0x482450`

- Привязан: `FormPerforator000000/PageControl1` (TPageControl) → `OnChange`
- Компоненты: `PageControl1`, `TabSheet1`, `TabSheet2`

```c
Menus::TMenuItem *__fastcall PageControl1Change(Menus::TMenuItem **this)
{
  Menus::TMenuItem *result; // eax

  if ( *((Menus::TMenuItem **)*this->PageControl1 + 155) == *this->TabSheet1 )
    TabSheet1Enter(this);
  result = *((Menus::TMenuItem **)*this->PageControl1 + 155);
  if ( result == *this->TabSheet2 )
    return (Menus::TMenuItem *)MenuEditRAMClick((int)this);
  return result;
}
```

## `PopupCutClick` — `TFormPerforator000000` @ `0x4825a8`

- Привязан: `FormPerforator000000/PopupMenu1/PopupCut` (TMenuItem) → `OnClick` — Caption: `&Вырезать`

```c
// attributes: thunk
int __fastcall PopupCutClick(Controls::TWinControl *this)
{
  return MenuCutClick(this);
}
```

## `PopupCopyClick` — `TFormPerforator000000` @ `0x4825b0`

- Привязан: `FormPerforator000000/PopupMenu1/PopupCopy` (TMenuItem) → `OnClick` — Caption: `&Копировать`

```c
// attributes: thunk
int __fastcall PopupCopyClick(Controls::TWinControl *this)
{
  return MenuCopyClick(this);
}
```

## `PopupPasteClick` — `TFormPerforator000000` @ `0x4825b8`

- Привязан: `FormPerforator000000/PopupMenu1/PopupPaste` (TMenuItem) → `OnClick` — Caption: `Вст&авить`

```c
// attributes: thunk
int __fastcall PopupPasteClick(Controls::TWinControl *this)
{
  return MenuPasteClick(this);
}
```

## `PopupClearClick` — `TFormPerforator000000` @ `0x4825c0`

- Привязан: `FormPerforator000000/PopupMenu1/PopupClear` (TMenuItem) → `OnClick` — Caption: `&Очистить`

```c
// attributes: thunk
int __fastcall PopupClearClick(Controls::TWinControl *this)
{
  return MenuClearClick(this);
}
```

## `Edit1Enter` — `TFormPerforator000000` @ `0x48266c`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Edit1` (TEdit) → `OnEnter` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1Enter(Controls::TWinControl *this)
{
  *((_DWORD *)this + 387) = sub_47357C(*((_DWORD *)this + 364));
  *((_WORD *)this + 1552) = *((_WORD *)this + 774);
  *((_DWORD *)this + 388) = *((_DWORD *)this + 387);
  sub_473E3C(*((Controls::TWinControl **)this + 364));
  sub_4825C8(this);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 218), 0);
  return Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 219), 0);
}
```

## `Edit1KeyUp` — `TFormPerforator000000` @ `0x4826d0`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Edit1` (TEdit) → `OnKeyUp` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1KeyUp(Controls::TWinControl *this, int a2, int a3, int a4)
{
  return sub_4825C8(this);
}
```

## `Edit1MouseDown` — `TFormPerforator000000` @ `0x4826dc`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Edit1` (TEdit) → `OnMouseDown` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1MouseDown(Controls::TWinControl *this, int a2, int a3, int a4, int a5, int a6)
{
  return sub_4825C8(this);
}
```

## `Edit1MouseUp` — `TFormPerforator000000` @ `0x4826e8`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Edit1` (TEdit) → `OnMouseUp` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1MouseUp(Controls::TWinControl *this, int a2, int a3, int a4, int a5, int a6)
{
  return sub_4825C8(this);
}
```

## `Edit1KeyDown` — `TFormPerforator000000` @ `0x482840`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Edit1` (TEdit) → `OnKeyDown` — Hint: `Комментарии к микрокоманде`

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
  v15[1] = (unsigned int)&loc_482B61;
  v15[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v15);
  switch ( *a2 )
  {
    case '!':
      *a2 = 0;
      Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1492));
      sub_473ED0(*(_DWORD *)(v25 + 1456), *(_DWORD *)(v25 + 1548), v22);
      if ( (a5 & 4) != 0 )
      {
        *(_DWORD *)(v25 + 1548) = 0;
      }
      else
      {
        v8 = sub_46EE54(0, *(_DWORD *)(v25 + 1548) - *(__int16 *)(*(_DWORD *)(v25 + 1456) + 2228));
        *(_DWORD *)(v25 + 1548) = v8;
        v13 = -*(__int16 *)(*(_DWORD *)(v25 + 1456) + 2228);
        Handle = (HWND)Controls::TWinControl::GetHandle(*(Controls::TWinControl **)(v25 + 1456));
        SendMessageA(Handle, 0xB6u, 0, v13);
      }
      goto LABEL_9;
    case '"':
      *a2 = 0;
      Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1492));
      sub_473ED0(*(_DWORD *)(v25 + 1456), *(_DWORD *)(v25 + 1548), v21);
      if ( (a5 & 4) != 0 )
      {
        *(_DWORD *)(v25 + 1548) = *(_DWORD *)(*(_DWORD *)(v25 + 1456) + 2220) - 1;
      }
      else
      {
        v10 = sub_46EE4C(
                *(_DWORD *)(*(_DWORD *)(v25 + 1456) + 2220) - 1,
                *(__int16 *)(*(_DWORD *)(v25 + 1456) + 2228) + *(_DWORD *)(v25 + 1548));
        *(_DWORD *)(v25 + 1548) = v10;
        v14 = *(__int16 *)(*(_DWORD *)(v25 + 1456) + 2228);
        v11 = (HWND)Controls::TWinControl::GetHandle(*(Controls::TWinControl **)(v25 + 1456));
        SendMessageA(v11, 0xB6u, 0, v14);
      }
LABEL_9:
      sub_482798(&savedregs);
      break;
    case '#':
      if ( (a5 & 4) != 0 )
      {
        *a2 = 0;
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1492));
        sub_473ED0(*(_DWORD *)(v25 + 1456), *(_DWORD *)(v25 + 1548), v19);
        *(_DWORD *)(v25 + 1548) = *(_DWORD *)(*(_DWORD *)(v25 + 1456) + 2220) - 1;
        sub_482798(&savedregs);
      }
      break;
    case '$':
      if ( (a5 & 4) != 0 )
      {
        *a2 = 0;
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1492));
        sub_473ED0(*(_DWORD *)(v25 + 1456), *(_DWORD *)(v25 + 1548), v20);
        *(_DWORD *)(v25 + 1548) = 0;
        sub_482798(&savedregs);
      }
      break;
    case '&':
      *a2 = 0;
      v5 = *(_DWORD *)(v25 + 1548);
      if ( v5 > 0 )
      {
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1492));
        sub_473ED0(*(_DWORD *)(v25 + 1456), v5, v24);
        --*(_DWORD *)(v25 + 1548);
        sub_482798(&savedregs);
      }
      break;
    case '(':
      *a2 = 0;
      v6 = *(_DWORD *)(v25 + 1548);
      v7 = *(_DWORD *)(v25 + 1456);
      if ( v6 < *(_DWORD *)(v7 + 2220) - 1 )
      {
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1492));
        sub_473ED0(v7, v6, v23);
        ++*(_DWORD *)(v25 + 1548);
        sub_482798(&savedregs);
      }
      break;
    default:
      break;
  }
  __writefsdword(0, v15[0]);
  v16 = (int *)&loc_482B68;
  return System::__linkproc__ LStrArrayClr(&v19, 6);
}
```

## `Edit1Exit` — `TFormPerforator000000` @ `0x482b70`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Edit1` (TEdit) → `OnExit` — Hint: `Комментарии к микрокоманде`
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
  v3[1] = (unsigned int)&loc_482C0E;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->Edit1);
  sub_473ED0(this->MKMemo1, *(_DWORD *)(this + 1548), v6);
  sub_473E78(this->MKMemo1, *(_DWORD *)(this + 1552), &v5);
  sub_482C1C(this, v5);
  *(_WORD *)(this + 3104) = *(_WORD *)(this + 1552);
  Menus::TMenuItem::SetEnabled(this->MenuDelLine, 1);
  Menus::TMenuItem::SetEnabled(this->MenuInsLine, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_482C15;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `HeaderControl2SectionClick` — `TFormPerforator000000` @ `0x482c6c`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/HeaderControl2` (THeaderControl) → `OnSectionClick`
- Компоненты: `Panel4`, `ListBox2`, `ListBox3`, `ListBox1`, `ComboBox1`, `ListBox4`, `HeaderControl2`, `L1`, `L11`
- Строки:
  - ` Код         РЗУ                       PQ              Вых.      СДА            CP              Код  Операция Код Источник`
  - `I8-6  сдвиг  загрузка   сдвиг   загрузка   Y   PR0   PR7   PQ0   PQ7       I5-3       АЛУ       I2-0    R    S  `
  - ` 0     х             нет         нет         F->Q        F    x        x         x          x`
  - ` 1     х             нет         х             нет          F    x        x         x          x`
  - ` 2     нет         F->B       х             нет          A    x        x         x          x`
  - ` 3     нет         F->B       х             нет          F    x         x         x         x`
  - ` 4     вправо   F/2->B   вправо   Q/2->Q   F    F0       вход   Q0      вход`
  - ` 5     вправо   F/2->B   х             нет          F    F0       вход   Q0      x`
  - ` 6     влево     2F->B     влево     2Q->B     F    вход   F7       вход   Q7`
  - ` 7     влево     2F->B     х             нет          F    вход   F7       x         Q7`
  - `   Регистры`
  - ` `
  - `Необходимо выполнить инициализацию регистров`
  - `Внимание`
  - `0`
  - `1`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `Микрокод     Вид сдвига`
  - `SC1 SC0           `
  - `  0   0   логический`
  - `  0   1   циклический`
  - `  1   0   циклический двойного слова`
  - `  1   1   арифметический двойного слова`
  - `  Микрокод   Режим работы`
  - `^CS^W^EA           `
  - `  0   0    1   запись данных`
  - `  0   1    1   чтение данных`
  - `  1   0    0   хр. дан., зап. адр.`
  - `  1   0    1   хранение данных`
  - `  1   1    0   хр. дан., зап. адр.`
  - `  1   1    1   хранение данных`
  - `  Введите `
  - `  данные:`
  - `                 Микроинструкции`
  - `Код  Мнемонтика         Функция`
  - ` 0     JZ          Переход по нулевому адресу`
  - ` 1     CJS        УП к подМПр`
  - ` 2     JMAP     Переход по адресу из ПНА`
  - ` 3     CJP        УП по адресу из РМК`
  - ` 4     PUSH    Загрузка СТЕКА и усл. загр. РА/СЦ `
  - ` 5     JSRP     УП из двух подМПр`
  - ` 6     CJV        УП по векторному адресу`
  - ` 7     JRP        УП по ад. выбир-му из РА/СЦ или РМК`
  - ` 8     RFCT     Повторение цикла, если (РА/СЦ)<>0`
  - ` 9     RPCT     Повторение ад. из РМК пока (РА/СЦ)<>0`
  - ` A     CRPN    Усл. возврат из подМПр`
  - ` B     CJPP      УП по ад. из РМК и вытал. из СТЕКА`
  - ` C     LDCT     Загрузка счётчика и продолжение`
  - ` D     LOOP     Проверка усл. окончания цикла`
  - ` E     CONT     Продолжить`
  - ` F     TWB       Перех. по одному из трёх направлений`
  - `  Микрокод     Признак`
  - `  A1 A0   U         ^CC  `
  - `  0   0    0           ^Z`
  - `  0   0    1            Z`
  - `  0   1    0          ^F15`
  - `  0   1    1           F15`
  - `  1   0    0          ^OVR`
  - `  1   0    1           OVR`
  - `  1   1    0          ^C16`
  - `  1   1    1           C16`

```c
int __fastcall HeaderControl2SectionClick(int this, __int32 a2, __int32 a3)
{
  __int32 v3; // esi
  int v5; // edi
  int v6; // esi
  Comctrls::THeaderSection *v7; // eax
  int v8; // eax
  int v9; // edx
  _DWORD *v10; // eax
  Controls::TControl *v11; // edi
  int ItemHeight; // eax
  int v13; // eax
  int ExceptionList; // [esp-Ch] [ebp-4Ch] BYREF
  void *v16; // [esp-8h] [ebp-48h]
  int *v17; // [esp-4h] [ebp-44h]
  void *v18; // [esp+0h] [ebp-40h]
  void *v19; // [esp+Ch] [ebp-34h] BYREF
  int v20; // [esp+10h] [ebp-30h] BYREF
  int v21; // [esp+14h] [ebp-2Ch] BYREF
  void *v22[2]; // [esp+18h] [ebp-28h] BYREF
  int v23; // [esp+20h] [ebp-20h] BYREF
  int v24; // [esp+24h] [ebp-1Ch] BYREF
  int v25; // [esp+28h] [ebp-18h] BYREF
  int i; // [esp+2Ch] [ebp-14h]
  int v27; // [esp+30h] [ebp-10h]
  int v28; // [esp+34h] [ebp-Ch]
  _BYTE v29[4]; // [esp+38h] [ebp-8h] BYREF
  __int32 v30; // [esp+3Ch] [ebp-4h] BYREF
  int savedregs; // [esp+40h] [ebp+0h] BYREF

  v3 = _InterlockedExchange(&v30, a3);
  v30 = a2;
  v17 = &savedregs;
  v16 = &loc_483760;
  ExceptionList = (int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  Controls::TControl::SetVisible(this->Panel4, 0);
  Controls::TControl::SetVisible(this->ListBox2, 0);
  Controls::TControl::SetVisible(this->ListBox3, 0);
  Stdctrls::TCustomListBox::SetColumns(this->ListBox1, 0);
  Controls::TControl::SetVisible(this->ComboBox1, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->ListBox1 + 216))(
    this->ListBox1,
    *this->ListBox1);
  (*(void (__fastcall **)(_DWORD))(*this->ListBox4 + 216))(this->ListBox4);
  v5 = this->HeaderControl2;
  v27 = *(_DWORD *)(v5 + 12);
  v6 = *(_DWORD *)(v3 + 8);
  v7 = (Comctrls::THeaderSection *)sub_43A3AC(*(Webcomp::TWebComponentList **)(v5 + 520), v6);
  ExceptionList = *(_DWORD *)(v5 + 64) + Comctrls::THeaderSection::GetLeft(v7);
  v8 = sub_43A3AC(*(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520), v6);
  Controls::TControl::SetLeft(this->Panel4, *(_DWORD *)(v8 + 16) + ExceptionList - 5);
  switch ( v6 )
  {
    case 1:
      v28 = 1;
      Controls::TControl::SetVisible(this->Panel4, 1);
      Controls::TControl::SetVisible(this->ListBox1, 1);
      Controls::TControl::SetVisible(this->ListBox2, 1);
      Controls::TControl::SetVisible(this->ListBox3, 1);
      Controls::TControl::SetText(this->L1, (const int)" Код         РЗУ                       PQ              Вых.      СДА            CP              Код  Операция Код Источник");
      Controls::TControl::SetText(this->L11, (const int)"I8-6  сдвиг  загрузка   сдвиг   загрузка   Y   PR0   PR7   PQ0   PQ7       I5-3       АЛУ       I2-0    R    S  ");
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 0     х             нет         нет         F->Q        F    x        x         x          x",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 1     х             нет         х             нет          F    x        x         x          x",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 2     нет         F->B       х             нет          A    x        x         x          x",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 3     нет         F->B       х             нет          F    x         x         x         x",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 4     вправо   F/2->B   вправо   Q/2->Q   F    F0       вход   Q0      вход",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 5     вправо   F/2->B   х             нет          F    F0       вход   Q0      x",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 6     влево     2F->B     влево     2Q->B     F    вход   F7       вход   Q7",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 7     влево     2F->B     х             нет          F    вход   F7       x         Q7",
        v30);
      Controls::TControl::SetWidth(this->Panel4, 507);
      break;
    case 2:
      v28 = 3;
      Controls::TControl::SetText(this->L1, (const int)"   Регистры");
      Controls::TControl::SetText(this->L11, 0);
      for ( i = 0; i != 16; ++i )
      {
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(**(_DWORD **)(this + 4 * i + 1952) + 80))(*(_DWORD *)(this + 4 * i + 1952)) == 1 )
        {
          Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * i + 1952));
          Sysutils::Trim(v24);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v25,
            v30);
          Sysutils::IntToStr(i);
          System::__linkproc__ LStrCat3((int)&v23, " ", v22[1]);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox4 + 212))(
            this->ListBox4,
            v23,
            v30);
        }
      }
      Controls::TControl::SetWidth(this->Panel4, 100);
      if ( (*(int (__fastcall **)(_DWORD))(*this->ListBox1 + 200))(this->ListBox1) >= 1 )
        goto LABEL_15;
      goto LABEL_8;
    case 3:
      Controls::TControl::SetVisible(this->ListBox1, 1);
      v28 = 6;
      Controls::TControl::SetText(this->L1, (const int)"   Регистры");
      Controls::TControl::SetText(this->L11, 0);
      for ( i = 0; i != 16; ++i )
      {
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(**(_DWORD **)(this + 4 * i + 1952) + 80))(*(_DWORD *)(this + 4 * i + 1952)) == 1 )
        {
          Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * i + 1952));
          Sysutils::Trim(v21);
          (*(void (__fastcall **)(_DWORD, void *, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v22[0],
            v30);
          Sysutils::IntToStr(i);
          System::__linkproc__ LStrCat3((int)&v20, " ", v19);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox4 + 212))(
            this->ListBox4,
            v20,
            v30);
        }
      }
      Controls::TControl::SetWidth(this->Panel4, 100);
      if ( (*(int (__fastcall **)(_DWORD))(*this->ListBox1 + 200))(this->ListBox1) < 1 )
      {
LABEL_8:
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48A430[0], "Необходимо выполнить инициализацию регистров", "Внимание", 0);
      }
      else
      {
LABEL_15:
        Controls::TControl::SetVisible(this->Panel4, 1);
        Controls::TControl::SetVisible(this->ListBox1, 1);
      }
      break;
    case 4:
    case 5:
    case 14:
    case 15:
    case 16:
    case 17:
      Controls::TControl::SetVisible(this->Panel4, 0);
      if ( v27 )
      {
        v27 = 0;
        System::__linkproc__ LStrLAsg(v29, "0");
      }
      else
      {
        v27 = 1;
        System::__linkproc__ LStrLAsg(v29, "1");
      }
      v28 = v6;
      sub_46FE70(*(Controls::TControl **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 1456));
      *(_DWORD *)(this->HeaderControl2 + 12) = v27;
      break;
    case 6:
      Controls::TControl::SetVisible(this->Panel4, 1);
      Controls::TControl::SetVisible(this->ListBox1, 1);
      v28 = 2;
      Controls::TControl::SetText(this->L1, (const int)"Микрокод     Вид сдвига");
      Controls::TControl::SetText(this->L11, (const int)"SC1 SC0           ");
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  0   0   логический",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  0   1   циклический",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  1   0   циклический двойного слова",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  1   1   арифметический двойного слова",
        v30);
      Controls::TControl::SetWidth(this->Panel4, 220);
      break;
    case 7:
    case 8:
    case 9:
      Controls::TControl::SetVisible(this->Panel4, 1);
      Controls::TControl::SetVisible(this->ListBox1, 1);
      v28 = 7;
      Controls::TControl::SetText(this->L1, (const int)"  Микрокод   Режим работы");
      Controls::TControl::SetText(this->L11, (const int)"^CS^W^EA           ");
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  0   0    1   запись данных",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  0   1    1   чтение данных",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  1   0    0   хр. дан., зап. адр.",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  1   0    1   хранение данных",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  1   1    0   хр. дан., зап. адр.",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  1   1    1   хранение данных",
        v30);
      Controls::TControl::SetWidth(this->Panel4, 160);
      break;
    case 10:
      v28 = 10;
      Controls::TControl::SetVisible(this->Panel4, 1);
      Controls::TControl::SetText(this->L1, (const int)"  Введите ");
      Controls::TControl::SetText(this->L11, (const int)"  данные:");
      Controls::TControl::SetVisible(this->ComboBox1, 1);
      LOBYTE(v9) = 1;
      (*(void (__fastcall **)(_DWORD, int))(*this->ComboBox1 + 100))(this->ComboBox1, v9);
      (*(void (__fastcall **)(_DWORD))(*this->ComboBox1 + 196))(this->ComboBox1);
      Controls::TControl::SetVisible(this->ListBox1, 0);
      Controls::TControl::SetWidth(this->Panel4, 90);
      break;
    case 11:
      Controls::TControl::SetVisible(this->Panel4, 1);
      Controls::TControl::SetVisible(this->ListBox1, 1);
      v28 = 11;
      Controls::TControl::SetText(this->L1, (const int)"                 Микроинструкции");
      Controls::TControl::SetText(this->L11, (const int)"Код  Мнемонтика         Функция");
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 0     JZ          Переход по нулевому адресу",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 1     CJS        УП к подМПр",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 2     JMAP     Переход по адресу из ПНА",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 3     CJP        УП по адресу из РМК",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 4     PUSH    Загрузка СТЕКА и усл. загр. РА/СЦ ",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 5     JSRP     УП из двух подМПр",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 6     CJV        УП по векторному адресу",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 7     JRP        УП по ад. выбир-му из РА/СЦ или РМК",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 8     RFCT     Повторение цикла, если (РА/СЦ)<>0",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " 9     RPCT     Повторение ад. из РМК пока (РА/СЦ)<>0",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " A     CRPN    Усл. возврат из подМПр",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " B     CJPP      УП по ад. из РМК и вытал. из СТЕКА",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " C     LDCT     Загрузка счётчика и продолжение",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " D     LOOP     Проверка усл. окончания цикла",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " E     CONT     Продолжить",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        " F     TWB       Перех. по одному из трёх направлений",
        v30);
      Controls::TControl::SetWidth(this->Panel4, 290);
      break;
    case 12:
    case 13:
      Controls::TControl::SetVisible(this->Panel4, 1);
      Controls::TControl::SetVisible(this->ListBox1, 1);
      v28 = 12;
      Controls::TControl::SetText(this->L1, (const int)"  Микрокод     Признак");
      Controls::TControl::SetText(this->L11, (const int)"  A1 A0   U         ^CC  ");
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  0   0    0           ^Z",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  0   0    1            Z",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  0   1    0          ^F15",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  0   1    1           F15",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  1   0    0          ^OVR",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  1   0    1           OVR",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  1   1    0          ^C16",
        v30);
      (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
        this->ListBox1,
        "  1   1    1           C16",
        v30);
      Controls::TControl::SetWidth(this->Panel4, 120);
      break;
    default:
      break;
  }
  v10 = this->ListBox1;
  v10[3] = v28;
  (*(void (__fastcall **)(_DWORD *, _DWORD))(*v10 + 208))(v10, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->ListBox2 + 208))(this->ListBox2, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->ListBox3 + 208))(this->ListBox3, 0);
  v11 = this->ListBox1;
  if ( *((_DWORD *)v11 + 139) )
  {
    ItemHeight = Stdctrls::TCustomListBox::GetItemHeight(this->ListBox1);
    Controls::TControl::SetHeight(v11, 8 * ItemHeight + 5);
  }
  else
  {
    ExceptionList = (*(int (__fastcall **)(_DWORD))(**(_DWORD **)(this->ListBox1 + 536) + 20))(*(_DWORD *)(this->ListBox1 + 536));
    v13 = Stdctrls::TCustomListBox::GetItemHeight(v11);
    Controls::TControl::SetHeight(v11, v13 * ExceptionList + 5);
  }
  if ( v6 == 1 )
    Controls::TControl::SetWidth(this->ListBox1, 350);
  else
    Controls::TControl::SetWidth(this->ListBox1, *(_DWORD *)(this->Panel4 + 72) - 5);
  Controls::TControl::SetHeight(this->ListBox2, *(_DWORD *)(this->ListBox1 + 76));
  Controls::TControl::SetHeight(this->ListBox3, *(_DWORD *)(this->ListBox1 + 76));
  Controls::TControl::SetTop(this->ListBox2, *(_DWORD *)(this->ListBox1 + 68));
  Controls::TControl::SetTop(this->ListBox3, *(_DWORD *)(this->ListBox1 + 68));
  if ( v6 == 10 )
    Controls::TControl::SetHeight(this->Panel4, 60);
  else
    Controls::TControl::SetHeight(this->Panel4, *(_DWORD *)(this->ListBox1 + 76) + 30);
  __writefsdword(0, (unsigned int)v16);
  v18 = &loc_483767;
  System::__linkproc__ LStrArrayClr(&v19, 2);
  System::__linkproc__ LStrClr(&v21);
  System::__linkproc__ LStrArrayClr(v22, 3);
  System::__linkproc__ LStrClr(&v24);
  System::__linkproc__ LStrClr(&v25);
  return System::__linkproc__ LStrClr(v29);
}
```

## `ComboBox1DblClick` — `TFormPerforator000000` @ `0x484344`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Panel4/ComboBox1` (TComboBox) → `OnDblClick`
- Компоненты: `ComboBox1`, `Panel4`
- Строки:
  - `0`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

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
  v4[1] = (unsigned int)&loc_4843DA;
  v4[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v4);
  Controls::TControl::GetText(this->ComboBox1);
  System::__linkproc__ LStrCopy(&v8);
  System::__linkproc__ LStrCat3((int)&v9, "0", v8);
  sub_46FE70(*(Controls::TControl **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 1456));
  Controls::TControl::SetVisible(this->Panel4, 0);
  __writefsdword(0, v4[0]);
  v5 = (int *)&loc_4843E1;
  System::__linkproc__ LStrArrayClr(&v7, 2);
  return System::__linkproc__ LStrClr(&v9);
}
```

## `ComboBox1KeyPress` — `TFormPerforator000000` @ `0x4843f4`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Panel4/ComboBox1` (TComboBox) → `OnKeyPress`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall ComboBox1KeyPress@<eax>(_BYTE *this@<ecx>, int a2@<ebx>)
{
  int result; // eax

  if ( *this == 13 )
    return ComboBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a2);
  return result;
}
```

## `L1DblClick` — `TFormPerforator000000` @ `0x484404`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Panel4/L1` (TLabel) → `OnDblClick` — Caption: ` Код         РЗУ                       PQ              Вых.      СДА            CP              Код  Операция Код Источник`
- Компоненты: `ListBox1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall L1DblClick@<eax>(int this@<eax>, int a2@<ebx>)
{
  if ( *(_BYTE *)(this->ListBox1 + 87) == 1 )
    return TFormPerforator000000_ListBox1DblClick(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  else
    return ComboBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a2);
}
```

## `L11DblClick` — `TFormPerforator000000` @ `0x484428`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Panel4/L11` (TLabel) → `OnDblClick` — Caption: `I8-6  сдвиг  загрузка   сдвиг   загрузка   Y   PR0   PR7   PQ0   PQ7       I5-3       АЛУ       I2-0    R    S  `
- Компоненты: `ListBox1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall L11DblClick@<eax>(int this@<eax>, int a2@<ebx>)
{
  if ( *(_BYTE *)(this->ListBox1 + 87) == 1 )
    return TFormPerforator000000_ListBox1DblClick(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  else
    return ComboBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a2);
}
```

## `ListBox1DblClick` — `TFormPerforator000000` @ `0x48444c`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Panel4/ListBox1` (TListBox) → `OnDblClick`
- Компоненты: `ListBox1`, `ListBox2`, `ListBox3`, `ListBox4`, `Panel4`
- Строки:
  - `0`
  - `1`
  - `2`
  - `3`
  - `4`
  - `5`
  - `6`
  - `7`
  - `8`
  - `9`
  - `A`
  - `B`
  - `C`
  - `D`
  - `E`
  - `F`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall ListBox1DblClick(int this)
{
  _DWORD *v2; // eax
  int v3; // esi
  int v4; // edi
  int v5; // ecx
  int v7; // [esp-10h] [ebp-60h]
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-Ch] [ebp-5Ch] BYREF
  void *v9; // [esp-8h] [ebp-58h]
  int *v10; // [esp-4h] [ebp-54h]
  void *v11; // [esp+0h] [ebp-50h]
  int v12; // [esp+Ch] [ebp-44h] BYREF
  _DWORD v13[3]; // [esp+10h] [ebp-40h] BYREF
  _DWORD v14[2]; // [esp+1Ch] [ebp-34h] BYREF
  int v15; // [esp+24h] [ebp-2Ch] BYREF
  int v16; // [esp+2Ch] [ebp-24h] BYREF
  int v17; // [esp+34h] [ebp-1Ch] BYREF
  _DWORD v18[2]; // [esp+3Ch] [ebp-14h] BYREF
  int v19; // [esp+44h] [ebp-Ch]
  int v20; // [esp+48h] [ebp-8h]
  _BYTE v21[4]; // [esp+4Ch] [ebp-4h] BYREF
  int savedregs; // [esp+50h] [ebp+0h] BYREF

  v10 = &savedregs;
  v9 = &loc_484821;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  v2 = this->ListBox1;
  v3 = v2[3];
  v4 = (*(int (__fastcall **)(_DWORD *, _DWORD))(*v2 + 204))(v2, *v2);
  v20 = (*(int (__fastcall **)(_DWORD))(*this->ListBox2 + 204))(this->ListBox2);
  v19 = (*(int (__fastcall **)(_DWORD))(*this->ListBox3 + 204))(this->ListBox3);
  if ( v3 == 3 || v3 == 6 )
  {
    sub_41AF48(*(Classes::TStrings **)(this->ListBox4 + 536), v4);
    v4 = Sysutils::StrToInt(v18[1]);
    switch ( v4 )
    {
      case 0:
        System::__linkproc__ LStrLAsg(v21, "0");
        break;
      case 1:
        System::__linkproc__ LStrLAsg(v21, "1");
        break;
      case 2:
        System::__linkproc__ LStrLAsg(v21, "2");
        break;
      case 3:
        System::__linkproc__ LStrLAsg(v21, "3");
        break;
      case 4:
        System::__linkproc__ LStrLAsg(v21, "4");
        break;
      case 5:
        System::__linkproc__ LStrLAsg(v21, "5");
        break;
      case 6:
        System::__linkproc__ LStrLAsg(v21, "6");
        break;
      case 7:
        System::__linkproc__ LStrLAsg(v21, "7");
        break;
      case 8:
        System::__linkproc__ LStrLAsg(v21, "8");
        break;
      case 9:
        System::__linkproc__ LStrLAsg(v21, "9");
        break;
      case 10:
        System::__linkproc__ LStrLAsg(v21, "A");
        break;
      case 11:
        System::__linkproc__ LStrLAsg(v21, "B");
        break;
      case 12:
        System::__linkproc__ LStrLAsg(v21, "C");
        break;
      case 13:
        System::__linkproc__ LStrLAsg(v21, "D");
        break;
      case 14:
        System::__linkproc__ LStrLAsg(v21, "E");
        break;
      case 15:
        System::__linkproc__ LStrLAsg(v21, "F");
        break;
      default:
        break;
    }
  }
  switch ( (char)v3 )
  {
    case 1:
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v18;
      sub_41AF48(*(Classes::TStrings **)(this->ListBox1 + 536), v4);
      System::__linkproc__ LStrCopy(ExceptionList);
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v18[0];
      sub_41AF48(*(Classes::TStrings **)(this->ListBox2 + 536), v20);
      System::__linkproc__ LStrCopy(&v17);
      v7 = v17;
      sub_41AF48(*(Classes::TStrings **)(this->ListBox3 + 536), v19);
      System::__linkproc__ LStrCopy(&v16);
      System::__linkproc__ LStrCatN(v21, 3, v5, v7, v16);
      break;
    case 2:
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v21;
      sub_41AF48(*(Classes::TStrings **)(this->ListBox1 + 536), v4);
      sub_479084(v14[1], &v15);
      System::__linkproc__ LStrCopy(ExceptionList);
      break;
    case 7:
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v21;
      sub_41AF48(*(Classes::TStrings **)(this->ListBox1 + 536), v4);
      sub_479084(v13[2], v14);
      System::__linkproc__ LStrCopy(ExceptionList);
      break;
    case 11:
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v21;
      sub_41AF48(*(Classes::TStrings **)(this->ListBox1 + 536), v4);
      System::__linkproc__ LStrCopy(ExceptionList);
      break;
    case 12:
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v21;
      sub_41AF48(*(Classes::TStrings **)(this->ListBox1 + 536), v4);
      sub_479084(v12, v13);
      System::__linkproc__ LStrCopy(ExceptionList);
      break;
    default:
      break;
  }
  sub_46FE70(*(Controls::TControl **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 1456));
  Controls::TControl::SetVisible(this->Panel4, 0);
  __writefsdword(0, (unsigned int)v9);
  v11 = &loc_484828;
  System::__linkproc__ LStrArrayClr(&v12, 14);
  return System::__linkproc__ LStrClr(v21);
}
```

## `Panel4DblClick` — `TFormPerforator000000` @ `0x4848f0`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Panel4` (TPanel) → `OnDblClick`
- Компоненты: `ListBox1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall Panel4DblClick@<eax>(int this@<eax>, int a2@<ebx>)
{
  if ( *(_BYTE *)(this->ListBox1 + 87) == 1 )
    return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  else
    return ComboBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a2);
}
```

## `ListBox1KeyPress` — `TFormPerforator000000` @ `0x484914`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Panel4/ListBox1` (TListBox) → `OnKeyPress`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall ListBox1KeyPress(int this, int a2, _BYTE *a3)
{
  int result; // eax

  if ( *a3 == 13 )
    return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  return result;
}
```

## `lRegName1Click` — `TFormPerforator000000` @ `0x484924`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)

```c
int __fastcall lRegName1Click(int result, int a2)
{
  int v2; // edi
  int v3; // esi
  int i; // ebx
  int v5; // edx
  int v6; // edx

  v2 = a2;
  v3 = result;
  for ( i = 0; i != 16; ++i )
  {
    if ( v2 == *(_DWORD *)(v3 + 4 * i + 1824) )
    {
      LOBYTE(a2) = 1;
      (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(v3 + 4 * i + 1952) + 100))(*(_DWORD *)(v3 + 4 * i + 1952), a2);
      LOBYTE(v5) = 1;
      (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(v3 + 4 * i + 1648) + 100))(*(_DWORD *)(v3 + 4 * i + 1648), v5);
      LOBYTE(v6) = 1;
      (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(v3 + 4 * i + 1712) + 100))(*(_DWORD *)(v3 + 4 * i + 1712), v6);
      result = unknown_libname_438(*(_DWORD *)(*(_DWORD *)(v3 + 4 * i + 1888) + 104), *(_DWORD *)(v3 + 3132));
    }
  }
  return result;
}
```

## `lRegED1Click` — `TFormPerforator000000` @ `0x484980`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)

```c
int __fastcall lRegED1Click(int result, int a2)
{
  int v3; // esi
  int i; // ebx
  int v5; // edi

  v3 = result;
  for ( i = 0; i != 16; ++i )
  {
    v5 = *(_DWORD *)(v3 + 4 * i + 1952);
    if ( a2 == v5 )
    {
      (*(void (**)(void))(*(_DWORD *)v5 + 100))();
      (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(v3 + 4 * i + 1648) + 100))(
        *(_DWORD *)(v3 + 4 * i + 1648),
        0);
      (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(v3 + 4 * i + 1712) + 100))(
        *(_DWORD *)(v3 + 4 * i + 1712),
        0);
      result = unknown_libname_438(*(_DWORD *)(*(_DWORD *)(v3 + 4 * i + 1888) + 104), *(_DWORD *)(v3 + 3128));
    }
  }
  return result;
}
```

## `HeaderControl2MouseMove` — `TFormPerforator000000` @ `0x4849dc`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/HeaderControl2` (THeaderControl) → `OnMouseMove`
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
  v16[1] = (unsigned int)&loc_484B1E;
  v16[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v16);
  System::__linkproc__ LStrLAsg(&v19, *(_DWORD *)(this + 1544));
  v6 = sub_419E18(*(_DWORD *)(this->HeaderControl2 + 520));
  if ( v6 - 1 >= 0 )
  {
    v7 = v6;
    v8 = 0;
    do
    {
      v9 = sub_419E18(*(_DWORD *)(this->HeaderControl2 + 520));
      v10 = (Comctrls::THeaderSection *)sub_43A3AC(
                                          *(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520),
                                          v9 - 1);
      if ( Comctrls::THeaderSection::GetLeft(v10) < a4
        || (v11 = (Comctrls::THeaderSection *)sub_43A3AC(
                                                *(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520),
                                                v8),
            Comctrls::THeaderSection::GetLeft(v11) < a4)
        && (v12 = (Comctrls::THeaderSection *)sub_43A3AC(
                                                *(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520),
                                                v8 + 1),
            Comctrls::THeaderSection::GetLeft(v12) > a4) )
      {
        v13 = sub_43A3AC(*(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520), v8);
        System::__linkproc__ LStrAsg(this + 1544, *(_DWORD *)(v13 + 12));
      }
      ++v8;
      --v7;
    }
    while ( v7 );
  }
  v18[0] = a4;
  v18[1] = a5;
  System::__linkproc__ LStrCmp(v19, *(_DWORD *)(this + 1544));
  if ( !v14 )
    Forms::TApplication::ActivateHint(*off_48A430[0], v18);
  __writefsdword(0, v16[0]);
  v17 = (int *)&loc_484B25;
  return System::__linkproc__ LStrClr(&v19);
}
```

## `ListBox2DblClick` — `TFormPerforator000000` @ `0x484b30`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Panel4/ListBox2` (TListBox) → `OnDblClick`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int ListBox2DblClick()
{
  return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
}
```

## `ListBox3DblClick` — `TFormPerforator000000` @ `0x484b3c`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Panel4/ListBox3` (TListBox) → `OnDblClick`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int ListBox3DblClick()
{
  return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
}
```

## `ListBox2KeyPress` — `TFormPerforator000000` @ `0x484b48`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Panel4/ListBox2` (TListBox) → `OnKeyPress`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall ListBox2KeyPress(int this, int a2, _BYTE *a3)
{
  int result; // eax

  if ( *a3 == 13 )
    return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  return result;
}
```

## `ListBox3KeyPress` — `TFormPerforator000000` @ `0x484b58`

- Привязан: `FormPerforator000000/PageControl1/TabSheet1/Panel4/ListBox3` (TListBox) → `OnKeyPress`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall ListBox3KeyPress(int this, int a2, _BYTE *a3)
{
  int result; // eax

  if ( *a3 == 13 )
    return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  return result;
}
```

## `lRegED1Change` — `TFormPerforator000000` @ `0x484b68`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Строки:
  - `:`

```c
int __usercall lRegED1Change@<eax>(int this@<eax>, int a2@<edx>, int a3@<ebx>, int a4@<edi>, int a5@<esi>)
{
  int i; // ebx
  unsigned int v8[2]; // [esp-18h] [ebp-24h] BYREF
  int *v9; // [esp-10h] [ebp-1Ch]
  int v10; // [esp-Ch] [ebp-18h]
  int v11; // [esp-8h] [ebp-14h]
  int v12; // [esp-4h] [ebp-10h]
  int v13; // [esp+0h] [ebp-Ch] BYREF
  int v14; // [esp+4h] [ebp-8h] BYREF
  int v15; // [esp+8h] [ebp-4h]
  int savedregs; // [esp+Ch] [ebp+0h] BYREF

  v14 = 0;
  v13 = 0;
  v12 = a3;
  v11 = a5;
  v10 = a4;
  v15 = a2;
  v9 = &savedregs;
  v8[1] = (unsigned int)&loc_484BEA;
  v8[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v8);
  for ( i = 0; i != 16; ++i )
  {
    if ( *(_DWORD *)(this + 4 * i + 1952) == v15 )
    {
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * i + 1952));
      Sysutils::Trim(v13);
      System::__linkproc__ LStrCat((int)&v14, ":");
      Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * i + 1888), v14);
    }
  }
  __writefsdword(0, v8[0]);
  v9 = (int *)&loc_484BF1;
  System::__linkproc__ LStrClr(&v13);
  return System::__linkproc__ LStrClr(&v14);
}
```

## `N17Click` — `TFormPerforator000000` @ `0x484c04`

- Привязан: `FormPerforator000000/MainMenu1/N15/N17` (TMenuItem) → `OnClick` — Caption: `Вариант задания`

```c
int N17Click()
{
  return Forms::TCustomForm::Show((Forms::TCustomForm *)*off_48A410);
}
```

## `SpeedButton1Click` — `TFormPerforator000000` @ `0x484c14`

- Привязан: `FormPerforator000000/Panel39/SpeedButton1` (TSpeedButton) → `OnClick` — Hint: `Сброс|Сброс`

```c
// attributes: thunk
int __fastcall TFormPerforator000000_SpeedButton1Click(Controls::TWinControl *this)
{
  return MenuResetClick(this);
}
```

## `Action1Execute` — `TFormPerforator000000` @ `0x484c1c`

- Привязан: `FormPerforator000000/ActionList1/Action1` (TAction) → `OnExecute` — Caption: `Action1`
- Строки:
  - `Word.Basic`
  - `ФЕДЕРАЛЬНОЕ АГЕНСТВО ПО ОБРАЗОВАНИЮ`
  - `высшего профессионального образования`
  - `ВЯТСКИЙ ГОСУДАРСТВЕННЫЙ УНИВЕРСИТЕТ`
  - `Факультет автоматики и вычислительной техники`
  - `Кафедра Электронные вычислительные машины`
  - `ОТЧЁТ`
  - `по лабораторной работе №3 (4) `
  - `"Вычислительное устройство (Учебная ЭВМ)"`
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
  - `I8-0`
  - `A`
  - `B`
  - `C0`
  - `^OE`
  - `SC`
  - `^CS`
  - `^W`
  - `^EA`
  - `D11-0`
  - `I3-0`
  - `U`
  - `^CCE`
  - `^RLD`
  - `^0E`
  - `ОЗУ:`
  - `ОЗУ`
  - `Комментарий`
  - `0000`
  - `000000`
  - `0000000000000000`
  - `ПНА и ПА:`
  - `ПНА`
  - `ПА`
  - `00`
  - `000`
  - `00000000`
  - `Выводы:`

```c
int __fastcall Action1Execute(_DWORD *this)
{
  int v1; // eax
  int v2; // eax
  _DWORD *v3; // ebx
  int v4; // esi
  _DWORD *v5; // ebx
  int v6; // esi
  _DWORD *v7; // ebx
  int v8; // esi
  _DWORD *v9; // ebx
  int v10; // esi
  _DWORD *v11; // ebx
  int v12; // esi
  _DWORD *v13; // ebx
  int v14; // esi
  _DWORD *v15; // ebx
  int v16; // esi
  _DWORD *v17; // ebx
  int v18; // esi
  _DWORD *v19; // ebx
  int v20; // esi
  _DWORD *v21; // ebx
  int v22; // esi
  _DWORD *v23; // ebx
  int v24; // esi
  _DWORD *v25; // ebx
  int v26; // esi
  _DWORD *v27; // ebx
  int v28; // esi
  _DWORD *v29; // ebx
  int v30; // esi
  _DWORD *v31; // ebx
  int v32; // esi
  _DWORD *v33; // ebx
  int v34; // esi
  _DWORD *v35; // ebx
  int v36; // esi
  _DWORD *v37; // ebx
  int v38; // esi
  _DWORD *v39; // ebx
  int v40; // eax
  _DWORD *v41; // ebx
  char v42; // zf
  int v43; // esi
  _DWORD *v44; // ebx
  int v45; // esi
  _DWORD *v46; // ebx
  int v47; // eax
  _DWORD *v48; // ebx
  int v49; // esi
  _DWORD *v50; // ebx
  int v51; // eax
  _DWORD *v52; // ebx
  int v53; // esi
  _DWORD *v54; // ebx
  int ExceptionList; // [esp-Ch] [ebp-10ACh] BYREF
  void *v57; // [esp-8h] [ebp-10A8h]
  int *v58; // [esp-4h] [ebp-10A4h]
  void *v59; // [esp+0h] [ebp-10A0h]
  int v60; // [esp+Ch] [ebp-1094h] BYREF
  int v61; // [esp+10h] [ebp-1090h] BYREF
  int v62[2]; // [esp+14h] [ebp-108Ch] BYREF
  int v63; // [esp+1Ch] [ebp-1084h] BYREF
  int v64[2]; // [esp+20h] [ebp-1080h] BYREF
  int v65; // [esp+28h] [ebp-1078h] BYREF
  int v66[2]; // [esp+2Ch] [ebp-1074h] BYREF
  int v67; // [esp+34h] [ebp-106Ch] BYREF
  int v68; // [esp+38h] [ebp-1068h] BYREF
  int v69[2]; // [esp+3Ch] [ebp-1064h] BYREF
  int v70; // [esp+44h] [ebp-105Ch] BYREF
  int v71[2]; // [esp+48h] [ebp-1058h] BYREF
  int v72; // [esp+50h] [ebp-1050h] BYREF
  int v73[2]; // [esp+54h] [ebp-104Ch] BYREF
  int v74; // [esp+5Ch] [ebp-1044h] BYREF
  int v75; // [esp+60h] [ebp-1040h] BYREF
  int v76; // [esp+64h] [ebp-103Ch] BYREF
  int v77[2]; // [esp+68h] [ebp-1038h] BYREF
  int v78; // [esp+70h] [ebp-1030h] BYREF
  int v79[2]; // [esp+74h] [ebp-102Ch] BYREF
  int v80; // [esp+7Ch] [ebp-1024h] BYREF
  int v81[2]; // [esp+80h] [ebp-1020h] BYREF
  int v82; // [esp+88h] [ebp-1018h] BYREF
  int v83; // [esp+8Ch] [ebp-1014h] BYREF
  int v84; // [esp+90h] [ebp-1010h] BYREF
  int v85; // [esp+94h] [ebp-100Ch] BYREF
  int v86; // [esp+98h] [ebp-1008h] BYREF
  int v87; // [esp+9Ch] [ebp-1004h] BYREF
  int v88; // [esp+A0h] [ebp-1000h] BYREF
  int v89; // [esp+A4h] [ebp-FFCh] BYREF
  int v90; // [esp+A8h] [ebp-FF8h] BYREF
  int v91; // [esp+ACh] [ebp-FF4h] BYREF
  int v92; // [esp+B0h] [ebp-FF0h] BYREF
  int v93; // [esp+B4h] [ebp-FECh] BYREF
  int v94; // [esp+B8h] [ebp-FE8h] BYREF
  int v95; // [esp+BCh] [ebp-FE4h] BYREF
  int v96; // [esp+C0h] [ebp-FE0h] BYREF
  int v97; // [esp+C4h] [ebp-FDCh] BYREF
  int v98; // [esp+C8h] [ebp-FD8h] BYREF
  int v99; // [esp+CCh] [ebp-FD4h] BYREF
  _DWORD v100[2]; // [esp+D0h] [ebp-FD0h] BYREF
  int v101; // [esp+D8h] [ebp-FC8h] BYREF
  _DWORD v102[1001]; // [esp+DCh] [ebp-FC4h] BYREF
  VARIANTARG pvarg; // [esp+1080h] [ebp-20h] BYREF
  int v104; // [esp+1090h] [ebp-10h]
  int v105; // [esp+1094h] [ebp-Ch]
  int v106; // [esp+1098h] [ebp-8h] BYREF
  _DWORD *v107; // [esp+109Ch] [ebp-4h]
  int savedregs; // [esp+10A0h] [ebp+0h] BYREF

  v107 = this;
  v58 = &savedregs;
  v57 = &loc_48713E;
  ExceptionList = (int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  Forms::TCustomForm::Show((Forms::TCustomForm *)*off_48A4A8);
  Comobj::CreateOleObject((const int)"Word.Basic");
  Variants::__linkproc__ VarFromDisp(&pvarg);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487160, ExceptionList);
  Forms::TScreen::SetCursor((Forms::TScreen *)*off_48A5A0);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487174, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48718C, 14);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "ФЕДЕРАЛЬНОЕ АГЕНСТВО ПО ОБРАЗОВАНИЮ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, nullsub_3);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "высшего профессионального образования");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "ВЯТСКИЙ ГОСУДАРСТВЕННЫЙ УНИВЕРСИТЕТ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Факультет автоматики и вычислительной техники");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Кафедра Электронные вычислительные машины");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "ОТЧЁТ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "по лабораторной работе №3 (4) ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487318, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "\"Вычислительное устройство (Учебная ЭВМ)\"");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487318, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Дисциплина: ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487318, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "\"Организация ЭВМ и систем\"");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487318, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Специальность:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487318, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, " 230101 (220100) - Вычислительные машины, комплексы, системы и сети");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487318, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48718C, 13);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4873F8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Выполнил:              студент группы ВМ-3");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "_________________________");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, " . .                .");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Проверил: Преподаватель кафедры ЭВМ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "______________________");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "К.Н. Гагарский");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48718C, 14);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487174, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Киров");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "2006");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, ExceptionList);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487504, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Вариант № ");
  v1 = (*(int (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(*off_48A410 + 760) + 204))(
         *(_DWORD *)(*off_48A410 + 760),
         **(_DWORD **)(*off_48A410 + 760));
  Sysutils::IntToStr(v1 + 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, v100[1]);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Задание: ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  switch ( (*(int (__fastcall **)(_DWORD))(**(_DWORD **)(*off_48A410 + 760) + 204))(*(_DWORD *)(*off_48A410 + 760)) )
  {
    case 0:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Определить остаток от деления числа X на число Y (X и Y - целые числа от 0 до 255)");
      break;
    case 1:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Вычислить: Y равный сумме i  при изменении i от 1 до N, где N может принимать значения от 1 до 22");
      break;
    case 2:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная с младшего (нулевого) разряда, цифра \"1\". Число X представлено 8-разрядным двоичным кодом");
      break;
    case 3:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Выполнить умножение: Z=XY (X и Y - целые числа от 0 до 255) путем Y-кратного суммирования множимого X");
      break;
    case 4:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Подсчитать число N комбинаций цифр \"01\" в 8-разрядном двоичном коде, начиная со старших разрядов");
      break;
    case 5:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Выполнить преобразование двоично-десятичного кода (8421) целого числа в диапазоне от 0 до 99 в двоичный код");
      break;
    case 6:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Подсчитать число N единиц в 8-разрядном двоичном коде X");
      break;
    case 7:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону младших разрядов (сдвиг логический)");
      break;
    case 8:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Выполнить умножение положительных чисел с фиксированной запятой методом \"младшими разрядами вперед\". Произведение представлено 16-разрядным, а множители 8-разрядными двоичными числами");
      break;
    case 9:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Подсчитать число одинаковых цифр, расположенных в одноименных разрядах xi  и yi 8-разрядных двоичных чисел X и Y");
      break;
    case 10:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг арифметический)");
      break;
    case 11:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная со старшего (седьмого) разряда, цифра \"0\"");
      break;
    case 12:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Подсчитать число N комбинаций цифр \"11\" в 8-разрядном двоичном коде, начиная с младших разрядов");
      break;
    case 13:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг логический)");
      break;
    case 14:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Выполнить умножение положительных чисел с фиксированной запятой методом \"старшими разрядами вперед\". Произведение представлено 16-разрядным, а множители - 8-разрядными двоичными числами");
      break;
    default:
      break;
  }
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, ".");
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "ГСА:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Mикропрограммa:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  ExceptionList = 18;
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487CD4, 2);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487CEC, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487174, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48718C, 9);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "МК");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D1C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "I8-0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "A");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "B");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "C0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "^OE");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "SC");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "^CS");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "^W");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "^EA");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "D11-0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "I3-0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "A");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "U");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "^CCE");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "C0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "^RLD");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "^0E");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  v2 = *(_DWORD *)(v107[364] + 2220) - 1;
  if ( v2 >= 0 )
  {
    v104 = *(_DWORD *)(v107[364] + 2220) - 1;
    v3 = &v102[v2];
    do
    {
      (*(void (__fastcall **)(_DWORD, int, _DWORD *))(**(_DWORD **)(v107[364] + 544) + 12))(
        *(_DWORD *)(v107[364] + 544),
        v104,
        v100);
      if ( unknown_libname_86(".", v100[0]) <= 0 )
      {
        *v3 = 1;
        v3[1] = 1;
      }
      else
      {
        *v3 = 0;
      }
      --v104;
      --v3;
    }
    while ( v104 != -1 );
  }
  v105 = *(_DWORD *)(v107[364] + 2220) - 1;
  if ( v105 >= 0 )
  {
    v4 = v105 + 1;
    v104 = 0;
    v5 = v102;
    do
    {
      if ( *v5 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v99);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v5;
      --v4;
    }
    while ( v4 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v6 = v105 + 1;
    v104 = 0;
    v7 = v102;
    do
    {
      if ( *v7 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v98);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v7;
      --v6;
    }
    while ( v6 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v8 = v105 + 1;
    v104 = 0;
    v9 = v102;
    do
    {
      if ( *v9 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v97);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v9;
      --v8;
    }
    while ( v8 );
  }
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v10 = v105 + 1;
    v104 = 0;
    v11 = v102;
    do
    {
      if ( *v11 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v96);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v11;
      --v10;
    }
    while ( v10 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v12 = v105 + 1;
    v104 = 0;
    v13 = v102;
    do
    {
      if ( *v13 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v95);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v13;
      --v12;
    }
    while ( v12 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v14 = v105 + 1;
    v104 = 0;
    v15 = v102;
    do
    {
      if ( *v15 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v94);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v15;
      --v14;
    }
    while ( v14 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v16 = v105 + 1;
    v104 = 0;
    v17 = v102;
    do
    {
      if ( *v17 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v93);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v17;
      --v16;
    }
    while ( v16 );
  }
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v18 = v105 + 1;
    v104 = 0;
    v19 = v102;
    do
    {
      if ( *v19 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v92);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v19;
      --v18;
    }
    while ( v18 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v20 = v105 + 1;
    v104 = 0;
    v21 = v102;
    do
    {
      if ( *v21 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v91);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v21;
      --v20;
    }
    while ( v20 );
  }
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v22 = v105 + 1;
    v104 = 0;
    v23 = v102;
    do
    {
      if ( *v23 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v90);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v23;
      --v22;
    }
    while ( v22 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v24 = v105 + 1;
    v104 = 0;
    v25 = v102;
    do
    {
      if ( *v25 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v89);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v25;
      --v24;
    }
    while ( v24 );
  }
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v26 = v105 + 1;
    v104 = 0;
    v27 = v102;
    do
    {
      if ( *v27 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v88);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v27;
      --v26;
    }
    while ( v26 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v28 = v105 + 1;
    v104 = 0;
    v29 = v102;
    do
    {
      if ( *v29 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v87);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v29;
      --v28;
    }
    while ( v28 );
  }
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v30 = v105 + 1;
    v104 = 0;
    v31 = v102;
    do
    {
      if ( *v31 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v86);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v31;
      --v30;
    }
    while ( v30 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v32 = v105 + 1;
    v104 = 0;
    v33 = v102;
    do
    {
      if ( *v33 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v85);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v33;
      --v32;
    }
    while ( v32 );
  }
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v34 = v105 + 1;
    v104 = 0;
    v35 = v102;
    do
    {
      if ( *v35 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v84);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v35;
      --v34;
    }
    while ( v34 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v36 = v105 + 1;
    v104 = 0;
    v37 = v102;
    do
    {
      if ( *v37 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v83);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v37;
      --v36;
    }
    while ( v36 );
  }
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v38 = v105 + 1;
    v104 = 0;
    v39 = v102;
    do
    {
      if ( *v39 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[364] + 544) + 12))(
          *(_DWORD *)(v107[364] + 544),
          v104,
          &v82);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v39;
      --v38;
    }
    while ( v38 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487E08, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "ОЗУ:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  ExceptionList = 2;
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487CD4, 2);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487CEC, v57);
  ExceptionList = 1;
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487E24, 100);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48718C, 9);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "ОЗУ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Комментарий");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  v40 = *(_DWORD *)(v107[243] + 2220) - 1;
  if ( v40 >= 0 )
  {
    v104 = *(_DWORD *)(v107[243] + 2220) - 1;
    v41 = &v102[v40];
    do
    {
      ExceptionList = (int)v81;
      (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[243] + 544) + 12))(
        *(_DWORD *)(v107[243] + 544),
        v104,
        &v80);
      System::__linkproc__ LStrCopy(ExceptionList);
      Sysutils::Trim(v81[0]);
      System::__linkproc__ LStrCmp(v81[1], "0000");
      if ( v42 )
        goto LABEL_118;
      ExceptionList = (int)v79;
      (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[243] + 544) + 12))(
        *(_DWORD *)(v107[243] + 544),
        v104,
        &v78);
      System::__linkproc__ LStrCopy(ExceptionList);
      Sysutils::Trim(v79[0]);
      System::__linkproc__ LStrCmp(v79[1], "000000");
      if ( v42
        || (ExceptionList = (int)v77,
            (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[243] + 544) + 12))(
              *(_DWORD *)(v107[243] + 544),
              v104,
              &v76),
            System::__linkproc__ LStrCopy(ExceptionList),
            Sysutils::Trim(v77[0]),
            System::__linkproc__ LStrCmp(v77[1], "0000000000000000"),
            v42) )
      {
LABEL_118:
        *v41 = 0;
      }
      else
      {
        *v41 = 1;
      }
      --v104;
      --v41;
    }
    while ( v104 != -1 );
  }
  v105 = *(_DWORD *)(v107[243] + 2220) - 1;
  if ( v105 >= 0 )
  {
    v43 = v105 + 1;
    v104 = 0;
    v44 = v102;
    do
    {
      if ( *v44 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[243] + 544) + 12))(
          *(_DWORD *)(v107[243] + 544),
          v104,
          &v75);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v44;
      --v43;
    }
    while ( v43 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  if ( v105 >= 0 )
  {
    v45 = v105 + 1;
    v104 = 0;
    v46 = v102;
    do
    {
      if ( *v46 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[243] + 544) + 12))(
          *(_DWORD *)(v107[243] + 544),
          v104,
          &v74);
        System::__linkproc__ LStrCopy(ExceptionList);
        while ( unknown_libname_86(".", v106) > 0 )
        {
          unknown_libname_86(".", v106);
          System::__linkproc__ LStrDelete(&v106);
        }
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v46;
      --v45;
    }
    while ( v45 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487E08, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "ПНА и ПА:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  ExceptionList = 2;
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487CD4, 2);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487CEC, v57);
  ExceptionList = 1;
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487E24, 100);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48718C, 9);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "ПНА");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "ПА");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  v47 = *(_DWORD *)(v107[244] + 2220) - 1;
  if ( v47 >= 0 )
  {
    v104 = *(_DWORD *)(v107[244] + 2220) - 1;
    v48 = &v102[v47];
    do
    {
      ExceptionList = (int)v73;
      (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[244] + 544) + 12))(
        *(_DWORD *)(v107[244] + 544),
        v104,
        &v72);
      System::__linkproc__ LStrCopy(ExceptionList);
      Sysutils::Trim(v73[0]);
      System::__linkproc__ LStrCmp(v73[1], "00");
      if ( v42 )
        goto LABEL_139;
      ExceptionList = (int)v71;
      (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[244] + 544) + 12))(
        *(_DWORD *)(v107[244] + 544),
        v104,
        &v70);
      System::__linkproc__ LStrCopy(ExceptionList);
      Sysutils::Trim(v71[0]);
      System::__linkproc__ LStrCmp(v71[1], "000");
      if ( v42
        || (ExceptionList = (int)v69,
            (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[244] + 544) + 12))(
              *(_DWORD *)(v107[244] + 544),
              v104,
              &v68),
            System::__linkproc__ LStrCopy(ExceptionList),
            Sysutils::Trim(v69[0]),
            System::__linkproc__ LStrCmp(v69[1], "00000000"),
            v42) )
      {
LABEL_139:
        *v48 = 0;
      }
      else
      {
        *v48 = 1;
      }
      --v104;
      --v48;
    }
    while ( v104 != -1 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  v105 = *(_DWORD *)(v107[244] + 2220) - 1;
  if ( v105 >= 0 )
  {
    v49 = v105 + 1;
    v104 = 0;
    v50 = v102;
    do
    {
      if ( *v50 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[244] + 544) + 12))(
          *(_DWORD *)(v107[244] + 544),
          v104,
          &v67);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v50;
      --v49;
    }
    while ( v49 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487D0C, 1);
  v51 = *(_DWORD *)(v107[245] + 2220) - 1;
  if ( v51 >= 0 )
  {
    v104 = *(_DWORD *)(v107[245] + 2220) - 1;
    v52 = &v102[v51];
    do
    {
      ExceptionList = (int)v66;
      (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[245] + 544) + 12))(
        *(_DWORD *)(v107[245] + 544),
        v104,
        &v65);
      System::__linkproc__ LStrCopy(ExceptionList);
      Sysutils::Trim(v66[0]);
      System::__linkproc__ LStrCmp(v66[1], "00");
      if ( v42 )
        goto LABEL_152;
      ExceptionList = (int)v64;
      (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[245] + 544) + 12))(
        *(_DWORD *)(v107[245] + 544),
        v104,
        &v63);
      System::__linkproc__ LStrCopy(ExceptionList);
      Sysutils::Trim(v64[0]);
      System::__linkproc__ LStrCmp(v64[1], "000");
      if ( v42
        || (ExceptionList = (int)v62,
            (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[245] + 544) + 12))(
              *(_DWORD *)(v107[245] + 544),
              v104,
              &v61),
            System::__linkproc__ LStrCopy(ExceptionList),
            Sysutils::Trim(v62[0]),
            System::__linkproc__ LStrCmp(v62[1], "00000000"),
            v42) )
      {
LABEL_152:
        *v52 = 0;
      }
      else
      {
        *v52 = 1;
      }
      --v104;
      --v52;
    }
    while ( v104 != -1 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  v105 = *(_DWORD *)(v107[245] + 2220) - 1;
  if ( v105 >= 0 )
  {
    v53 = v105 + 1;
    v104 = 0;
    v54 = v102;
    do
    {
      if ( *v54 == 1 )
      {
        ExceptionList = (int)&v106;
        (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(v107[245] + 544) + 12))(
          *(_DWORD *)(v107[245] + 544),
          v104,
          &v60);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487DFC, &v106);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
      }
      ++v104;
      ++v54;
      --v53;
    }
    while ( v53 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*off_48A4A8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487E08, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871D4, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, "Выводы:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487184, v57);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487F00, v57);
  Forms::TCustomForm::Close((Forms::TCustomForm *)*off_48A4A8);
  Forms::TScreen::SetCursor((Forms::TScreen *)*off_48A5A0);
  __writefsdword(0, (unsigned int)v57);
  v59 = &loc_487145;
  System::__linkproc__ LStrArrayClr(&v60, 51);
  System::__linkproc__ IntfClear(&v101);
  sub_40F944(&pvarg);
  return System::__linkproc__ LStrClr(&v106);
}
```

## `N16Click` — `TFormPerforator000000` @ `0x487f0c`

- Привязан: `FormPerforator000000/MainMenu1/N15/N16` (TMenuItem) → `OnClick` — Caption: `Содержание`; ShortCut: `F1`
- Строки:
  - `help.chm`

```c
HINSTANCE N16Click()
{
  HWND Handle; // eax

  Handle = (HWND)Controls::TWinControl::GetHandle(*(Controls::TWinControl **)(*off_48A430[0] + 68));
  return ShellExecuteA(Handle, nullptr, "help.chm", nullptr, nullptr, 1);
}
```
