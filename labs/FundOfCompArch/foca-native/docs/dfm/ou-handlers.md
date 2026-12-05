# `mou.exe` — полная декомпиляция UI-обработчиков

Декомпиляция всех обработчиков событий формы, восстановленных из DFM и RTTI. Псевдокод — Hex-Rays (IDA Pro 9.3), имена компонентов подставлены из DFM, строковые литералы раскодированы из CP1251.

- Бинарник: `mou.exe`
- SHA-256: `d7af8ffb0000000000000000000000000000000000000000000000000000000000`
- Image base: `0x400000`
- Обработчиков: **133**

## Формы

| Форма | Caption | ClientWidth×ClientHeight | Шрифт | Компонентов |
|---|---|---|---|---|
| `TForm1` | Трасса выполнения микропрограммы | None×None | MS Sans Serif -11 | 4 |
| `TFormPerforator000001` | Имитатор операционного устройства | 632×417 | MS Sans Serif -11 | 195 |
| `TVopros` | Вопросы | 476×192 | MS Sans Serif -11 | 6 |
| `TWaitForm` | Подождите... | 279×65 | MS Sans Serif -11 | 3 |
| `Tprovform` | Проверка | 276×227 | MS Sans Serif -11 | 13 |

## Индекс

| # | Обработчик | Класс | Адрес | Привязан к |
|---|---|---|---|---|
| 1 | `ComboBox1Change` | `Tprovform` | `0x479318` | `ComboBox1.OnChange` |
| 2 | `Button1Click` | `Tprovform` | `0x47a170` | `Button1.OnClick` |
| 3 | `Button2Click` | `Tprovform` | `0x47a728` | — |
| 4 | `FormCreate` | `Tprovform` | `0x47a984` | `provform.OnCreate` |
| 5 | `SpeedButton1Click` | `Tprovform` | `0x47a990` | `SpeedButton1.OnClick` |
| 6 | `FormCreate` | `TVopros` | `0x47b04c` | `Vopros.OnCreate` |
| 7 | `Button1Click` | `TVopros` | `0x47ba24` | `Button1.OnClick` |
| 8 | `Button2Click` | `TVopros` | `0x47bb98` | `Button2.OnClick` |
| 9 | `Button3Click` | `TVopros` | `0x47bc5c` | `Button3.OnClick` |
| 10 | `FormShow` | `TVopros` | `0x47bcd4` | `Vopros.OnShow` |
| 11 | `FormCreate` | `TFormPerforator000001` | `0x47d398` | `FormPerforator000001.OnCreate` |
| 12 | `ShowHint` | `TFormPerforator000001` | `0x47dd90` | — |
| 13 | `DoShowHint` | `TFormPerforator000001` | `0x47ddb8` | — |
| 14 | `MenuEnterMKClick` | `TFormPerforator000001` | `0x47e9f0` | `MenuEnterMK.OnClick` |
| 15 | `MenuExecMKClick` | `TFormPerforator000001` | `0x47eb24` | `MenuExecMK.OnClick` |
| 16 | `MenuExitClick` | `TFormPerforator000001` | `0x47ec8c` | `MenuExit.OnClick` |
| 17 | `LoadAll` | `TFormPerforator000001` | `0x47ec94` | — |
| 18 | `MenuOpenClick` | `TFormPerforator000001` | `0x47f844` | `MenuOpen.OnClick` |
| 19 | `SaveAll` | `TFormPerforator000001` | `0x47fb3c` | — |
| 20 | `MenuSaveAsClick` | `TFormPerforator000001` | `0x47ff48` | `MenuSaveAs.OnClick` |
| 21 | `MenuSaveClick` | `TFormPerforator000001` | `0x480180` | `MenuSave.OnClick` |
| 22 | `MenuAboutClick` | `TFormPerforator000001` | `0x480248` | `MenuAbout.OnClick` |
| 23 | `MenuResetClick` | `TFormPerforator000001` | `0x4802f8` | `MenuReset.OnClick` |
| 24 | `FormClose` | `TFormPerforator000001` | `0x480b10` | `FormPerforator000001.OnClose` |
| 25 | `MenuExecMKAndStepClick` | `TFormPerforator000001` | `0x480bc8` | `MenuExecMKAndStep.OnClick` |
| 26 | `Model` | `TFormPerforator000001` | `0x480e88` | `MenuExecMkAndStop.OnClick` |
| 27 | `MenuCutClick` | `TFormPerforator000001` | `0x481e10` | `MenuCut.OnClick` |
| 28 | `MenuCopyClick` | `TFormPerforator000001` | `0x481eac` | `MenuCopy.OnClick` |
| 29 | `MenuPasteClick` | `TFormPerforator000001` | `0x481ef8` | `MenuPaste.OnClick` |
| 30 | `MenuClearClick` | `TFormPerforator000001` | `0x481fa4` | `MenuClear.OnClick` |
| 31 | `MenuDelLineClick` | `TFormPerforator000001` | `0x482068` | `MenuDelLine.OnClick` |
| 32 | `MenuInsLineClick` | `TFormPerforator000001` | `0x4820e0` | `MenuInsLine.OnClick` |
| 33 | `MenuSetBreakpointClick` | `TFormPerforator000001` | `0x482158` | `MenuSetBreakpoint.OnClick` |
| 34 | `MenuExecMPClick` | `TFormPerforator000001` | `0x482164` | `MenuExecMP.OnClick` |
| 35 | `Timer1Timer` | `TFormPerforator000001` | `0x48233c` | `Timer1.OnTimer` |
| 36 | `MenuProgramResetClick` | `TFormPerforator000001` | `0x482384` | `MenuProgramReset.OnClick` |
| 37 | `MenuHiSpeedClick` | `TFormPerforator000001` | `0x482514` | `MenuHiSpeed.OnClick` |
| 38 | `MenuMedSpeedClick` | `TFormPerforator000001` | `0x482578` | `MenuMedSpeed.OnClick` |
| 39 | `MenuLoSpeedClick` | `TFormPerforator000001` | `0x4825dc` | `MenuLoSpeed.OnClick` |
| 40 | `SBOpenClick` | `TFormPerforator000001` | `0x482640` | `SBOpen.OnClick` |
| 41 | `SBSaveClick` | `TFormPerforator000001` | `0x482648` | `SBSave.OnClick` |
| 42 | `SBCopyClick` | `TFormPerforator000001` | `0x482650` | `SBCopy.OnClick` |
| 43 | `SBPasteClick` | `TFormPerforator000001` | `0x482658` | `SBPaste.OnClick` |
| 44 | `SBCutClick` | `TFormPerforator000001` | `0x482660` | `SBCut.OnClick` |
| 45 | `SBClearClick` | `TFormPerforator000001` | `0x482668` | `SBClear.OnClick` |
| 46 | `SBPlayClick` | `TFormPerforator000001` | `0x482670` | `SBPlay.OnClick` |
| 47 | `SBStepClick` | `TFormPerforator000001` | `0x482678` | `SBStep.OnClick` |
| 48 | `SBPauseClick` | `TFormPerforator000001` | `0x482680` | `SBPause.OnClick` |
| 49 | `SBStopClick` | `TFormPerforator000001` | `0x482688` | `SBStop.OnClick` |
| 50 | `MKMemo1DblClick` | `TFormPerforator000001` | `0x482690` | `MKMemo1.OnDblClick` |
| 51 | `SwitchModeClick` | `TFormPerforator000001` | `0x4826b8` | `SwitchMode.OnClick` |
| 52 | `FormResize` | `TFormPerforator000001` | `0x4826c0` | `FormPerforator000001.OnResize` |
| 53 | `MenuReportClick` | `TFormPerforator000001` | `0x48275c` | `MenuReport.OnClick` |
| 54 | `PopupCutClick` | `TFormPerforator000001` | `0x48287c` | `PopupCut.OnClick` |
| 55 | `PopupCopyClick` | `TFormPerforator000001` | `0x482884` | `PopupCopy.OnClick` |
| 56 | `PopupPasteClick` | `TFormPerforator000001` | `0x48288c` | `PopupPaste.OnClick` |
| 57 | `PopupClearClick` | `TFormPerforator000001` | `0x482894` | `PopupClear.OnClick` |
| 58 | `CheckEdit1` | `TFormPerforator000001` | `0x48289c` | — |
| 59 | `Edit1Enter` | `TFormPerforator000001` | `0x482940` | `Edit1.OnEnter` |
| 60 | `Edit1KeyUp` | `TFormPerforator000001` | `0x4829a0` | `Edit1.OnKeyUp` |
| 61 | `Edit1MouseDown` | `TFormPerforator000001` | `0x4829ac` | `Edit1.OnMouseDown` |
| 62 | `Edit1MouseUp` | `TFormPerforator000001` | `0x4829b8` | `Edit1.OnMouseUp` |
| 63 | `Edit1KeyDown` | `TFormPerforator000001` | `0x482b10` | `Edit1.OnKeyDown` |
| 64 | `Edit1Exit` | `TFormPerforator000001` | `0x482e40` | `Edit1.OnExit` |
| 65 | `HeaderControl2MouseDown` | `TFormPerforator000001` | `0x482ffc` | `HeaderControl2.OnMouseDown` |
| 66 | `ListBox1DblClick` | `TFormPerforator000001` | `0x484904` | `ListBox1.OnDblClick` |
| 67 | `Action1Execute` | `TFormPerforator000001` | `0x484d0c` | `Action1.OnExecute` |
| 68 | `Panel7Exit` | `TFormPerforator000001` | `0x4871d4` | `Panel7.OnExit` |
| 69 | `ListBox1KeyPress` | `TFormPerforator000001` | `0x4871e4` | `ListBox1.OnKeyPress` |
| 70 | `Button2Click` | `TFormPerforator000001` | `0x4871f4` | — |
| 71 | `MaskEdit1KeyPress` | `TFormPerforator000001` | `0x487204` | `MaskEdit1.OnKeyPress` |
| 72 | `MaskEdit1DblClick` | `TFormPerforator000001` | `0x487214` | `MaskEdit1.OnDblClick` |
| 73 | `Label19DblClick` | `TFormPerforator000001` | `0x487300` | `Label19.OnDblClick` |
| 74 | `RGd19Change` | `TFormPerforator000001` | `0x487348` | `RGd19.OnChange` |
| 75 | `FormMouseDown` | `TFormPerforator000001` | `0x4873f0` | `FormPerforator000001.OnMouseDown` |
| 76 | `Label20DblClick` | `TFormPerforator000001` | `0x487404` | `Label20.OnDblClick` |
| 77 | `Label21DblClick` | `TFormPerforator000001` | `0x48744c` | `Label21.OnDblClick` |
| 78 | `Label22DblClick` | `TFormPerforator000001` | `0x487494` | `Label22.OnDblClick` |
| 79 | `Label23DblClick` | `TFormPerforator000001` | `0x4874dc` | `Label23.OnDblClick` |
| 80 | `Label24DblClick` | `TFormPerforator000001` | `0x487524` | `Label24.OnDblClick` |
| 81 | `Label25DblClick` | `TFormPerforator000001` | `0x48756c` | `Label25.OnDblClick` |
| 82 | `Label26DblClick` | `TFormPerforator000001` | `0x4875b4` | `Label26.OnDblClick` |
| 83 | `Label38DblClick` | `TFormPerforator000001` | `0x4875fc` | `Label38.OnDblClick` |
| 84 | `Label39DblClick` | `TFormPerforator000001` | `0x487644` | `Label39.OnDblClick` |
| 85 | `Label40DblClick` | `TFormPerforator000001` | `0x48768c` | `Label40.OnDblClick` |
| 86 | `Label41DblClick` | `TFormPerforator000001` | `0x4876d4` | `Label41.OnDblClick` |
| 87 | `Label42DblClick` | `TFormPerforator000001` | `0x48771c` | `Label42.OnDblClick` |
| 88 | `Label43DblClick` | `TFormPerforator000001` | `0x487764` | `Label43.OnDblClick` |
| 89 | `Label44DblClick` | `TFormPerforator000001` | `0x4877ac` | `Label44.OnDblClick` |
| 90 | `Label45DblClick` | `TFormPerforator000001` | `0x4877f4` | `Label45.OnDblClick` |
| 91 | `Rgd20Change` | `TFormPerforator000001` | `0x48783c` | `Rgd20.OnChange` |
| 92 | `Rgd21Change` | `TFormPerforator000001` | `0x4878e4` | `Rgd21.OnChange` |
| 93 | `Rgd22Change` | `TFormPerforator000001` | `0x48798c` | `Rgd22.OnChange` |
| 94 | `Rgd23Change` | `TFormPerforator000001` | `0x487a34` | `Rgd23.OnChange` |
| 95 | `Rgd24Change` | `TFormPerforator000001` | `0x487adc` | `Rgd24.OnChange` |
| 96 | `Rgd25Change` | `TFormPerforator000001` | `0x487b84` | `Rgd25.OnChange` |
| 97 | `Rgd26Change` | `TFormPerforator000001` | `0x487c2c` | `Rgd26.OnChange` |
| 98 | `RGd38Change` | `TFormPerforator000001` | `0x487cd4` | `RGd38.OnChange` |
| 99 | `RGd39Change` | `TFormPerforator000001` | `0x487d7c` | `RGd39.OnChange` |
| 100 | `RGd40Change` | `TFormPerforator000001` | `0x487e24` | `RGd40.OnChange` |
| 101 | `RGd41Change` | `TFormPerforator000001` | `0x487ecc` | `RGd41.OnChange` |
| 102 | `RGd42Change` | `TFormPerforator000001` | `0x487f74` | `RGd42.OnChange` |
| 103 | `RGd43Change` | `TFormPerforator000001` | `0x48801c` | `RGd43.OnChange` |
| 104 | `RGd44Change` | `TFormPerforator000001` | `0x4880c4` | `RGd44.OnChange` |
| 105 | `RGd45Change` | `TFormPerforator000001` | `0x48816c` | `RGd45.OnChange` |
| 106 | `RGd19DblClick` | `TFormPerforator000001` | `0x488214` | `RGd19.OnDblClick` |
| 107 | `Rgd20DblClick` | `TFormPerforator000001` | `0x48825c` | `Rgd20.OnDblClick` |
| 108 | `Rgd21DblClick` | `TFormPerforator000001` | `0x4882a4` | `Rgd21.OnDblClick` |
| 109 | `Rgd22DblClick` | `TFormPerforator000001` | `0x4882ec` | `Rgd22.OnDblClick` |
| 110 | `Rgd23DblClick` | `TFormPerforator000001` | `0x488334` | `Rgd23.OnDblClick` |
| 111 | `Rgd24DblClick` | `TFormPerforator000001` | `0x48837c` | `Rgd24.OnDblClick` |
| 112 | `Rgd25DblClick` | `TFormPerforator000001` | `0x4883c4` | `Rgd25.OnDblClick` |
| 113 | `Rgd26DblClick` | `TFormPerforator000001` | `0x48840c` | `Rgd26.OnDblClick` |
| 114 | `RGd38DblClick` | `TFormPerforator000001` | `0x488454` | `RGd38.OnDblClick` |
| 115 | `RGd39DblClick` | `TFormPerforator000001` | `0x48849c` | `RGd39.OnDblClick` |
| 116 | `RGd40DblClick` | `TFormPerforator000001` | `0x4884e4` | `RGd40.OnDblClick` |
| 117 | `RGd41DblClick` | `TFormPerforator000001` | `0x48852c` | `RGd41.OnDblClick` |
| 118 | `RGd42DblClick` | `TFormPerforator000001` | `0x488574` | `RGd42.OnDblClick` |
| 119 | `RGd43DblClick` | `TFormPerforator000001` | `0x4885bc` | `RGd43.OnDblClick` |
| 120 | `RGd44DblClick` | `TFormPerforator000001` | `0x488604` | `RGd44.OnDblClick` |
| 121 | `RGd45DblClick` | `TFormPerforator000001` | `0x48864c` | `RGd45.OnDblClick` |
| 122 | `N13Click` | `TFormPerforator000001` | `0x488694` | `N13.OnClick` |
| 123 | `Action2Execute` | `TFormPerforator000001` | `0x4886a4` | `Action2.OnExecute` |
| 124 | `Button1Click` | `TFormPerforator000001` | `0x489164` | — |
| 125 | `N18Click` | `TFormPerforator000001` | `0x489178` | `N18.OnClick` |
| 126 | `HeaderControl2MouseMove` | `TFormPerforator000001` | `0x489188` | `HeaderControl2.OnMouseMove` |
| 127 | `N16Click` | `TFormPerforator000001` | `0x4892dc` | `N16.OnClick` |
| 128 | `L11DblClick` | `TFormPerforator000001` | `0x48930c` | `L11.OnDblClick` |
| 129 | `Panel7DblClick` | `TFormPerforator000001` | `0x489330` | `Panel7.OnDblClick` |
| 130 | `L1DblClick` | `TFormPerforator000001` | `0x489354` | `L1.OnDblClick` |
| 131 | `SpeedButton1Click` | `TFormPerforator000001` | `0x489378` | `SpeedButton1.OnClick` |
| 132 | `SBBreakPointClick` | `TFormPerforator000001` | `0x489380` | `SBBreakPoint.OnClick` |
| 133 | `N10Click` | `TFormPerforator000001` | `0x489388` | `N10.OnClick` |

## `ComboBox1Change` — `Tprovform` @ `0x479318`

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

## `Button1Click` — `Tprovform` @ `0x47a170`

- Привязан: `provform/Button1` (TButton) → `OnClick` — Caption: `Вычислить`
- Компоненты: `Edit1`, `Edit2`, `ComboBox1`, `Edit3`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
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
  int v13; // eax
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
  v19 = &loc_47A6D6;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    Controls::TControl::GetText(this->Edit1);
    Controls::TControl::GetText(this->Edit2);
    v43 = sub_46F6FC(v42);
    v3 = sub_46F6FC(v41);
  }
  else
  {
    Controls::TControl::GetText(this->Edit1);
    v43 = Sysutils::StrToInt(v38[1]);
    Controls::TControl::GetText(this->Edit2);
    v4 = Sysutils::StrToInt(v38[0]);
    v3 = v4;
    LOWORD(v4) = v43;
    sub_46F840(v4, 8, &v42, v20, v19, ExceptionList);
    sub_46F840(v3, 8, &v41, v20, v19, ExceptionList);
  }
  switch ( (*(int (__fastcall **)(_DWORD, _DWORD))(*this->ComboBox1 + 204))(
             this->ComboBox1,
             *this->ComboBox1) )
  {
    case 0:
      a2 = v43 % v3;
      sub_46F840(v43 % v3, 8, &v40, v21, v20, v19);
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
      sub_46F840(a2, 8, &v40, v21, v20, v19);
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
      sub_46F840(v3 * v43, 8, &v40, v21, v20, v19);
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
      v11 = sub_46F6FC(v35[0]);
      Sysutils::IntToStr(v11);
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v35[1];
      System::__linkproc__ LStrCopy(v34);
      v12 = sub_46F6FC(v34[0]);
      Sysutils::IntToStr(v12);
      System::__linkproc__ LStrCat3((int)&v39, v34[1], ExceptionList);
      v13 = Sysutils::StrToInt(v39);
      sub_46F840(v13, 8, &v40, v21, v20, v19);
      a2 = sub_46F6FC(v40);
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
      a2 = sub_46F6FC(v40);
      break;
    case 8:
    case 14:
      a2 = v3 * v43;
      sub_46F840(v3 * v43, 16, &v40, v21, v20, v19);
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
      a2 = sub_46F6FC(v40);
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
      sub_46F840(i, 8, &v40, v21, v20, v19);
      a2 = sub_46F6FC(v40);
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
      sub_46F840(v9, 8, &v40, v21, v20, v19);
      a2 = sub_46F6FC(v40);
      break;
    case 13:
      System::__linkproc__ LStrLAsg(&v39, "00000000");
      System::__linkproc__ LStrCopy(&v24);
      ExceptionList = v24;
      System::__linkproc__ LStrCopy(&v23);
      System::__linkproc__ LStrCat3((int)&v40, v23, ExceptionList);
      a2 = sub_46F6FC(v40);
      break;
    default:
      break;
  }
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    Controls::TControl::SetText(this->Edit3, v40);
  }
  else
  {
    Sysutils::IntToStr(a2);
    Controls::TControl::SetText(this->Edit3, v22);
  }
  __writefsdword(0, (unsigned int)v19);
  v21 = &loc_47A6DD;
  System::__linkproc__ LStrArrayClr(&v22, 18);
  System::__linkproc__ LStrArrayClr(v38, 2);
  return System::__linkproc__ LStrArrayClr(&v39, 4);
}
```

## `Button2Click` — `Tprovform` @ `0x47a728`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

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
  v17[1] = (unsigned int)&loc_47A958;
  v17[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v17);
  v16 = &savedregs;
  v15 = &loc_47A8A7;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 10;
    v1 = (Controls::TControl *)v31[194];
    Controls::TControl::GetText(v1);
    v2 = sub_46F6FC(v29);
    Sysutils::IntToStr(v2);
    Controls::TControl::SetText(v1, v30);
    v3 = (Controls::TControl *)v31[193];
    Controls::TControl::GetText(v3);
    v4 = sub_46F6FC(v27);
    Sysutils::IntToStr(v4);
    Controls::TControl::SetText(v3, v28);
    v5 = (Controls::TControl *)v31[197];
    Controls::TControl::GetText(v5);
    v6 = sub_46F6FC(v25);
    Sysutils::IntToStr(v6);
    Controls::TControl::SetText(v5, v26);
  }
  else
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 2;
    v7 = (Controls::TControl *)v31[194];
    Controls::TControl::GetText(v7);
    v8 = Sysutils::StrToInt(v23);
    sub_46F840(v8, 8, &v24, v16, v15, ExceptionList);
    Controls::TControl::SetText(v7, v24);
    v9 = (Controls::TControl *)v31[193];
    Controls::TControl::GetText(v9);
    v10 = Sysutils::StrToInt(v21);
    sub_46F840(v10, 8, &v22, v16, v15, ExceptionList);
    Controls::TControl::SetText(v9, v22);
    v11 = (Controls::TControl *)v31[197];
    Controls::TControl::GetText(v11);
    v12 = Sysutils::StrToInt(v19);
    sub_46F840(v12, 8, &v20, v16, v15, ExceptionList);
    Controls::TControl::SetText(v11, v20);
  }
  __writefsdword(0, (unsigned int)ExceptionList);
  __writefsdword(0, v17[0]);
  v18 = (int *)&loc_47A95F;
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

## `FormCreate` — `Tprovform` @ `0x47a984`

- Привязан: `provform` (Tprovform) → `OnCreate` — Caption: `Проверка`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
void FormCreate()
{
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 10;
}
```

## `SpeedButton1Click` — `Tprovform` @ `0x47a990`

- Привязан: `provform/SpeedButton1` (TSpeedButton) → `OnClick`
- Компоненты: `ComboBox1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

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
  v18 = &loc_47ABF5;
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
  v16 = &loc_47AB44;
  v15 = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&v15);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 10;
    v2 = *(Controls::TControl **)(v33 + 776);
    Controls::TControl::GetText(v2);
    v3 = sub_46F6FC(v31);
    Sysutils::IntToStr(v3);
    Controls::TControl::SetText(v2, v32);
    v4 = *(Controls::TControl **)(v33 + 772);
    Controls::TControl::GetText(v4);
    v5 = sub_46F6FC(v29);
    Sysutils::IntToStr(v5);
    Controls::TControl::SetText(v4, v30);
    v6 = *(Controls::TControl **)(v33 + 788);
    Controls::TControl::GetText(v6);
    v7 = sub_46F6FC(v27);
    Sysutils::IntToStr(v7);
    Controls::TControl::SetText(v6, v28);
  }
  else
  {
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 2;
    v8 = *(Controls::TControl **)(v33 + 776);
    Controls::TControl::GetText(v8);
    v9 = Sysutils::StrToInt(v25);
    sub_46F840(v9, 8, &v26, ExceptionList, v16, v15);
    Controls::TControl::SetText(v8, v26);
    v10 = *(Controls::TControl **)(v33 + 772);
    Controls::TControl::GetText(v10);
    v11 = Sysutils::StrToInt(v23);
    sub_46F840(v11, 8, &v24, ExceptionList, v16, v15);
    Controls::TControl::SetText(v10, v24);
    v12 = *(Controls::TControl **)(v33 + 788);
    Controls::TControl::GetText(v12);
    v13 = Sysutils::StrToInt(v21);
    sub_46F840(v13, v1, &v22, ExceptionList, v16, v15);
    Controls::TControl::SetText(v12, v22);
  }
  __writefsdword(0, (unsigned int)v15);
  __writefsdword(0, (unsigned int)v18);
  v20 = &loc_47ABFC;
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

## `FormCreate` — `TVopros` @ `0x47b04c`

- Привязан: `Vopros` (TVopros) → `OnCreate` — Caption: `Вопросы`
- Компоненты: `Memo1`, `Comments`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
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
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 1;
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 1;
  do
  {
    System::__linkproc__ LStrClr("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
    ++"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя";
  }
  while ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" != 10 );
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", "1. Перечислите одноместные и двухместные операции, выполняемые в операционном устройстве (ОУ).");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[1], "2. Что может выступать в качестве источника операнда для АЛУ?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[2], "3. Приведите пример операции, в которой источниками операндов являются два различных регистра, а результат записывается в третий регистр.");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[3], "4. Как обнулить какой-либо регистр РЗУ?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[4], "5. При сдвиге содержимого регистра РЗУ признаки логических условий формируются для результата или исходного операнда?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[5], "6. Приведите пример микрокоманды, в которой содержимое регистра РЗУ вначале выдается на выходную шину, а затем увеличивается на единицу.");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[6], "7. Как проверить равно ли содержимое регистра Q нулю?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[7], "8. В чем состоит различие признаков C8 и OVR?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[8], "9. К чему приведёт сигнал \"Лог. 1\" на входе ^OE?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10], "1. Перечислите источники адреса микрокоманды в УУ.");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[11], "2. Из каких шагов складывается рабочий цикл устройства управления (УУ)? ");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[12], "3. Какие микроинструкции можно использовать при кодировании: а) линейных, б) разветвленных, в) циклических микропрограмм?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[13], "4. Как в УУ осуществляется переход по коду операции?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[14], "5. С какой целью в УУ предусмотрена возможность инвертирования кода логического условия?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[15], "6. Как в УУ выполняется обращение к подмикропрограммам?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[16], "7. В чем состоит преимущество включения в состав УУ счетчика циклов микропрограмм?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[17], "8. Как в УУ любая микрокоманда условного перехода может быть превращена в микрокоманду безусловного перехода?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[18], "9. Какие преимущества и недостатки имеют устройства управления с \"программируемой\" логикой по сравнению с устройствами управления на основе \"жесткой\" логики?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[30], "1. Как осуществляется маскирование запросов прерываний на аппаратном уровне?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[31], "2. Как осуществляется выбор запроса с наивысшим приоритетом?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[32], "3. Куда поступает код прерывания в модели виртуальной ЭВМ?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[33], "4. Как реализуется обработка прерываний в устройстве управления?");
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[34], "5. Как сохраняются параметры прерываний программы?");
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 1;
  (*(void (__fastcall **)(_DWORD))(*this->Memo1 + 224))(this->Memo1);
  (*(void (__fastcall **)(_DWORD))(*this->Comments + 224))(this->Comments);
  return (*(int (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this->Comments + 544) + 44))(
           *(_DWORD *)(this->Comments + 544),
           "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
}
```

## `Button1Click` — `TVopros` @ `0x47ba24`

- Привязан: `Vopros/Button1` (TBitBtn) → `OnClick` — Caption: `Next`
- Компоненты: `Memo1`, `Button2`, `Button1`, `Button3`, `Comments`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
// bad sp value at call has been detected, the output may be wrong!
int __fastcall TVopros_Button1Click(int this, int a2, int a3)
{
  _DWORD v5[5]; // [esp-14h] [ebp-18h] BYREF
  int v6; // [esp+0h] [ebp-4h] BYREF
  void *savedregs; // [esp+4h] [ebp+0h] BYREF

  v6 = 0;
  v5[2] = &savedregs;
  v5[1] = &loc_47BB89;
  v5[0] = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v5);
  (*(void (__fastcall **)(_DWORD, _DWORD, int, void *, _DWORD))(*this->Memo1 + 196))(
    this->Memo1,
    *this->Memo1,
    a3,
    &loc_47BB89,
    v5[0]);
  (*(void (__fastcall **)(_DWORD, int *))(**(_DWORD **)(this->Memo1 + 544) + 28))(
    *(_DWORD *)(this->Memo1 + 544),
    &v6);
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"], v6);
  Controls::TControl::SetVisible(this->Button2, 1);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 1 || "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" != 9 )
      ++"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя";
  }
  else if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" != 5 )
  {
    ++"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя";
  }
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 1 || "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 2 )
  {
    if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 9 )
      goto LABEL_12;
  }
  else if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 5 )
  {
LABEL_12:
    Controls::TControl::SetVisible(this->Button1, 0);
    Controls::TControl::SetVisible(this->Button3, 1);
  }
  (*(void (__fastcall **)(_DWORD))(*this->Comments + 224))(this->Comments);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this->Comments + 544) + 44))(
    *(_DWORD *)(this->Comments + 544),
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
  (*(void (__fastcall **)(_DWORD))(*this->Memo1 + 224))(this->Memo1);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this->Memo1 + 544) + 44))(
    *(_DWORD *)(this->Memo1 + 544),
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
  __writefsdword(0, v5[4]);
  savedregs = &loc_47BB90;
  return System::__linkproc__ LStrClr(&v6);
}
```

## `Button2Click` — `TVopros` @ `0x47bb98`

- Привязан: `Vopros/Button2` (TBitBtn) → `OnClick` — Caption: `Prev`
- Компоненты: `Memo1`, `Button1`, `Button3`, `Button2`, `Comments`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall TVopros_Button2Click(int this)
{
  (*(void (__fastcall **)(_DWORD))(*this->Memo1 + 196))(this->Memo1);
  Controls::TControl::SetVisible(this->Button1, 1);
  Controls::TControl::SetVisible(this->Button3, 0);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" > 1 )
    --"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя";
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" == 1 )
    Controls::TControl::SetVisible(this->Button2, 0);
  (*(void (__fastcall **)(_DWORD))(*this->Comments + 224))(this->Comments);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this->Comments + 544) + 44))(
    *(_DWORD *)(this->Comments + 544),
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
  (*(void (__fastcall **)(_DWORD))(*this->Memo1 + 224))(this->Memo1);
  return (*(int (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this->Memo1 + 544) + 44))(
           *(_DWORD *)(this->Memo1 + 544),
           "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"]);
}
```

## `Button3Click` — `TVopros` @ `0x47bc5c`

- Привязан: `Vopros/Button3` (TBitBtn) → `OnClick` — Caption: `OK`
- Компоненты: `Memo1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
// bad sp value at call has been detected, the output may be wrong!
int __fastcall Button3Click(int this)
{
  _DWORD v2[4]; // [esp-10h] [ebp-14h] BYREF
  int v3; // [esp+0h] [ebp-4h] BYREF
  void *savedregs; // [esp+4h] [ebp+0h] BYREF

  v3 = 0;
  v2[2] = &savedregs;
  v2[1] = &loc_47BCC7;
  v2[0] = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v2);
  (*(void (__fastcall **)(_DWORD, int *, _DWORD, void *, _DWORD))(**(_DWORD **)(this->Memo1 + 544) + 28))(
    *(_DWORD *)(this->Memo1 + 544),
    &v3,
    **(_DWORD **)(this->Memo1 + 544),
    &loc_47BCC7,
    v2[0]);
  System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[10 * "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" - 11 + "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"], v3);
  Forms::TCustomForm::Close("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  __writefsdword(0, v2[3]);
  savedregs = &loc_47BCCE;
  return System::__linkproc__ LStrClr(&v3);
}
```

## `FormShow` — `TVopros` @ `0x47bcd4`

- Привязан: `Vopros` (TVopros) → `OnShow` — Caption: `Вопросы`
- Компоненты: `Memo1`

```c
int __fastcall FormShow(int this)
{
  return (*(int (__fastcall **)(_DWORD))(*this->Memo1 + 196))(this->Memo1);
}
```

## `FormCreate` — `TFormPerforator000001` @ `0x47d398`

- Привязан: `FormPerforator000001` (TFormPerforator000001) → `OnCreate` — Caption: `Имитатор операционного устройства`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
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
  - `NN: 111  111  111   11111111  1111 1111   1   1    1   1`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `label`
  - `Fixedsys`
  - `Arial Cyr`
  - ` - `
  - `" произошла ошибка. `
  - `Возможно у него неверный формат.`
  - `Ошибка`
  - `"`

```c
int __fastcall TFormPerforator000001_FormCreate(Controls::TControl *this, int a2)
{
  int v3; // edi
  int v4; // esi
  int ClientHeight; // eax
  int v6; // eax
  int v7; // ecx
  int v8; // edx
  int i; // esi
  int v10; // eax
  char v11; // zf
  Classes::TCollectionItem *v12; // eax
  Classes::TCollectionItem *v13; // eax
  int v14; // eax
  int v15; // eax
  int v16; // ecx
  int v17; // ecx
  const CHAR *v18; // eax
  int v19; // ecx
  const CHAR *v20; // eax
  unsigned int v22[2]; // [esp-Ch] [ebp-64h] BYREF
  int *v23; // [esp-4h] [ebp-5Ch]
  int v24; // [esp+Ch] [ebp-4Ch] BYREF
  int v25; // [esp+10h] [ebp-48h] BYREF
  int v26; // [esp+18h] [ebp-40h] BYREF
  int v27[3]; // [esp+1Ch] [ebp-3Ch] BYREF
  int v28; // [esp+28h] [ebp-30h] BYREF
  void *v29; // [esp+2Ch] [ebp-2Ch] BYREF
  int v30[2]; // [esp+30h] [ebp-28h] BYREF
  int v31[2]; // [esp+38h] [ebp-20h] BYREF
  int v32[2]; // [esp+40h] [ebp-18h] BYREF
  int v33; // [esp+48h] [ebp-10h] BYREF
  int v34[3]; // [esp+4Ch] [ebp-Ch] BYREF
  int savedregs; // [esp+58h] [ebp+0h] BYREF

  v34[2] = a2;
  v23 = &savedregs;
  v22[1] = (unsigned int)&loc_47DB50;
  v22[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v22);
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = 8421504;
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[0] = 0;
  System::__linkproc__ LStrClr(*off_48B450[0] + 80);
  System::__linkproc__ LStrCat((int)this + 1700, "Ѓ");
  System::__linkproc__ LStrCat((int)this + 1700, "ѕ");
  System::__linkproc__ LStrCat((int)this + 1700, "±");
  System::__linkproc__ LStrCat((int)this + 1700, "‚");
  System::__linkproc__ LStrCat((int)this + 1700, "’");
  System::__linkproc__ LStrCat((int)this + 1700, "Я");
  System::__linkproc__ LStrCat((int)this + 1700, "с");
  System::__linkproc__ LStrCat((int)this + 1700, "п");
  System::__linkproc__ LStrCat((int)this + 1700, "п");
  System::__linkproc__ LStrCat((int)this + 1700, "х");
  System::__linkproc__ LStrCat((int)this + 1700, "Я");
  System::__linkproc__ LStrCat((int)this + 1700, "Я");
  System::__linkproc__ LStrCat((int)this + 1700, "Я");
  System::__linkproc__ LStrCat((int)this + 1700, "Я");
  System::__linkproc__ LStrCat((int)this + 1700, "Я");
  System::__linkproc__ LStrCat((int)this + 1700, "Ђ");
  System::__linkproc__ LStrCat((int)this + 1700, "џ");
  System::__linkproc__ LStrCat((int)this + 1700, "ў");
  System::__linkproc__ LStrCat((int)this + 1700, "џ");
  System::__linkproc__ LStrCat((int)this + 1700, "¤");
  System::__linkproc__ LStrCat((int)this + 1700, "Ў");
  System::__linkproc__ LStrCat((int)this + 1700, "џ");
  System::__linkproc__ LStrCat((int)this + 1700, "Я");
  System::__linkproc__ LStrCat((int)this + 1700, "‹");
  System::__linkproc__ LStrCat((int)this + 1700, "н");
  System::__linkproc__ LStrCat((int)this + 1700, "Ѓ");
  System::__linkproc__ LStrCat((int)this + 1700, "н");
  v3 = unknown_libname_84(*((_DWORD *)this + 425));
  if ( v3 > 0 )
  {
    v4 = 1;
    do
    {
      *(_BYTE *)(j_unknown_libname_85_0((char *)this + 1700) + v4 - 1) = *(_BYTE *)(*((_DWORD *)this + 425) + v4 - 1)
                                                                       + 65;
      ++v4;
      --v3;
    }
    while ( v3 );
  }
  *((_BYTE *)this + 1554) = 1;
  System::__linkproc__ LStrClr((char *)this + 1544);
  Controls::TControl::GetText(this);
  System::__linkproc__ LStrAsg((char *)this + 1548, v34[1]);
  Controls::TControl::GetText(this);
  System::__linkproc__ LStrCat((int)v34, " - Без имени");
  Controls::TControl::SetText(this, v34[0]);
  *((_DWORD *)this + 422) = 0;
  System::__linkproc__ LStrClr((char *)this + 1692);
  System::__linkproc__ LStrClr((char *)this + 1696);
  sub_47002C(
    *((Controls::TControl **)this + 190),
    (int)"NN: 111  111  111   11111111  1111 1111   1   1    1   1",
    64,
    "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[0],
    (Controls::TWinControl *)1);
  ClientHeight = Controls::TControl::GetClientHeight(this);
  v6 = sub_46F6F4(20, ClientHeight - 412);
  sub_46FF2C(*((Controls::TWinControl **)this + 190), v6);
  LOWORD(v7) = 2;
  LOWORD(v8) = 1;
  sub_473650(*((Controls::TControl **)this + 190), v8, v7, (int)sub_46F8D0);
  Controls::TControl::SetTop(
    *((Controls::TControl **)this + 346),
    *(_DWORD *)(*((_DWORD *)this + 190) + 76) + *(_DWORD *)(*((_DWORD *)this + 190) + 68));
  Controls::TControl::SetTop(
    *((Controls::TControl **)this + 342),
    *(_DWORD *)(*((_DWORD *)this + 346) + 76) + *(_DWORD *)(*((_DWORD *)this + 346) + 68));
  Controls::TControl::SetTop(
    *((Controls::TControl **)this + 221),
    *(_DWORD *)(*((_DWORD *)this + 342) + 76) + *(_DWORD *)(*((_DWORD *)this + 342) + 68));
  *((_DWORD *)this + 389) = cls_StdCtrls_TLabel;
  for ( i = 0; i != 8; ++i )
  {
    v10 = (*(int (**)(void))(*((_DWORD *)this + 389) + 44))();
    *((_DWORD *)this + i + 390) = v10;
    (*(void (__fastcall **)(int, _DWORD))(*(_DWORD *)v10 + 104))(v10, *((_DWORD *)this + 285));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + i + 390), 3);
    Controls::TControl::SetTop(*((Controls::TControl **)this + i + 390), 16 * i + 2);
    Sysutils::IntToStr(i);
    System::__linkproc__ LStrCat3((int)&v33, "label", (void *)v32[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + i + 390) + 24))(*((_DWORD *)this + i + 390), v33);
    unknown_libname_839(*((_DWORD *)this + i + 390), *(_DWORD *)(*((_DWORD *)this + 190) + 104));
    Controls::TControl::SetVisible(*((Controls::TControl **)this + i + 390), 1);
    *((_DWORD *)this + i + 398) = (*(int (**)(void))(*((_DWORD *)this + 389) + 44))();
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + i + 398) + 104))(
      *((_DWORD *)this + i + 398),
      *((_DWORD *)this + 284));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + i + 398), 3);
    Controls::TControl::SetTop(*((Controls::TControl **)this + i + 398), 16 * i + 2);
    Sysutils::IntToStr(i);
    System::__linkproc__ LStrCat3((int)v32, "label", (void *)v31[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + i + 398) + 24))(*((_DWORD *)this + i + 398), v32[0]);
    unknown_libname_839(*((_DWORD *)this + i + 398), *(_DWORD *)(*((_DWORD *)this + 190) + 104));
    Controls::TControl::SetVisible(*((Controls::TControl **)this + i + 398), 1);
    *((_DWORD *)this + i + 406) = (*(int (**)(void))(*((_DWORD *)this + 389) + 44))();
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + i + 406) + 104))(
      *((_DWORD *)this + i + 406),
      *((_DWORD *)this + 289));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + i + 406), 3);
    Controls::TControl::SetTop(*((Controls::TControl **)this + i + 406), 16 * i + 2);
    Sysutils::IntToStr(i);
    System::__linkproc__ LStrCat3((int)v31, "label", (void *)v30[1]);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + i + 406) + 24))(*((_DWORD *)this + i + 406), v31[0]);
    unknown_libname_839(*((_DWORD *)this + i + 406), *(_DWORD *)(*((_DWORD *)this + 190) + 104));
    Controls::TControl::SetVisible(*((Controls::TControl **)this + i + 406), 1);
    *((_DWORD *)this + i + 414) = (*(int (**)(void))(*((_DWORD *)this + 389) + 44))();
    (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + i + 414) + 104))(
      *((_DWORD *)this + i + 414),
      *((_DWORD *)this + 288));
    Controls::TControl::SetLeft(*((Controls::TControl **)this + i + 414), 3);
    Controls::TControl::SetTop(*((Controls::TControl **)this + i + 414), 16 * i + 2);
    Sysutils::IntToStr(i);
    System::__linkproc__ LStrCat3((int)v30, "label", v29);
    (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + i + 414) + 24))(*((_DWORD *)this + i + 414), v30[0]);
    unknown_libname_839(*((_DWORD *)this + i + 414), *(_DWORD *)(*((_DWORD *)this + 190) + 104));
    Controls::TControl::SetVisible(*((Controls::TControl **)this + i + 414), 1);
  }
  Graphics::TFont::GetName(*(Graphics::TFont **)(*((_DWORD *)this + 190) + 104));
  System::__linkproc__ LStrCmp(v28, "Fixedsys");
  if ( !v11 )
  {
    Graphics::TFont::SetName(*(Graphics::TFont **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 104), (const int)"Arial Cyr");
    Graphics::TFont::SetHeight(*(Graphics::TFont **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 104), -11);
  }
  MenuResetClick((Controls::TControl **)this);
  v12 = (Classes::TCollectionItem *)sub_439110(*(Webcomp::TWebComponentList **)(*((_DWORD *)this + 216) + 520), 1);
  unknown_libname_627(v12);
  v13 = (Classes::TCollectionItem *)sub_439110(*(Webcomp::TWebComponentList **)(*((_DWORD *)this + 216) + 520), 2);
  unknown_libname_627(v13);
  v14 = *off_48B450[0];
  *(_DWORD *)(v14 + 252) = this;
  *(_DWORD *)(v14 + 248) = ShowHint;
  v15 = *off_48B450[0];
  *(_DWORD *)(v15 + 308) = this;
  *(_DWORD *)(v15 + 304) = DoShowHint;
  if ( (int)System::ParamCount() > 0 )
  {
    System::ParamStr(1);
    if ( (unsigned __int8)Sysutils::FileExists(v27[2]) )
    {
      System::ParamStr(1);
      if ( (unsigned __int8)LoadAll((int)this, v27[1]) )
      {
        System::ParamStr(1);
        System::__linkproc__ LStrCatN(v27, 3, v16, " - ", *((_DWORD *)this + 386));
        Controls::TControl::SetText(this, v27[0]);
      }
      else
      {
        System::ParamStr(1);
        System::__linkproc__ LStrCatN(&v26, 4, v17, "\" произошла ошибка. ", "Возможно у него неверный формат.");
        v18 = (const CHAR *)System::__linkproc__ LStrToPChar(v26);
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48B450[0], v18, "Ошибка", 0x10u);
      }
    }
    else
    {
      System::ParamStr(1);
      System::__linkproc__ LStrCatN(&v25, 3, v19, v24, "\"");
      v20 = (const CHAR *)System::__linkproc__ LStrToPChar(v25);
      Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48B450[0], v20, "Ошибка", 0x10u);
    }
    sub_47E824(this);
  }
  __writefsdword(0, v22[0]);
  v23 = (int *)&loc_47DB57;
  System::__linkproc__ LStrArrayClr(&v24, 7);
  System::__linkproc__ LStrClr(&v28);
  System::__linkproc__ LStrArrayClr(&v29, 8);
  return System::__linkproc__ LStrArrayClr(v34, 2);
}
```

## `ShowHint` — `TFormPerforator000001` @ `0x47dd90`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `StatusBar1`

```c
int __fastcall ShowHint(int this)
{
  Classes::TCollectionItem *v1; // eax

  v1 = (Classes::TCollectionItem *)sub_439110(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 0);
  return unknown_libname_627(v1);
}
```

## `DoShowHint` — `TFormPerforator000001` @ `0x47ddb8`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `HeaderControl2`
- Строки:
  - `C0`
  - `Входной перенос|Арифметические операции в АЛУ выполняются с учетом значения входного переноса С0`
  - `^OE`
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
  v9[1] = (unsigned int)&loc_47DE8D;
  v9[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v9);
  v6 = this->HeaderControl2;
  if ( *a4 == v6 )
  {
    System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1704), "C0");
    if ( v7 )
    {
      System::__linkproc__ LStrAsg(v6 + 128, "Входной перенос|Арифметические операции в АЛУ выполняются с учетом значения входного переноса С0");
    }
    else
    {
      System::__linkproc__ LStrCmp(*(_DWORD *)(this + 1704), "^OE");
      if ( v7 )
        System::__linkproc__ LStrAsg(v6 + 128, "0 - отключает выходы Y|БА передает адрес с МПА на выходы Y при 1 на входе ^OE");
      else
        System::__linkproc__ LStrClr(v6 + 128);
    }
    unknown_libname_86("|", *(_DWORD *)(this->HeaderControl2 + 128));
    System::__linkproc__ LStrCopy(&v11);
    System::__linkproc__ LStrAsg(a2, v11);
  }
  __writefsdword(0, v9[0]);
  v10 = (int *)&loc_47DE94;
  return System::__linkproc__ LStrClr(&v11);
}
```

## `MenuEnterMKClick` — `TFormPerforator000001` @ `0x47e9f0`

- Привязан: `FormPerforator000001/MainMenu1/N9/MenuEnterMK` (TMenuItem) → `OnClick` — Caption: `&Ввода микрокоманд`; ShortCut: `Alt+1`; Hint: `Режим удобного редактирования микропрограммы`

```c
int __fastcall MenuEnterMKClick(Controls::TControl *this)
{
  Controls::TControl *v2; // eax
  int ClientHeight; // eax
  int v4; // esi
  Classes::TCollectionItem *v5; // eax

  v2 = *((Controls::TControl **)this + 221);
  if ( *((_BYTE *)v2 + 87) )
  {
    Controls::TControl::SetVisible(v2, 0);
    ClientHeight = Controls::TControl::GetClientHeight(this);
    sub_46FF2C(*((Controls::TWinControl **)this + 190), ClientHeight - 130);
    Controls::TControl::SetTop(
      *((Controls::TControl **)this + 346),
      *(_DWORD *)(*((_DWORD *)this + 190) + 76) + *(_DWORD *)(*((_DWORD *)this + 190) + 68));
    Controls::TControl::SetTop(
      *((Controls::TControl **)this + 342),
      *(_DWORD *)(*((_DWORD *)this + 346) + 76) + *(_DWORD *)(*((_DWORD *)this + 346) + 68));
  }
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 205), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 206), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 308), 0);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 310), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 331) + 100))(*((_DWORD *)this + 331), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 332) + 100))(*((_DWORD *)this + 332), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 334) + 100))(*((_DWORD *)this + 334), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)this + 381) + 100))(*((_DWORD *)this + 381), 0);
  v4 = *((_DWORD *)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v4, cls_Newmemo_TMKMemo) )
    sub_473910(v4);
  Menus::TMenuItem::SetChecked(*((Menus::TMenuItem **)this + 202), 1);
  v5 = (Classes::TCollectionItem *)sub_439110(*(Webcomp::TWebComponentList **)(*((_DWORD *)this + 216) + 520), 1);
  return unknown_libname_627(v5);
}
```

## `MenuExecMKClick` — `TFormPerforator000001` @ `0x47eb24`

- Привязан: `FormPerforator000001/MainMenu1/N9/MenuExecMK` (TMenuItem) → `OnClick` — Caption: `Выполнения &микрокоманд`; ShortCut: `Alt+2`; Hint: `Режим выполнения микрокоманд`
- Компоненты: `Panel1`, `MKMemo1`, `Edit1`, `pHelp`, `MenuExecMKAndStep`, `MenuExecMkAndStop`, `MenuExecMP`, `MenuReset`, `SBPlay`, `SBStep`, `SBStop`, `SpeedButton1`, `MenuExecMK`, `StatusBar1`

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
    v3 = sub_46F6F4(20, ClientHeight - 412);
    sub_46FF2C(*this->MKMemo1, v3);
    Controls::TControl::SetTop(*this->Edit1, *((_DWORD *)*this->MKMemo1 + 19) + *((_DWORD *)*this->MKMemo1 + 17));
    Controls::TControl::SetTop(*this->pHelp, *((_DWORD *)*this->Edit1 + 19) + *((_DWORD *)*this->Edit1 + 17));
    Controls::TControl::SetTop(*this->Panel1, *((_DWORD *)*this->pHelp + 19) + *((_DWORD *)*this->pHelp + 17));
    Controls::TControl::SetVisible(*this->Panel1, 1);
  }
  Menus::TMenuItem::SetEnabled(*this->MenuExecMKAndStep, 1);
  Menus::TMenuItem::SetEnabled(*this->MenuExecMkAndStop, 1);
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
    sub_473910(v8);
  Menus::TMenuItem::SetChecked(*this->MenuExecMK, 1);
  v9 = (Classes::TCollectionItem *)sub_439110(*((Webcomp::TWebComponentList **)*this->StatusBar1 + 130), 1);
  unknown_libname_627(v9);
  return sub_47E824(this);
}
```

## `MenuExitClick` — `TFormPerforator000001` @ `0x47ec8c`

- Привязан: `FormPerforator000001/MainMenu1/N1/MenuExit` (TMenuItem) → `OnClick` — Caption: `Вы&xод`; Hint: `Выход из программы-имитатора`

```c
// attributes: thunk
int __fastcall MenuExitClick(Forms::TCustomForm *this)
{
  return Forms::TCustomForm::Close(this);
}
```

## `LoadAll` — `TFormPerforator000001` @ `0x47ec94`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `MKMemo1`, `RGd19`, `Rgd20`, `Rgd21`, `Rgd22`, `Rgd23`, `Rgd24`, `Rgd25`, `Rgd26`, `RGd38`, `RGd39`, `RGd40`, `RGd41`, `RGd42`, `RGd43`, `RGd44`, `RGd45`, `Label61`, `Label62`, `Label63`, `Label64`, `Label65`, `Label66`, `Label67`, `Label68`, `Label84`, `Label81`, `Label82`, `Label83`, `Label85`, `Label86`, `Label87`, `Label88`
- Строки:
  - `1`

```c
int __fastcall LoadAll(int this, int a2)
{
  bool v3; // al
  int v4; // eax
  int v5; // ebx
  int v6; // edx
  char v7; // zf
  int v8; // edx
  int v9; // edx
  int v10; // edx
  int v11; // edx
  int v12; // edx
  int v13; // edx
  int v14; // edx
  int v15; // edx
  int v16; // edx
  int v17; // edx
  int v18; // edx
  int v19; // edx
  int v20; // edx
  int v21; // edx
  int v22; // edx
  int v23; // edx
  int v24; // edx
  int v25; // edx
  int v26; // edx
  int v27; // edx
  int v28; // edx
  int v29; // edx
  int v30; // edx
  int v31; // edx
  int v32; // edx
  int v33; // edx
  int v34; // edx
  int v35; // edx
  int v36; // edx
  int v37; // edx
  int v38; // edx
  int v39; // edx
  int v40; // edx
  int v41; // edx
  int v42; // edx
  int v43; // edx
  int v44; // edx
  int v45; // edx
  int v46; // edx
  int v47; // edx
  int v48; // edx
  int v49; // edx
  int v50; // edx
  int v51; // edx
  int v52; // edx
  int v53; // edx
  int v54; // edx
  int v55; // edx
  int v56; // edx
  int v57; // edx
  int v58; // edx
  int v59; // edx
  int v60; // edx
  int v61; // edx
  int v62; // edx
  int v63; // edx
  int v64; // edx
  int v65; // edx
  int v66; // edx
  int v67; // edx
  int v68; // edx
  int v69; // edx
  int v70; // edx
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-Ch] [ebp-1F4h] BYREF
  void *v73; // [esp-8h] [ebp-1F0h]
  int *v74; // [esp-4h] [ebp-1ECh]
  void *v75; // [esp+0h] [ebp-1E8h]
  int v76; // [esp+Ch] [ebp-1DCh] BYREF
  _BYTE v77[460]; // [esp+10h] [ebp-1D8h] BYREF
  int v78; // [esp+1DCh] [ebp-Ch] BYREF
  int v79; // [esp+1E0h] [ebp-8h] BYREF
  int v80; // [esp+1E4h] [ebp-4h]
  int savedregs; // [esp+1E8h] [ebp+0h] BYREF

  v76 = 0;
  v79 = 0;
  v78 = 0;
  v80 = a2;
  System::__linkproc__ LStrAddRef(a2);
  v74 = &savedregs;
  v73 = &loc_47F825;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  System::__linkproc__ Assign(v77, v80);
  System::__linkproc__ ResetText(v77);
  v3 = (unsigned __int8)sub_46FDE4(v77, &v79) && (unsigned __int8)sub_4706C4(this->MKMemo1);
  if ( v3 && (v4 = sub_473BA0(this->MKMemo1, v77), (_BYTE)v4) )
    LOBYTE(v4) = 1;
  else
    v4 = 0;
  v5 = v4;
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->RGd19, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->Rgd20, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->Rgd21, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->Rgd22, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->Rgd23, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->Rgd24, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->Rgd25, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->Rgd26, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->RGd38, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->RGd39, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->RGd40, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->RGd41, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->RGd42, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->RGd43, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->RGd44, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  Controls::TControl::SetText(this->RGd45, v78);
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v6) = 1;
    (*(void (__fastcall **)(_DWORD, int, _DWORD))(*this->RGd19 + 100))(
      this->RGd19,
      v6,
      *this->RGd19);
    LOBYTE(v8) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label61 + 100))(this->Label61, v8);
    LOBYTE(v9) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1560) + 100))(*(_DWORD *)(this + 1560), v9);
    LOBYTE(v10) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1624) + 100))(*(_DWORD *)(this + 1624), v10);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD, _DWORD))(*this->RGd19 + 100))(
      this->RGd19,
      0,
      *this->RGd19);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label61 + 100))(this->Label61, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1560) + 100))(*(_DWORD *)(this + 1560), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1624) + 100))(*(_DWORD *)(this + 1624), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v11) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Rgd20 + 100))(this->Rgd20, v11);
    LOBYTE(v12) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label62 + 100))(this->Label62, v12);
    LOBYTE(v13) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1564) + 100))(*(_DWORD *)(this + 1564), v13);
    LOBYTE(v14) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1628) + 100))(*(_DWORD *)(this + 1628), v14);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd20 + 100))(this->Rgd20, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label62 + 100))(this->Label62, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1564) + 100))(*(_DWORD *)(this + 1564), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1628) + 100))(*(_DWORD *)(this + 1628), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v15) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Rgd21 + 100))(this->Rgd21, v15);
    LOBYTE(v16) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label63 + 100))(this->Label63, v16);
    LOBYTE(v17) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1568) + 100))(*(_DWORD *)(this + 1568), v17);
    LOBYTE(v18) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1632) + 100))(*(_DWORD *)(this + 1632), v18);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd21 + 100))(this->Rgd21, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label63 + 100))(this->Label63, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1568) + 100))(*(_DWORD *)(this + 1568), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1632) + 100))(*(_DWORD *)(this + 1632), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v19) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Rgd22 + 100))(this->Rgd22, v19);
    LOBYTE(v20) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label64 + 100))(this->Label64, v20);
    LOBYTE(v21) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1572) + 100))(*(_DWORD *)(this + 1572), v21);
    LOBYTE(v22) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1636) + 100))(*(_DWORD *)(this + 1636), v22);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd22 + 100))(this->Rgd22, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label64 + 100))(this->Label64, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1572) + 100))(*(_DWORD *)(this + 1572), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1636) + 100))(*(_DWORD *)(this + 1636), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v23) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Rgd23 + 100))(this->Rgd23, v23);
    LOBYTE(v24) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label65 + 100))(this->Label65, v24);
    LOBYTE(v25) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1576) + 100))(*(_DWORD *)(this + 1576), v25);
    LOBYTE(v26) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1640) + 100))(*(_DWORD *)(this + 1640), v26);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd23 + 100))(this->Rgd23, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label65 + 100))(this->Label65, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1576) + 100))(*(_DWORD *)(this + 1576), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1640) + 100))(*(_DWORD *)(this + 1640), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v27) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Rgd24 + 100))(this->Rgd24, v27);
    LOBYTE(v28) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label66 + 100))(this->Label66, v28);
    LOBYTE(v29) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1580) + 100))(*(_DWORD *)(this + 1580), v29);
    LOBYTE(v30) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1644) + 100))(*(_DWORD *)(this + 1644), v30);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd24 + 100))(this->Rgd24, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label66 + 100))(this->Label66, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1580) + 100))(*(_DWORD *)(this + 1580), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1644) + 100))(*(_DWORD *)(this + 1644), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v31) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Rgd25 + 100))(this->Rgd25, v31);
    LOBYTE(v32) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label67 + 100))(this->Label67, v32);
    LOBYTE(v33) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1584) + 100))(*(_DWORD *)(this + 1584), v33);
    LOBYTE(v34) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1648) + 100))(*(_DWORD *)(this + 1648), v34);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd25 + 100))(this->Rgd25, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label67 + 100))(this->Label67, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1584) + 100))(*(_DWORD *)(this + 1584), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1648) + 100))(*(_DWORD *)(this + 1648), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v35) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Rgd26 + 100))(this->Rgd26, v35);
    LOBYTE(v36) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label68 + 100))(this->Label68, v36);
    LOBYTE(v37) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1588) + 100))(*(_DWORD *)(this + 1588), v37);
    LOBYTE(v38) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1652) + 100))(*(_DWORD *)(this + 1652), v38);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd26 + 100))(this->Rgd26, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label68 + 100))(this->Label68, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1588) + 100))(*(_DWORD *)(this + 1588), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1652) + 100))(*(_DWORD *)(this + 1652), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v39) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->RGd38 + 100))(this->RGd38, v39);
    LOBYTE(v40) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label84 + 100))(this->Label84, v40);
    LOBYTE(v41) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1592) + 100))(*(_DWORD *)(this + 1592), v41);
    LOBYTE(v42) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1656) + 100))(*(_DWORD *)(this + 1656), v42);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd38 + 100))(this->RGd38, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label81 + 100))(this->Label81, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1592) + 100))(*(_DWORD *)(this + 1592), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1656) + 100))(*(_DWORD *)(this + 1656), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v43) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->RGd39 + 100))(this->RGd39, v43);
    LOBYTE(v44) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label82 + 100))(this->Label82, v44);
    LOBYTE(v45) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1596) + 100))(*(_DWORD *)(this + 1596), v45);
    LOBYTE(v46) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1660) + 100))(*(_DWORD *)(this + 1660), v46);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd39 + 100))(this->RGd39, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label82 + 100))(this->Label82, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1596) + 100))(*(_DWORD *)(this + 1596), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1660) + 100))(*(_DWORD *)(this + 1660), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v47) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->RGd40 + 100))(this->RGd40, v47);
    LOBYTE(v48) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label83 + 100))(this->Label83, v48);
    LOBYTE(v49) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1600) + 100))(*(_DWORD *)(this + 1600), v49);
    LOBYTE(v50) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1664) + 100))(*(_DWORD *)(this + 1664), v50);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd40 + 100))(this->RGd40, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label83 + 100))(this->Label83, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1600) + 100))(*(_DWORD *)(this + 1600), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1664) + 100))(*(_DWORD *)(this + 1664), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v51) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->RGd41 + 100))(this->RGd41, v51);
    LOBYTE(v52) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label84 + 100))(this->Label84, v52);
    LOBYTE(v53) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1604) + 100))(*(_DWORD *)(this + 1604), v53);
    LOBYTE(v54) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1668) + 100))(*(_DWORD *)(this + 1668), v54);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd41 + 100))(this->RGd41, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label84 + 100))(this->Label84, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1604) + 100))(*(_DWORD *)(this + 1604), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1668) + 100))(*(_DWORD *)(this + 1668), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v55) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->RGd42 + 100))(this->RGd42, v55);
    LOBYTE(v56) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label85 + 100))(this->Label85, v56);
    LOBYTE(v57) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1608) + 100))(*(_DWORD *)(this + 1608), v57);
    LOBYTE(v58) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1672) + 100))(*(_DWORD *)(this + 1672), v58);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd42 + 100))(this->RGd42, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label85 + 100))(this->Label85, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1608) + 100))(*(_DWORD *)(this + 1608), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1672) + 100))(*(_DWORD *)(this + 1672), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v59) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->RGd43 + 100))(this->RGd43, v59);
    LOBYTE(v60) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label86 + 100))(this->Label86, v60);
    LOBYTE(v61) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1612) + 100))(*(_DWORD *)(this + 1612), v61);
    LOBYTE(v62) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1676) + 100))(*(_DWORD *)(this + 1676), v62);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd43 + 100))(this->RGd43, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label86 + 100))(this->Label86, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1612) + 100))(*(_DWORD *)(this + 1612), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1676) + 100))(*(_DWORD *)(this + 1676), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v63) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->RGd44 + 100))(this->RGd44, v63);
    LOBYTE(v64) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label87 + 100))(this->Label87, v64);
    LOBYTE(v65) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1616) + 100))(*(_DWORD *)(this + 1616), v65);
    LOBYTE(v66) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1680) + 100))(*(_DWORD *)(this + 1680), v66);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd44 + 100))(this->RGd44, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label87 + 100))(this->Label87, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1616) + 100))(*(_DWORD *)(this + 1616), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1680) + 100))(*(_DWORD *)(this + 1680), 0);
  }
  System::__linkproc__ ReadLString(v77, &v78);
  System::__linkproc__ ReadLn(v77);
  System::__linkproc__ LStrCmp(v78, "1");
  if ( v7 )
  {
    LOBYTE(v67) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->RGd45 + 100))(this->RGd45, v67);
    LOBYTE(v68) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*this->Label88 + 100))(this->Label88, v68);
    LOBYTE(v69) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1620) + 100))(*(_DWORD *)(this + 1620), v69);
    LOBYTE(v70) = 1;
    (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1684) + 100))(*(_DWORD *)(this + 1684), v70);
  }
  else
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd45 + 100))(this->RGd45, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label88 + 100))(this->Label88, 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1620) + 100))(*(_DWORD *)(this + 1620), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1684) + 100))(*(_DWORD *)(this + 1684), 0);
  }
  System::__linkproc__ Close(v77);
  sub_473A54(this->MKMemo1, *(_DWORD *)(this + 1688), &v76);
  sub_482EE8(this, v76);
  (*(void (__fastcall **)(_DWORD))(*this->MKMemo1 + 196))(this->MKMemo1);
  __writefsdword(0, (unsigned int)v73);
  v75 = &loc_47F82C;
  System::__linkproc__ LStrClr(&v76);
  System::__linkproc__ LStrArrayClr(&v78, 3);
  return v5;
}
```

## `MenuOpenClick` — `TFormPerforator000001` @ `0x47f844`

- Привязан: `FormPerforator000001/MainMenu1/N1/MenuOpen` (TMenuItem) → `OnClick` — Caption: `&Открыть...`; ShortCut: `Ctrl+O`; Hint: `Чтение микропрограммы из файла в окно редактирования`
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
int __usercall MenuOpenClick@<eax>(Stdctrls::TCustomEdit **this@<eax>, int a2@<ebx>, int a3@<esi>, int a4@<edx>)
{
  int v6; // eax
  int v7; // ecx
  int v8; // ecx
  const CHAR *v9; // eax
  int v10; // ecx
  const CHAR *v11; // eax
  unsigned int v13[2]; // [esp-14h] [ebp-34h] BYREF
  int *v14; // [esp-Ch] [ebp-2Ch]
  int v15; // [esp-8h] [ebp-28h]
  int v16; // [esp-4h] [ebp-24h]
  int v17; // [esp+0h] [ebp-20h] BYREF
  int v18; // [esp+4h] [ebp-1Ch] BYREF
  int v19; // [esp+8h] [ebp-18h] BYREF
  int v20; // [esp+Ch] [ebp-14h] BYREF
  int v21; // [esp+10h] [ebp-10h] BYREF
  _DWORD v22[3]; // [esp+14h] [ebp-Ch] BYREF
  int savedregs; // [esp+20h] [ebp+0h] BYREF

  v22[0] = 0;
  v21 = 0;
  v20 = 0;
  v19 = 0;
  v18 = 0;
  v17 = 0;
  v16 = a2;
  v15 = a3;
  v14 = &savedregs;
  v13[1] = (unsigned int)&loc_47FA37;
  v13[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v13);
  if ( (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->MKMemo1)
    || (unsigned __int8)Stdctrls::TCustomEdit::GetModified(*this->Edit1) )
  {
    v6 = Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48B450[0], "В микропрограмму были внесены изменения. Сохранить?", "Изменения в микропрограмме", 0x23u) - 2;
    if ( !v6 )
      goto LABEL_13;
    if ( v6 == 4 )
      MenuSaveClick((Controls::TControl *)this, a4);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->OpenDialog1 + 60))(*this->OpenDialog1) )
  {
    Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
    if ( (unsigned __int8)Sysutils::FileExists(v22[2]) )
    {
      Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
      if ( (unsigned __int8)LoadAll((int)this, v22[1]) )
      {
        Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
        System::__linkproc__ LStrAsg(this + 386, v22[0]);
        System::__linkproc__ LStrCatN(&v21, 3, v7, " - ", *(this + 386));
        Controls::TControl::SetText((Controls::TControl *)this, v21);
        MenuResetClick(this);
      }
      else
      {
        Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
        System::__linkproc__ LStrCatN(&v20, 4, v8, "\" произошла ошибка. ", "Возможно у него неверный формат.");
        v9 = (const CHAR *)System::__linkproc__ LStrToPChar(v20);
        Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48B450[0], v9, "Ошибка", 0x10u);
      }
    }
    else
    {
      Dialogs::TOpenDialog::GetFileName(*this->OpenDialog1);
      System::__linkproc__ LStrCatN(&v18, 3, v10, v17, "\"");
      v11 = (const CHAR *)System::__linkproc__ LStrToPChar(v18);
      Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48B450[0], v11, "Ошибка", 0x10u);
    }
  }
  (*(void (__fastcall **)(_DWORD))(*(_DWORD *)*this->MKMemo1 + 196))(*this->MKMemo1);
  sub_47E824(this);
LABEL_13:
  __writefsdword(0, v13[0]);
  v14 = (int *)&loc_47FA3E;
  System::__linkproc__ LStrClr(&v17);
  System::__linkproc__ LStrClr(&v18);
  System::__linkproc__ LStrClr(&v19);
  System::__linkproc__ LStrArrayClr(&v20, 2);
  return System::__linkproc__ LStrArrayClr(v22, 3);
}
```

## `SaveAll` — `TFormPerforator000001` @ `0x47fb3c`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `MKMemo1`, `Edit1`, `RGd19`, `Rgd20`, `Rgd21`, `Rgd22`, `Rgd23`, `Rgd24`, `Rgd25`, `Rgd26`, `RGd38`, `RGd39`, `RGd40`, `RGd41`, `RGd42`, `RGd43`, `RGd44`, `RGd45`
- Строки:
  - `МК |I8-6|I5-3|I2-0|    D     |  A |  B  | C0  OE   SC1-0`

```c
int __fastcall SaveAll(int this, int a2)
{
  int v3; // eax
  int v4; // ebx
  int v5; // eax
  int v6; // eax
  int v7; // eax
  int v8; // eax
  int v9; // eax
  int v10; // eax
  int v11; // eax
  int v12; // eax
  int v13; // eax
  int v14; // eax
  int v15; // eax
  int v16; // eax
  int v17; // eax
  int v18; // eax
  int v19; // eax
  int v20; // eax
  unsigned __int16 i; // si
  int v22; // eax
  int v23; // edx
  int v24; // eax
  unsigned int v26[2]; // [esp-Ch] [ebp-22Ch] BYREF
  int *v27; // [esp-4h] [ebp-224h]
  _DWORD v28[17]; // [esp+Ch] [ebp-214h] BYREF
  _BYTE v29[460]; // [esp+50h] [ebp-1D0h] BYREF
  int v30; // [esp+21Ch] [ebp-4h] BYREF
  int savedregs; // [esp+220h] [ebp+0h] BYREF

  v30 = a2;
  System::__linkproc__ LStrAddRef(a2);
  v27 = &savedregs;
  v26[1] = (unsigned int)&loc_47FEF1;
  v26[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v26);
  System::__linkproc__ Assign(v29, v30);
  System::__linkproc__ RewritText(v29);
  if ( (unsigned __int8)sub_46FDBC(v29, "МК |I8-6|I5-3|I2-0|    D     |  A |  B  | C0  OE   SC1-0")
    && (v3 = sub_470620(this->MKMemo1), (_BYTE)v3) )
  {
    LOBYTE(v3) = 1;
  }
  else
  {
    v3 = 0;
  }
  v4 = v3;
  Controls::TControl::GetText(this->Edit1);
  sub_473AAC(this->MKMemo1, *(_DWORD *)(this + 1688), v28[16]);
  sub_473AFC(this->MKMemo1, v29);
  Controls::TControl::GetText(this->RGd19);
  v5 = sub_404F34(v29, v28[15]);
  System::__linkproc__ WriteLn(v5);
  Controls::TControl::GetText(this->Rgd20);
  v6 = sub_404F34(v29, v28[14]);
  System::__linkproc__ WriteLn(v6);
  Controls::TControl::GetText(this->Rgd21);
  v7 = sub_404F34(v29, v28[13]);
  System::__linkproc__ WriteLn(v7);
  Controls::TControl::GetText(this->Rgd22);
  v8 = sub_404F34(v29, v28[12]);
  System::__linkproc__ WriteLn(v8);
  Controls::TControl::GetText(this->Rgd23);
  v9 = sub_404F34(v29, v28[11]);
  System::__linkproc__ WriteLn(v9);
  Controls::TControl::GetText(this->Rgd24);
  v10 = sub_404F34(v29, v28[10]);
  System::__linkproc__ WriteLn(v10);
  Controls::TControl::GetText(this->Rgd25);
  v11 = sub_404F34(v29, v28[9]);
  System::__linkproc__ WriteLn(v11);
  Controls::TControl::GetText(this->Rgd26);
  v12 = sub_404F34(v29, v28[8]);
  System::__linkproc__ WriteLn(v12);
  Controls::TControl::GetText(this->RGd38);
  v13 = sub_404F34(v29, v28[7]);
  System::__linkproc__ WriteLn(v13);
  Controls::TControl::GetText(this->RGd39);
  v14 = sub_404F34(v29, v28[6]);
  System::__linkproc__ WriteLn(v14);
  Controls::TControl::GetText(this->RGd40);
  v15 = sub_404F34(v29, v28[5]);
  System::__linkproc__ WriteLn(v15);
  Controls::TControl::GetText(this->RGd41);
  v16 = sub_404F34(v29, v28[4]);
  System::__linkproc__ WriteLn(v16);
  Controls::TControl::GetText(this->RGd42);
  v17 = sub_404F34(v29, v28[3]);
  System::__linkproc__ WriteLn(v17);
  Controls::TControl::GetText(this->RGd43);
  v18 = sub_404F34(v29, v28[2]);
  System::__linkproc__ WriteLn(v18);
  Controls::TControl::GetText(this->RGd44);
  v19 = sub_404F34(v29, v28[1]);
  System::__linkproc__ WriteLn(v19);
  Controls::TControl::GetText(this->RGd45);
  v20 = sub_404F34(v29, v28[0]);
  System::__linkproc__ WriteLn(v20);
  for ( i = 0; i != 16; ++i )
  {
    v22 = *(_DWORD *)(this + 4 * i + 1560);
    if ( (*(unsigned __int8 (__fastcall **)(int))(*(_DWORD *)v22 + 80))(v22) == 1 )
      LOBYTE(v23) = 49;
    else
      LOBYTE(v23) = 48;
    v24 = System::__linkproc__ Write0Char(v29, v23);
    System::__linkproc__ WriteLn(v24);
  }
  System::__linkproc__ Close(v29);
  if ( !(_BYTE)v4 )
    System::__linkproc__ Erase(v29);
  __writefsdword(0, v26[0]);
  v27 = (int *)&loc_47FEF8;
  System::__linkproc__ LStrArrayClr(v28, 17);
  System::__linkproc__ LStrClr(&v30);
  return v4;
}
```

## `MenuSaveAsClick` — `TFormPerforator000001` @ `0x47ff48`

- Привязан: `FormPerforator000001/MainMenu1/N1/MenuSaveAs` (TMenuItem) → `OnClick` — Caption: `Сохранить &как...`; Hint: `Записать микропрограмму в файл с новым именем`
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
  v9[1] = (unsigned int)&loc_4800B5;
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
      v4 = Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48B450[0], v6, "Что делать?", 0x23u);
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
      System::__linkproc__ LStrAsg(this + 386, v14);
      System::__linkproc__ LStrCatN(&v13, 3, v7, " - ", *(this + 386));
      Controls::TControl::SetText((Controls::TControl *)this, v13);
      Stdctrls::TCustomEdit::SetModified(*this->Edit1, 0);
    }
    else
    {
      Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48B450[0], "При записи файла с микропрограммой произошла ошибка. На диске не хватает места или он не форматирован.", "Ошибка", 0x10u);
    }
  }
  __writefsdword(0, v9[0]);
  v10 = (int *)&loc_4800BC;
  System::__linkproc__ LStrClr(&v13);
  System::__linkproc__ LStrArrayClr(&v14, 3);
  System::__linkproc__ LStrClr(&v17);
  return System::__linkproc__ LStrClr(&v18);
}
```

## `MenuSaveClick` — `TFormPerforator000001` @ `0x480180`

- Привязан: `FormPerforator000001/MainMenu1/N1/MenuSave` (TMenuItem) → `OnClick` — Caption: `&Сохранить`; ShortCut: `Ctrl+S`; Hint: `Записать микропрограмму из окна редактирования в файл`
- Строки:
  - `При записи файла с микропрограммой произошла ошибка. На диске не хватает места или он не форматирован.`
  - `Ошибка`

```c
int __fastcall MenuSaveClick(Controls::TControl *this, int a2)
{
  if ( !*((_DWORD *)this + 386) )
    return MenuSaveAsClick((Dialogs::TOpenDialog **)this, (int)this, a2);
  if ( (unsigned __int8)SaveAll((int)this, *((_DWORD *)this + 386)) )
    return Stdctrls::TCustomEdit::SetModified(*((Stdctrls::TCustomEdit **)this + 346), 0);
  return Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48B450[0], "При записи файла с микропрограммой произошла ошибка. На диске не хватает места или он не форматирован.", "Ошибка", 0x10u);
}
```

## `MenuAboutClick` — `TFormPerforator000001` @ `0x480248`

- Привязан: `FormPerforator000001/MainMenu1/N15/MenuAbout` (TMenuItem) → `OnClick` — Caption: `О программе...`
- Строки:
  - `Имитатор операционного устройства \r\r\nВерсия 1.0   `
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
  v3[1] = (unsigned int)&loc_4802A4;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  System::__linkproc__ LStrCat3((int)&v5, "Имитатор операционного устройства \r\r\nВерсия 1.0   ", *(void **)(this + 1700));
  v1 = (const CHAR *)System::__linkproc__ LStrToPChar(v5);
  Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48B450[0], v1, "О программе", 0);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_4802AB;
  return System::__linkproc__ LStrClr(&v5);
}
```

## `MenuResetClick` — `TFormPerforator000001` @ `0x4802f8`

- Привязан: `FormPerforator000001/MainMenu1/N12/MenuReset` (TMenuItem) → `OnClick` — Caption: `&Сброс`; ShortCut: `Ctrl+R`; Hint: `Выполнить сброс АЛУ`
- Компоненты: `Label61`, `Label62`, `Label63`, `Label64`, `Label65`, `Label66`, `Label67`, `Label68`, `Label81`, `Label82`, `Label83`, `Label84`, `Label85`, `Label86`, `Label87`, `Label88`, `pBusY1`, `pBusD1`, `pPQ1`, `pBusY2`, `pBusD2`, `pPQ2`, `pF31`, `pZ1`, `pOVR1`, `pC41`, `pPR01`, `pPR71`, `pPQ01`, `pPQ71`, `pF32`, `pZ2`, `pOVR2`, `pC42`, `pPR02`, `pPR72`, `pPQ02`, `pPQ72`, `MKMemo1`, `lMKExec`, `Edit1`
- Строки:
  - `........`
  - `.`

```c
Controls::TControl *__fastcall MenuResetClick(Controls::TControl **this)
{
  int i; // esi
  int j; // esi
  int v4; // edx
  int v5; // edx
  int v6; // edx
  int v7; // edx
  int v8; // edx
  int v9; // edx
  int v10; // edx
  int v11; // edx
  int v12; // edx
  int v13; // edx
  int v14; // edx
  int v15; // edx
  int v16; // edx
  int v17; // edx
  int v18; // edx
  int v19; // edx
  int v20; // edx
  int v21; // edx
  int v22; // edx
  int v23; // edx
  int v24; // edx
  int v25; // edx
  int v26; // edx
  int v27; // edx
  int v28; // edx
  int v29; // edx
  int v30; // edx
  int v31; // edx
  int v32; // edx
  int v33; // edx
  int v34; // edx
  int v35; // edx
  Controls::TControl *result; // eax

  for ( i = 0; i != 16; ++i )
  {
    Controls::TControl::SetText(*(this + i + 390), (const int)"........");
    Controls::TControl::SetColor(*(this + i + 390), -16777201);
    Controls::TControl::SetText(*(this + i + 406), (const int)"........");
    Controls::TControl::SetColor(*(this + i + 406), -16777201);
  }
  for ( j = 0; j != 8; ++j )
  {
    (*(void (__fastcall **)(_DWORD, _DWORD))(*(_DWORD *)*(this + j + 390) + 100))(*(this + j + 390), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*(_DWORD *)*(this + j + 398) + 100))(*(this + j + 398), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*(_DWORD *)*(this + j + 406) + 100))(*(this + j + 406), 0);
    (*(void (__fastcall **)(_DWORD, _DWORD))(*(_DWORD *)*(this + j + 414) + 100))(*(this + j + 414), 0);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label61 + 80))(*this->Label61) == 1 )
  {
    LOBYTE(v4) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 390) + 100))(*(this + 390), v4);
    LOBYTE(v5) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 406) + 100))(*(this + 406), v5);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label62 + 80))(*this->Label62) == 1 )
  {
    LOBYTE(v6) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 391) + 100))(*(this + 391), v6);
    LOBYTE(v7) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 407) + 100))(*(this + 407), v7);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label63 + 80))(*this->Label63) == 1 )
  {
    LOBYTE(v8) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 392) + 100))(*(this + 392), v8);
    LOBYTE(v9) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 408) + 100))(*(this + 408), v9);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label64 + 80))(*this->Label64) == 1 )
  {
    LOBYTE(v10) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 393) + 100))(*(this + 393), v10);
    LOBYTE(v11) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 409) + 100))(*(this + 409), v11);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label65 + 80))(*this->Label65) == 1 )
  {
    LOBYTE(v12) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 394) + 100))(*(this + 394), v12);
    LOBYTE(v13) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 410) + 100))(*(this + 410), v13);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label66 + 80))(*this->Label66) == 1 )
  {
    LOBYTE(v14) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 395) + 100))(*(this + 395), v14);
    LOBYTE(v15) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 411) + 100))(*(this + 411), v15);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label67 + 80))(*this->Label67) == 1 )
  {
    LOBYTE(v16) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 396) + 100))(*(this + 396), v16);
    LOBYTE(v17) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 412) + 100))(*(this + 412), v17);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label68 + 80))(*this->Label68) == 1 )
  {
    LOBYTE(v18) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 397) + 100))(*(this + 397), v18);
    LOBYTE(v19) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 413) + 100))(*(this + 413), v19);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label81 + 80))(*this->Label81) == 1 )
  {
    LOBYTE(v20) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 398) + 100))(*(this + 398), v20);
    LOBYTE(v21) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 414) + 100))(*(this + 414), v21);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label82 + 80))(*this->Label82) == 1 )
  {
    LOBYTE(v22) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 399) + 100))(*(this + 399), v22);
    LOBYTE(v23) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 415) + 100))(*(this + 415), v23);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label83 + 80))(*this->Label83) == 1 )
  {
    LOBYTE(v24) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 400) + 100))(*(this + 400), v24);
    LOBYTE(v25) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 416) + 100))(*(this + 416), v25);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label84 + 80))(*this->Label84) == 1 )
  {
    LOBYTE(v26) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 401) + 100))(*(this + 401), v26);
    LOBYTE(v27) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 417) + 100))(*(this + 417), v27);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label85 + 80))(*this->Label85) == 1 )
  {
    LOBYTE(v28) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 402) + 100))(*(this + 402), v28);
    LOBYTE(v29) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 418) + 100))(*(this + 418), v29);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label86 + 80))(*this->Label86) == 1 )
  {
    LOBYTE(v30) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 403) + 100))(*(this + 403), v30);
    LOBYTE(v31) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 419) + 100))(*(this + 419), v31);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label87 + 80))(*this->Label87) == 1 )
  {
    LOBYTE(v32) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 404) + 100))(*(this + 404), v32);
    LOBYTE(v33) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 420) + 100))(*(this + 420), v33);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*(_DWORD *)*this->Label88 + 80))(*this->Label88) == 1 )
  {
    LOBYTE(v34) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 405) + 100))(*(this + 405), v34);
    LOBYTE(v35) = 1;
    (*(void (__fastcall **)(_DWORD, int))(*(_DWORD *)*(this + 421) + 100))(*(this + 421), v35);
  }
  Controls::TControl::SetText(*this->pBusY1, (const int)"........");
  Controls::TControl::SetText(*this->pBusD1, (const int)"........");
  Controls::TControl::SetText(*this->pPQ1, (const int)"........");
  Controls::TControl::SetText(*this->pBusY2, (const int)"........");
  Controls::TControl::SetText(*this->pBusD2, (const int)"........");
  Controls::TControl::SetText(*this->pPQ2, (const int)"........");
  Controls::TControl::SetText(*this->pF31, (const int)".");
  Controls::TControl::SetText(*this->pZ1, (const int)".");
  Controls::TControl::SetText(*this->pOVR1, (const int)".");
  Controls::TControl::SetText(*this->pC41, (const int)".");
  Controls::TControl::SetText(*this->pPR01, (const int)".");
  Controls::TControl::SetText(*this->pPR71, (const int)".");
  Controls::TControl::SetText(*this->pPQ01, (const int)".");
  Controls::TControl::SetText(*this->pPQ71, (const int)".");
  Controls::TControl::SetText(*this->pF32, (const int)".");
  Controls::TControl::SetText(*this->pZ2, (const int)".");
  Controls::TControl::SetText(*this->pOVR2, (const int)".");
  Controls::TControl::SetText(*this->pC42, (const int)".");
  Controls::TControl::SetText(*this->pPR02, (const int)".");
  Controls::TControl::SetText(*this->pPR72, (const int)".");
  Controls::TControl::SetText(*this->pPQ02, (const int)".");
  Controls::TControl::SetText(*this->pPQ72, (const int)".");
  Controls::TControl::SetColor(*this->pBusY1, -16777201);
  Controls::TControl::SetColor(*this->pBusD1, -16777201);
  Controls::TControl::SetColor(*this->pPQ1, -16777201);
  Controls::TControl::SetColor(*this->pBusY2, -16777201);
  Controls::TControl::SetColor(*this->pBusD2, -16777201);
  Controls::TControl::SetColor(*this->pPQ2, -16777201);
  Controls::TControl::SetColor(*this->pF31, -16777201);
  Controls::TControl::SetColor(*this->pZ1, -16777201);
  Controls::TControl::SetColor(*this->pOVR1, -16777201);
  Controls::TControl::SetColor(*this->pC41, -16777201);
  Controls::TControl::SetColor(*this->pPR01, -16777201);
  Controls::TControl::SetColor(*this->pPR71, -16777201);
  Controls::TControl::SetColor(*this->pPQ01, -16777201);
  Controls::TControl::SetColor(*this->pPQ71, -16777201);
  Controls::TControl::SetColor(*this->pF32, -16777201);
  Controls::TControl::SetColor(*this->pZ2, -16777201);
  Controls::TControl::SetColor(*this->pOVR2, -16777201);
  Controls::TControl::SetColor(*this->pC42, -16777201);
  Controls::TControl::SetColor(*this->pPR02, -16777201);
  Controls::TControl::SetColor(*this->pPR72, -16777201);
  Controls::TControl::SetColor(*this->pPQ02, -16777201);
  Controls::TControl::SetColor(*this->pPQ72, -16777201);
  unknown_libname_839(*this->pBusY1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pBusD1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pPQ1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pBusY2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pBusD2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pPQ2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pF31, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pZ1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pOVR1, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pC41, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pPR01, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pPR71, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pPQ01, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pPQ71, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pF32, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pZ2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pOVR2, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pC42, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pPR02, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pPR72, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pPQ02, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->pPQ72, *((_DWORD *)*this->MKMemo1 + 26));
  unknown_libname_839(*this->lMKExec, *((_DWORD *)*this->MKMemo1 + 26));
  Controls::TControl::SetText(*this->lMKExec, 0);
  *((_BYTE *)this + 1554) = 1;
  sub_47E824(this);
  *((_BYTE *)this + 1552) = 1;
  result = *(this + 136);
  if ( result == *this->Edit1 )
  {
    sub_473A18(*this->MKMemo1);
    return (Controls::TControl *)CheckEdit1((int)this);
  }
  return result;
}
```

## `FormClose` — `TFormPerforator000001` @ `0x480b10`

- Привязан: `FormPerforator000001` (TFormPerforator000001) → `OnClose` — Caption: `Имитатор операционного устройства`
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
    result = Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48B450[0], "В микропрограмму были внесены изменения. Сохранить?", "Изменения в микропрограмме", 0x23u)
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

## `MenuExecMKAndStepClick` — `TFormPerforator000001` @ `0x480bc8`

- Привязан: `FormPerforator000001/MainMenu1/N12/MenuExecMKAndStep` (TMenuItem) → `OnClick` — Caption: `&Микрокоманду`; ShortCut: `F8`; Hint: `Выполнить микрокоманду с автоматическим переходом к следующей`
- Компоненты: `MKMemo1`

```c
int __fastcall MenuExecMKAndStepClick(int this, int a2)
{
  Controls::TWinControl *v3; // esi

  Model(this, a2);
  v3 = this->MKMemo1;
  sub_4735B8(v3);
  return sub_4735C4(v3);
}
```

## `Model` — `TFormPerforator000001` @ `0x480e88`

- Привязан: `FormPerforator000001/MainMenu1/N12/MenuExecMkAndStop` (TMenuItem) → `OnClick` — Caption: `Микрокоманду &без перехода к след.`; ShortCut: `F7`; Hint: `Выполнить микрокоманду без автоматического перехода к следующей`
- Компоненты: `Action2`, `pPQ2`, `pBusD2`, `MKMemo1`, `lMKExec`, `pC42`, `pOVR2`, `pF32`, `pZ2`, `pC41`, `pOVR1`, `pF31`, `pZ1`, `pBusY2`, `pPQ02`, `pPR02`, `pPQ72`, `pPR72`, `pPQ71`, `pPQ01`, `pPR71`, `pPR01`
- Строки:
  - `00000000`
  - ` `
  - `  |  `
  - `1`
  - `0`
  - `ZZZZZZZZ`
  - `Z`

```c
int __fastcall Model(int this, int a2)
{
  int i; // esi
  int j; // esi
  Classes::TCollectionItem *v5; // eax
  int v6; // ecx
  int k; // esi
  int v8; // ecx
  char v9; // al
  int v10; // esi
  int v11; // esi
  int v12; // edi
  int v13; // esi
  int v14; // esi
  int v15; // esi
  int v25; // eax
  __int16 v32; // ax
  __int16 v33; // kr00_2
  __int16 v34; // ax
  int v39; // eax
  __int16 v46; // ax
  __int16 v47; // kr04_2
  unsigned __int16 v48; // ax
  int v49; // esi
  int v50; // esi
  int v51; // esi
  int v52; // esi
  int ExceptionList; // [esp-Ch] [ebp-114h] BYREF
  void *v55; // [esp-8h] [ebp-110h]
  int *v56; // [esp-4h] [ebp-10Ch]
  void *v57; // [esp+0h] [ebp-108h]
  int v58; // [esp+Ch] [ebp-FCh] BYREF
  int v59; // [esp+10h] [ebp-F8h] BYREF
  int v60; // [esp+14h] [ebp-F4h] BYREF
  int v61; // [esp+18h] [ebp-F0h] BYREF
  int v62; // [esp+1Ch] [ebp-ECh] BYREF
  int v63; // [esp+20h] [ebp-E8h] BYREF
  int v64[8]; // [esp+24h] [ebp-E4h] BYREF
  int v65; // [esp+44h] [ebp-C4h] BYREF
  int v66; // [esp+48h] [ebp-C0h] BYREF
  int v67; // [esp+4Ch] [ebp-BCh] BYREF
  int v68; // [esp+50h] [ebp-B8h] BYREF
  int v69; // [esp+54h] [ebp-B4h] BYREF
  int v70; // [esp+58h] [ebp-B0h] BYREF
  int v71; // [esp+5Ch] [ebp-ACh] BYREF
  int v72; // [esp+60h] [ebp-A8h] BYREF
  int v73; // [esp+64h] [ebp-A4h] BYREF
  int v74[9]; // [esp+68h] [ebp-A0h] BYREF
  int v75; // [esp+8Ch] [ebp-7Ch] BYREF
  int v76[6]; // [esp+90h] [ebp-78h] BYREF
  int v77; // [esp+A8h] [ebp-60h] BYREF
  int v78; // [esp+ACh] [ebp-5Ch] BYREF
  int v79; // [esp+B0h] [ebp-58h] BYREF
  int v80; // [esp+B4h] [ebp-54h] BYREF
  int v81; // [esp+B8h] [ebp-50h] BYREF
  int v82; // [esp+BCh] [ebp-4Ch] BYREF
  int v83; // [esp+C0h] [ebp-48h] BYREF
  int v84; // [esp+C4h] [ebp-44h] BYREF
  int v85; // [esp+C8h] [ebp-40h] BYREF
  int v86; // [esp+CCh] [ebp-3Ch] BYREF
  int v87; // [esp+D0h] [ebp-38h] BYREF
  int v88; // [esp+D4h] [ebp-34h] BYREF
  int v89; // [esp+D8h] [ebp-30h] BYREF
  int v90; // [esp+E0h] [ebp-28h] BYREF
  int v91; // [esp+E4h] [ebp-24h] BYREF
  int v92; // [esp+E8h] [ebp-20h] BYREF
  int v93; // [esp+ECh] [ebp-1Ch] BYREF
  char v94; // [esp+F0h] [ebp-18h]
  char v95; // [esp+F1h] [ebp-17h]
  unsigned __int8 v96; // [esp+F2h] [ebp-16h]
  unsigned __int8 v97; // [esp+F3h] [ebp-15h]
  unsigned __int8 v98; // [esp+F4h] [ebp-14h]
  unsigned __int8 v99; // [esp+F5h] [ebp-13h]
  unsigned __int8 v100; // [esp+F6h] [ebp-12h]
  char v101; // [esp+F7h] [ebp-11h]
  int v102; // [esp+F8h] [ebp-10h]
  int v103; // [esp+FCh] [ebp-Ch]
  unsigned __int8 v104; // [esp+101h] [ebp-7h]
  bool v105; // [esp+102h] [ebp-6h]
  char v106; // [esp+103h] [ebp-5h]
  unsigned __int8 v107; // [esp+104h] [ebp-4h]
  __int16 v108; // [esp+105h] [ebp-3h]
  char v109; // [esp+107h] [ebp-1h]
  int savedregs; // [esp+108h] [ebp+0h] BYREF

  v103 = a2;
  v56 = &savedregs;
  v55 = &loc_481D97;
  ExceptionList = (int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  System::__linkproc__ CallDynaInst(this->Action2);
  Actnlist::TCustomAction::SetEnabled(this->Action2, 0);
  *(_BYTE *)(this + 1554) = 0;
  sub_480BF0(this);
  Controls::TControl::SetColor(this->pPQ2, -16777201);
  Controls::TControl::SetColor(this->pBusD2, -16777201);
  for ( i = 0; i != 16; ++i )
    Controls::TControl::SetColor(*(_DWORD *)(this + 4 * i + 1624), -16777201);
  if ( *(_BYTE *)(this + 1552) )
  {
    *(_BYTE *)(this + 1552) = 0;
    Controls::TControl::SetText(this->pPQ2, (const int)"00000000");
    Controls::TControl::SetText(this->pBusD2, (const int)"00000000");
    for ( j = 0; j != 16; ++j )
      Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * j + 1624), (const int)"00000000");
  }
  v102 = sub_4735B8(this->MKMemo1);
  (*(void (__fastcall **)(_DWORD, int, int *, int))(**(_DWORD **)(this->MKMemo1 + 544) + 12))(
    *(_DWORD *)(this->MKMemo1 + 544),
    v102,
    &v92,
    ExceptionList);
  Controls::TControl::SetText(this->lMKExec, v92);
  (*(void (__fastcall **)(_DWORD, int, int *))(**(_DWORD **)(this->MKMemo1 + 544) + 12))(
    *(_DWORD *)(this->MKMemo1 + 544),
    v102 + 1,
    &v91);
  ExceptionList = v91;
  v5 = (Classes::TCollectionItem *)sub_43A168(
                                     *(Webcomp::TWebComponentList **)(*(_DWORD *)(*(_DWORD *)off_48B55C + 768) + 520),
                                     1);
  unknown_libname_632(v5);
  ExceptionList = (int)" ";
  Controls::TControl::GetText(this->lMKExec);
  System::__linkproc__ LStrCopy(&v90);
  System::__linkproc__ LStrCatN(&v93, 3, v6, v90, " ");
  for ( k = 0; k != 16; ++k )
  {
    if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(**(_DWORD **)(this + 4 * k + 1560) + 80))(*(_DWORD *)(this + 4 * k + 1560)) == 1 )
    {
      ExceptionList = v93;
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * k + 1624));
      System::__linkproc__ LStrCatN(&v93, 3, v8, "  |  ", v89);
    }
  }
  (*(void (__fastcall **)(_DWORD, int, int))(**(_DWORD **)(*(_DWORD *)off_48B55C + 760) + 212))(
    *(_DWORD *)(*(_DWORD *)off_48B55C + 760),
    v93,
    v103);
  sub_473500(&v88);
  v101 = sub_46F6FC(v88);
  sub_473500(&v87);
  v100 = sub_46F6FC(v87);
  sub_473500(&v86);
  v99 = sub_46F6FC(v86);
  sub_473500(&v85);
  v98 = sub_46F6FC(v85);
  sub_473500(&v84);
  v97 = sub_46F6FC(v84);
  sub_473500(&v83);
  v96 = sub_46F6FC(v83);
  sub_473500(&v82);
  v109 = sub_46F6FC(v82);
  sub_473500(&v81);
  v94 = sub_46F6FC(v81);
  sub_473500(&v80);
  ExceptionList = 2 * sub_46F6FC(v80);
  sub_473500(&v79);
  v9 = sub_46F6FC(v79);
  v95 = v9 | ExceptionList;
  Controls::TControl::GetText(this->pPQ2);
  v104 = sub_46F6FC(v78);
  sub_46F840(v98, 8, &v77, v57, v56, v55);
  Controls::TControl::SetText(this->pBusD2, v77);
  switch ( v101 )
  {
    case 0:
      v10 = v97;
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * v97 + 1624));
      HIBYTE(v108) = sub_46F6FC(v76[5]);
      LOBYTE(v108) = v104;
      Controls::TControl::SetColor(*(_DWORD *)(this + 4 * v10 + 1624), 65280);
      Controls::TControl::SetColor(this->pPQ2, 65280);
      break;
    case 1:
      v11 = v97;
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * v97 + 1624));
      HIBYTE(v108) = sub_46F6FC(v76[4]);
      v12 = v96;
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * v96 + 1624));
      LOBYTE(v108) = sub_46F6FC(v76[3]);
      Controls::TControl::SetColor(*(_DWORD *)(this + 4 * v11 + 1624), 65280);
      Controls::TControl::SetColor(*(_DWORD *)(this + 4 * v12 + 1624), 65280);
      break;
    case 2:
      v108 = v104;
      Controls::TControl::SetColor(this->pPQ2, 65280);
      break;
    case 3:
      HIBYTE(v108) = 0;
      v13 = v96;
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * v96 + 1624));
      LOBYTE(v108) = sub_46F6FC(v76[2]);
      Controls::TControl::SetColor(*(_DWORD *)(this + 4 * v13 + 1624), 65280);
      break;
    case 4:
      HIBYTE(v108) = 0;
      v14 = v97;
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * v97 + 1624));
      LOBYTE(v108) = sub_46F6FC(v76[1]);
      Controls::TControl::SetColor(*(_DWORD *)(this + 4 * v14 + 1624), 65280);
      break;
    case 5:
      HIBYTE(v108) = v98;
      v15 = v97;
      Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * v97 + 1624));
      LOBYTE(v108) = sub_46F6FC(v76[0]);
      Controls::TControl::SetColor(this->pBusD2, 65280);
      Controls::TControl::SetColor(*(_DWORD *)(this + 4 * v15 + 1624), 65280);
      break;
    case 6:
      HIBYTE(v108) = v98;
      LOBYTE(v108) = v104;
      Controls::TControl::SetColor(this->pBusD2, 65280);
      Controls::TControl::SetColor(this->pPQ2, 65280);
      break;
    case 7:
      HIBYTE(v108) = v98;
      LOBYTE(v108) = 0;
      Controls::TControl::SetColor(this->pBusD2, 65280);
      break;
    default:
      break;
  }
  v106 = 0;
  v105 = 0;
  _CF = 0;
  _OF = 0;
  _ZF = 1;
  _SF = 0;
  switch ( v99 )
  {
    case 0u:
      HIWORD(ExceptionList) = v99;
      __asm { pushfw }
      v107 = v108 + (v109 != 0) + HIBYTE(v108);
      v106 = __CFADD__(v109 != 0, HIBYTE(v108)) | __CFADD__((_BYTE)v108, (v109 != 0) + HIBYTE(v108));
      v105 = __OFADD__(v109 != 0, HIBYTE(v108)) | __OFADD__((_BYTE)v108, (v109 != 0) + HIBYTE(v108));
      __asm { popfw }
      break;
    case 1u:
      HIWORD(ExceptionList) = v99;
      __asm { pushfw }
      v107 = v108 - ((v109 == 0) + HIBYTE(v108));
      v106 = (unsigned __int8)v108 < (unsigned __int8)((v109 == 0) + HIBYTE(v108));
      v105 = __OFSUB__((_BYTE)v108, (v109 == 0) + HIBYTE(v108));
      __asm { popfw }
      break;
    case 2u:
      HIWORD(ExceptionList) = v99;
      __asm { pushfw }
      v107 = HIBYTE(v108) - ((v109 == 0) + v108);
      v106 = HIBYTE(v108) < (unsigned __int8)((v109 == 0) + v108);
      v105 = __OFSUB__(HIBYTE(v108), (v109 == 0) + v108);
      __asm { popfw }
      break;
    case 3u:
      v107 = v108 | HIBYTE(v108);
      break;
    case 4u:
      v107 = v108 & HIBYTE(v108);
      break;
    case 5u:
      v107 = v108 & ~HIBYTE(v108);
      break;
    case 6u:
      v107 = v108 ^ HIBYTE(v108);
      break;
    case 7u:
      v107 = ~(v108 ^ HIBYTE(v108));
      break;
    default:
      break;
  }
  if ( v106 )
    Controls::TControl::SetText(this->pC42, (const int)"1");
  else
    Controls::TControl::SetText(this->pC42, (const int)"0");
  if ( v105 )
    Controls::TControl::SetText(this->pOVR2, (const int)"1");
  else
    Controls::TControl::SetText(this->pOVR2, (const int)"0");
  sub_46F840((v107 >> 7) & 1, 1, &v75, v57, v56, v55);
  Controls::TControl::SetText(this->pF32, v75);
  if ( v107 )
    Controls::TControl::SetText(this->pZ2, (const int)"0");
  else
    Controls::TControl::SetText(this->pZ2, (const int)"1");
  Controls::TControl::GetText(this->pC42);
  ExceptionList = v74[8];
  Controls::TControl::GetText(this->pC41);
  System::__linkproc__ LStrCmp(ExceptionList, v74[7]);
  if ( _ZF )
    Controls::TControl::SetColor(this->pC42, -16777201);
  else
    Controls::TControl::SetColor(this->pC42, 0xFFFF);
  Controls::TControl::GetText(this->pOVR2);
  ExceptionList = v74[6];
  Controls::TControl::GetText(this->pOVR1);
  System::__linkproc__ LStrCmp(ExceptionList, v74[5]);
  if ( _ZF )
    Controls::TControl::SetColor(this->pOVR2, -16777201);
  else
    Controls::TControl::SetColor(this->pOVR2, 0xFFFF);
  Controls::TControl::GetText(this->pF32);
  ExceptionList = v74[4];
  Controls::TControl::GetText(this->pF31);
  System::__linkproc__ LStrCmp(ExceptionList, v74[3]);
  if ( _ZF )
    Controls::TControl::SetColor(this->pF32, -16777201);
  else
    Controls::TControl::SetColor(this->pF32, 0xFFFF);
  Controls::TControl::GetText(this->pZ2);
  ExceptionList = v74[2];
  Controls::TControl::GetText(this->pZ1);
  System::__linkproc__ LStrCmp(ExceptionList, v74[1]);
  if ( _ZF )
    Controls::TControl::SetColor(this->pZ2, -16777201);
  else
    Controls::TControl::SetColor(this->pZ2, 0xFFFF);
  if ( v94 == 1 )
  {
    Controls::TControl::SetText(this->pBusY2, (const int)"ZZZZZZZZ");
  }
  else if ( v100 == 2 )
  {
    Controls::TControl::GetText(*(Controls::TControl **)(this + 4 * v97 + 1624));
    Controls::TControl::SetText(this->pBusY2, v74[0]);
  }
  else
  {
    sub_46F840(v107, 8, &v73, v57, v56, v55);
    Controls::TControl::SetText(this->pBusY2, v73);
  }
  if ( v100 < 4u )
  {
    Controls::TControl::SetText(this->pPQ02, (const int)"Z");
    Controls::TControl::SetText(this->pPR02, (const int)"Z");
    Controls::TControl::SetText(this->pPQ72, (const int)"Z");
    Controls::TControl::SetText(this->pPR72, (const int)"Z");
  }
  if ( (unsigned __int8)(v100 - 4) < 2u )
  {
    sub_46F840(v104 & 1, 1, &v72, v57, v56, v55);
    Controls::TControl::SetText(this->pPQ02, v72);
    sub_46F840(v107 & 1, 1, &v71, v57, v56, v55);
    v25 = Controls::TControl::SetText(this->pPR02, v71);
    _CF = v95 == 0;
    _OF = __OFSUB__(v95, 1);
    LOBYTE(v25) = v95 - 1;
    _ZF = v95 == 1;
    _SF = (char)(v95 - 1) < 0;
    if ( v95 )
    {
      if ( v95 == 1 )
      {
        __asm { pushfw }
        LOWORD(ExceptionList) = v25;
        v107 = __ROR1__(v107, 1);
        v104 = __ROR1__(v104, 1);
        __asm { popfw }
      }
      else
      {
        _OF = __OFSUB__((_BYTE)v25, 1);
        LOBYTE(v25) = v95 - 2;
        _ZF = v95 == 2;
        _SF = (char)(v95 - 2) < 0;
        if ( v95 == 2 )
        {
          __asm { pushfw }
          LOWORD(ExceptionList) = v25;
          HIBYTE(v32) = v107;
          LOBYTE(v32) = v104;
          v33 = __ROR2__(v32, 1);
          v107 = HIBYTE(v33);
          v104 = v33;
          __asm { popfw }
        }
        else
        {
          _OF = __OFSUB__((_BYTE)v25, 1);
          _ZF = v95 == 3;
          _SF = (char)(v95 - 3) < 0;
          if ( v95 == 3 )
          {
            __asm { pushfw }
            LOBYTE(v25) = v95 - 3;
            LOWORD(ExceptionList) = v25;
            HIBYTE(v34) = v107;
            LOBYTE(v34) = v104;
            v107 = (unsigned __int16)(v34 >> 1) >> 8;
            v104 = v34 >> 1;
            __asm { popfw }
          }
        }
      }
    }
    else
    {
      __asm { pushfw }
      LOWORD(ExceptionList) = v25;
      v107 >>= 1;
      v104 >>= 1;
      __asm { popfw }
    }
    sub_46F840((v104 >> 7) & 1, 1, &v70, v57, v56, v55);
    Controls::TControl::SetText(this->pPQ72, v70);
    sub_46F840((v107 >> 7) & 1, 1, &v69, v57, v56, v55);
    Controls::TControl::SetText(this->pPR72, v69);
  }
  if ( (unsigned __int8)(v100 - 6) < 2u )
  {
    sub_46F840((v104 >> 7) & 1, 1, &v68, v57, v56, v55);
    Controls::TControl::SetText(this->pPQ72, v68);
    sub_46F840((v107 >> 7) & 1, 1, &v67, v57, v56, v55);
    v39 = Controls::TControl::SetText(this->pPR72, v67);
    _CF = v95 == 0;
    _OF = __OFSUB__(v95, 1);
    LOBYTE(v39) = v95 - 1;
    _ZF = v95 == 1;
    _SF = (char)(v95 - 1) < 0;
    if ( v95 )
    {
      if ( v95 == 1 )
      {
        __asm { pushfw }
        LOWORD(ExceptionList) = v39;
        v107 = __ROL1__(v107, 1);
        v104 = __ROL1__(v104, 1);
        __asm { popfw }
      }
      else
      {
        _OF = __OFSUB__((_BYTE)v39, 1);
        LOBYTE(v39) = v95 - 2;
        _ZF = v95 == 2;
        _SF = (char)(v95 - 2) < 0;
        if ( v95 == 2 )
        {
          __asm { pushfw }
          LOWORD(ExceptionList) = v39;
          HIBYTE(v46) = v107;
          LOBYTE(v46) = v104;
          v47 = __ROL2__(v46, 1);
          v107 = HIBYTE(v47);
          v104 = v47;
          __asm { popfw }
        }
        else
        {
          _OF = __OFSUB__((_BYTE)v39, 1);
          _ZF = v95 == 3;
          _SF = (char)(v95 - 3) < 0;
          if ( v95 == 3 )
          {
            __asm { pushfw }
            LOBYTE(v39) = v95 - 3;
            LOWORD(ExceptionList) = v39;
            HIBYTE(v48) = v107;
            LOBYTE(v48) = v104;
            v107 = v48 >> 7;
            v104 *= 2;
            __asm { popfw }
          }
        }
      }
    }
    else
    {
      v107 *= 2;
      v104 *= 2;
    }
    sub_46F840(v104 & 1, 1, &v66, v57, v56, v55);
    Controls::TControl::SetText(this->pPQ02, v66);
    sub_46F840(v107 & 1, 1, &v65, v57, v56, v55);
    Controls::TControl::SetText(this->pPR02, v65);
  }
  Controls::TControl::GetText(this->pPQ72);
  ExceptionList = v64[7];
  Controls::TControl::GetText(this->pPQ71);
  System::__linkproc__ LStrCmp(ExceptionList, v64[6]);
  if ( _ZF )
    Controls::TControl::SetColor(this->pPQ72, -16777201);
  else
    Controls::TControl::SetColor(this->pPQ72, 0xFFFF);
  Controls::TControl::GetText(this->pPQ02);
  ExceptionList = v64[5];
  Controls::TControl::GetText(this->pPQ01);
  System::__linkproc__ LStrCmp(ExceptionList, v64[4]);
  if ( _ZF )
    Controls::TControl::SetColor(this->pPQ02, -16777201);
  else
    Controls::TControl::SetColor(this->pPQ02, 0xFFFF);
  Controls::TControl::GetText(this->pPR72);
  ExceptionList = v64[3];
  Controls::TControl::GetText(this->pPR71);
  System::__linkproc__ LStrCmp(ExceptionList, v64[2]);
  if ( _ZF )
    Controls::TControl::SetColor(this->pPR72, -16777201);
  else
    Controls::TControl::SetColor(this->pPR72, 0xFFFF);
  Controls::TControl::GetText(this->pPR02);
  ExceptionList = v64[1];
  Controls::TControl::GetText(this->pPR01);
  System::__linkproc__ LStrCmp(ExceptionList, v64[0]);
  if ( _ZF )
    Controls::TControl::SetColor(this->pPR02, -16777201);
  else
    Controls::TControl::SetColor(this->pPR02, 0xFFFF);
  switch ( v100 )
  {
    case 0u:
      sub_46F840(v107, 8, &v63, v57, v56, v55);
      Controls::TControl::SetText(this->pPQ2, v63);
      Controls::TControl::SetColor(this->pPQ2, 0xFFFF);
      break;
    case 2u:
      sub_46F840(v107, 8, &v62, v57, v56, v55);
      v49 = v96;
      Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * v96 + 1624), v62);
      Controls::TControl::SetColor(*(_DWORD *)(this + 4 * v49 + 1624), 0xFFFF);
      break;
    case 3u:
      sub_46F840(v107, 8, &v61, v57, v56, v55);
      v50 = v96;
      Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * v96 + 1624), v61);
      Controls::TControl::SetColor(*(_DWORD *)(this + 4 * v50 + 1624), 0xFFFF);
      break;
    case 4u:
    case 6u:
      sub_46F840(v107, 8, &v60, v57, v56, v55);
      v51 = v96;
      Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * v96 + 1624), v60);
      Controls::TControl::SetColor(*(_DWORD *)(this + 4 * v51 + 1624), 0xFFFF);
      sub_46F840(v104, 8, &v59, v57, v56, v55);
      Controls::TControl::SetText(this->pPQ2, v59);
      Controls::TControl::SetColor(this->pPQ2, 0xFFFF);
      break;
    case 5u:
    case 7u:
      sub_46F840(v107, 8, &v58, v57, v56, v55);
      v52 = v96;
      Controls::TControl::SetText(*(Controls::TControl **)(this + 4 * v96 + 1624), v58);
      Controls::TControl::SetColor(*(_DWORD *)(this + 4 * v52 + 1624), 0xFFFF);
      break;
    default:
      break;
  }
  *(_BYTE *)(this + 1554) = 1;
  __writefsdword(0, (unsigned int)v55);
  v57 = &loc_481DA1;
  System::__linkproc__ LStrArrayClr(&v58, 6);
  System::__linkproc__ LStrArrayClr(v64, 8);
  System::__linkproc__ LStrArrayClr(&v65, 9);
  System::__linkproc__ LStrArrayClr(v74, 9);
  System::__linkproc__ LStrClr(&v75);
  System::__linkproc__ LStrArrayClr(v76, 6);
  System::__linkproc__ LStrClr(&v77);
  System::__linkproc__ LStrClr(&v78);
  System::__linkproc__ LStrArrayClr(&v79, 10);
  System::__linkproc__ LStrArrayClr(&v89, 3);
  return System::__linkproc__ LStrArrayClr(&v91, 3);
}
```

## `MenuCutClick` — `TFormPerforator000001` @ `0x481e10`

- Привязан: `FormPerforator000001/MainMenu1/N6/MenuCut` (TMenuItem) → `OnClick` — Caption: `&Вырезать`; ShortCut: `Ctrl+X`; Hint: `Вырезать выделенную часть микропрограммы в буфер`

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
  v5[1] = (unsigned int)&loc_481E9E;
  v5[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v5);
  v2 = *((Controls::TControl **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_4726CC(v2);
    sub_473A54(*((_DWORD *)this + 190), *((_DWORD *)this + 422), &v7);
    sub_482EE8((int)this, v7);
  }
  v3 = *((Stdctrls::TCustomEdit **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v3, cls_StdCtrls_TEdit) )
  {
    Stdctrls::TCustomEdit::CutToClipboard(v3);
    CheckEdit1((int)this);
  }
  __writefsdword(0, v5[0]);
  v6 = (int *)&loc_481EA5;
  return System::__linkproc__ LStrClr(&v7);
}
```

## `MenuCopyClick` — `TFormPerforator000001` @ `0x481eac`

- Привязан: `FormPerforator000001/MainMenu1/N6/MenuCopy` (TMenuItem) → `OnClick` — Caption: `&Копировать`; ShortCut: `Ctrl+C`; Hint: `Копировать выделенную часть микропрограммы  в буфер`

```c
int __fastcall MenuCopyClick(Controls::TWinControl *this)
{
  int v2; // esi
  Stdctrls::TCustomEdit *v3; // esi
  int result; // eax

  v2 = *((_DWORD *)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
    sub_472468(v2);
  v3 = *((Stdctrls::TCustomEdit **)this + 136);
  result = System::__linkproc__ IsClass(v3, cls_StdCtrls_TEdit);
  if ( (_BYTE)result )
  {
    Stdctrls::TCustomEdit::CopyToClipboard(v3);
    return CheckEdit1((int)this);
  }
  return result;
}
```

## `MenuPasteClick` — `TFormPerforator000001` @ `0x481ef8`

- Привязан: `FormPerforator000001/MainMenu1/N6/MenuPaste` (TMenuItem) → `OnClick` — Caption: `Вст&авить`; ShortCut: `Ctrl+V`; Hint: `Вставить фрагмент микропрограммы из буфера`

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
  v6[1] = (unsigned int)&loc_481F95;
  v6[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v6);
  v2 = *((Controls::TControl **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_4726E0(v2);
    v3 = sub_4735B8(*((_DWORD *)this + 190));
    *((_DWORD *)this + 422) = v3;
    sub_473A54(*((_DWORD *)this + 190), v3, &v8);
    sub_482EE8((int)this, v8);
  }
  v4 = *((Stdctrls::TCustomEdit **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v4, cls_StdCtrls_TEdit) )
  {
    Stdctrls::TCustomEdit::PasteFromClipboard(v4);
    CheckEdit1((int)this);
  }
  __writefsdword(0, v6[0]);
  v7 = (int *)&loc_481F9C;
  return System::__linkproc__ LStrClr(&v8);
}
```

## `MenuClearClick` — `TFormPerforator000001` @ `0x481fa4`

- Привязан: `FormPerforator000001/MainMenu1/N6/MenuClear` (TMenuItem) → `OnClick` — Caption: `&Очистить`; ShortCut: `Delete`; Hint: `Обнулить выделенную часть микропрограммы`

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
  v4[1] = (unsigned int)&loc_482059;
  v4[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v4);
  v2 = *((Controls::TControl **)this + 136);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_471FE4(v2);
    sub_473A54(*((_DWORD *)this + 190), *((_DWORD *)this + 422), &v6);
    sub_482EE8((int)this, v6);
  }
  if ( (unsigned __int8)System::__linkproc__ IsClass(*((_DWORD *)this + 136), cls_StdCtrls_TEdit) )
  {
    if ( !(*(int (__fastcall **)(_DWORD))(**((_DWORD **)this + 346) + 204))(*((_DWORD *)this + 346)) )
      (*(void (__fastcall **)(_DWORD, int))(**((_DWORD **)this + 346) + 216))(*((_DWORD *)this + 346), 1);
    Stdctrls::TCustomEdit::ClearSelection(*((Stdctrls::TCustomEdit **)this + 136));
    CheckEdit1((int)this);
  }
  __writefsdword(0, v4[0]);
  v5 = (int *)&loc_482060;
  return System::__linkproc__ LStrClr(&v6);
}
```

## `MenuDelLineClick` — `TFormPerforator000001` @ `0x482068`

- Привязан: `FormPerforator000001/MainMenu1/N6/MenuDelLine` (TMenuItem) → `OnClick` — Caption: `&Удалить строку`; ShortCut: `Ctrl+Y`; Hint: `Удалить текущую микрокоманду`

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
  v4[1] = (unsigned int)&loc_4820D1;
  v4[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v4);
  v2 = (Controls::TControl *)this[136];
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_4729C8(v2);
    sub_473A54(this[190], this[422], &v6);
    sub_482EE8((int)this, v6);
  }
  __writefsdword(0, v4[0]);
  v5 = (int *)&loc_4820D8;
  return System::__linkproc__ LStrClr(&v6);
}
```

## `MenuInsLineClick` — `TFormPerforator000001` @ `0x4820e0`

- Привязан: `FormPerforator000001/MainMenu1/N6/MenuInsLine` (TMenuItem) → `OnClick` — Caption: `Вставить &пустую строку`; ShortCut: `Ctrl+Enter`; Hint: `Вставить пустую микрокоманду на место текущей`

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
  v4[1] = (unsigned int)&loc_482149;
  v4[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v4);
  v2 = (Controls::TControl *)this[136];
  if ( (unsigned __int8)System::__linkproc__ IsClass(v2, cls_Newmemo_TMKMemo) )
  {
    sub_473190(v2);
    sub_473A54(this[190], this[422], &v6);
    sub_482EE8((int)this, v6);
  }
  __writefsdword(0, v4[0]);
  v5 = (int *)&loc_482150;
  return System::__linkproc__ LStrClr(&v6);
}
```

## `MenuSetBreakpointClick` — `TFormPerforator000001` @ `0x482158`

- Привязан: `FormPerforator000001/MainMenu1/N12/MenuSetBreakpoint` (TMenuItem) → `OnClick` — Caption: `&Точка останова`; ShortCut: `Ctrl+F8`; Hint: `Задать точку останова`
- Компоненты: `MKMemo1`

```c
int __fastcall MenuSetBreakpointClick(int this)
{
  return sub_473798(this->MKMemo1);
}
```

## `MenuExecMPClick` — `TFormPerforator000001` @ `0x482164`

- Привязан: `FormPerforator000001/MainMenu1/N12/MenuExecMP` (TMenuItem) → `OnClick` — Caption: `Микро&программу`; ShortCut: `Ctrl+F9`; Hint: `Выполнить микропрограмму`
- Компоненты: `MKMemo1`, `MenuOpen`, `MenuSave`, `MenuReport`, `MenuSaveAs`, `MenuExecMKAndStep`, `MenuExecMkAndStop`, `MenuExecMP`, `MenuSetBreakpoint`, `MenuReset`, `N6`, `N9`, `N15`, `MenuProgramReset`, `PopupCopy`, `PopupCut`, `PopupClear`, `PopupPaste`, `SBPause`, `SBOpen`, `SBCopy`, `SBSave`, `SBPaste`, `SBCut`, `SBClear`, `SBPlay`, `SBStep`, `SBStop`, `SpeedButton1`, `StatusBar1`, `Timer1`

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
  Menus::TMenuItem::SetEnabled(this->MenuExecMkAndStop, 0);
  Menus::TMenuItem::SetEnabled(this->MenuExecMP, 0);
  Menus::TMenuItem::SetEnabled(this->MenuSetBreakpoint, 0);
  Menus::TMenuItem::SetEnabled(this->MenuReset, 0);
  Menus::TMenuItem::SetEnabled(this->N6, 0);
  Menus::TMenuItem::SetEnabled(this->N9, 0);
  Menus::TMenuItem::SetEnabled(this->N15, 0);
  Menus::TMenuItem::SetEnabled(this->MenuProgramReset, 1);
  Menus::TMenuItem::SetEnabled(this->PopupCopy, 0);
  Menus::TMenuItem::SetEnabled(this->PopupCut, 0);
  Menus::TMenuItem::SetEnabled(this->PopupClear, 0);
  Menus::TMenuItem::SetEnabled(this->PopupPaste, 0);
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
  v3 = (Classes::TCollectionItem *)sub_439110(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 1);
  unknown_libname_627(v3);
  *(_BYTE *)(this + 1554) = 1;
  LOBYTE(v4) = 1;
  return unknown_libname_547(this->Timer1, v4);
}
```

## `Timer1Timer` — `TFormPerforator000001` @ `0x48233c`

- Привязан: `FormPerforator000001/Timer1` (TTimer) → `OnTimer`

```c
unsigned int __fastcall Timer1Timer(unsigned int result, int a2)
{
  int v2; // ebx
  bool v3; // cf

  v2 = result;
  if ( *(_BYTE *)(result + 1554) )
  {
    MenuExecMKAndStepClick(result, a2);
    result = sub_4735B8(*(_DWORD *)(v2 + 760));
    v3 = result < 0xFF;
    if ( result <= 0xFF )
      v3 = _bittest((const signed __int32 *)(*(_DWORD *)(v2 + 760) + 2188), result);
    if ( v3 )
      return MenuProgramResetClick(v2);
  }
  return result;
}
```

## `MenuProgramResetClick` — `TFormPerforator000001` @ `0x482384`

- Привязан: `FormPerforator000001/MainMenu1/N12/MenuProgramReset` (TMenuItem) → `OnClick` — Caption: `&Остановку выполнения`; ShortCut: `Ctrl+F2`; Hint: `Остановить выполнение микропрограммы`
- Компоненты: `MenuOpen`, `MenuSave`, `MenuReport`, `MenuSaveAs`, `MenuExecMKAndStep`, `MenuExecMkAndStop`, `MenuExecMP`, `MenuSetBreakpoint`, `MenuReset`, `N6`, `N9`, `N15`, `PopupClear`, `MenuProgramReset`, `SBPause`, `SBOpen`, `SBSave`, `SBClear`, `SBPlay`, `SBStep`, `SBStop`, `SpeedButton1`, `Timer1`, `StatusBar1`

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
  int v9; // esi
  Classes::TCollectionItem *v10; // eax

  Menus::TMenuItem::SetEnabled(this->MenuOpen, 1);
  Menus::TMenuItem::SetEnabled(this->MenuSave, 1);
  Menus::TMenuItem::SetEnabled(this->MenuReport, 1);
  Menus::TMenuItem::SetEnabled(this->MenuSaveAs, 1);
  Menus::TMenuItem::SetEnabled(this->MenuExecMKAndStep, 1);
  Menus::TMenuItem::SetEnabled(this->MenuExecMkAndStop, 1);
  Menus::TMenuItem::SetEnabled(this->MenuExecMP, 1);
  Menus::TMenuItem::SetEnabled(this->MenuSetBreakpoint, 1);
  Menus::TMenuItem::SetEnabled(this->MenuReset, 1);
  Menus::TMenuItem::SetEnabled(this->N6, 1);
  Menus::TMenuItem::SetEnabled(this->N9, 1);
  Menus::TMenuItem::SetEnabled(this->N15, 1);
  Menus::TMenuItem::SetEnabled(this->PopupClear, 1);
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
  v9 = *(_DWORD *)(this + 544);
  if ( (unsigned __int8)System::__linkproc__ IsClass(v9, cls_Newmemo_TMKMemo) )
    sub_473910(v9);
  unknown_libname_547(this->Timer1, 0);
  v10 = (Classes::TCollectionItem *)sub_439110(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 1);
  return unknown_libname_627(v10);
}
```

## `MenuHiSpeedClick` — `TFormPerforator000001` @ `0x482514`

- Привязан: `FormPerforator000001/MainMenu1/N3/MenuHiSpeed` (TMenuItem) → `OnClick` — Caption: `&Высокая`; Hint: `Высокая скорость выполнения`
- Компоненты: `StatusBar1`, `Timer1`

```c
int __fastcall MenuHiSpeedClick(int this, int a2)
{
  Menus::TMenuItem *v3; // eax
  Classes::TCollectionItem *v4; // eax

  v3 = (Menus::TMenuItem *)System::__linkproc__ AsClass(a2, cls_Menus_TMenuItem);
  Menus::TMenuItem::SetChecked(v3, 1);
  v4 = (Classes::TCollectionItem *)sub_439110(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 2);
  unknown_libname_627(v4);
  return unknown_libname_548(this->Timer1, 100);
}
```

## `MenuMedSpeedClick` — `TFormPerforator000001` @ `0x482578`

- Привязан: `FormPerforator000001/MainMenu1/N3/MenuMedSpeed` (TMenuItem) → `OnClick` — Caption: `&Средняя`; Hint: `Средняя скорость выполнения`
- Компоненты: `StatusBar1`, `Timer1`

```c
int __fastcall MenuMedSpeedClick(int this, int a2)
{
  Menus::TMenuItem *v3; // eax
  Classes::TCollectionItem *v4; // eax

  v3 = (Menus::TMenuItem *)System::__linkproc__ AsClass(a2, cls_Menus_TMenuItem);
  Menus::TMenuItem::SetChecked(v3, 1);
  v4 = (Classes::TCollectionItem *)sub_439110(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 2);
  unknown_libname_627(v4);
  return unknown_libname_548(this->Timer1, 500);
}
```

## `MenuLoSpeedClick` — `TFormPerforator000001` @ `0x4825dc`

- Привязан: `FormPerforator000001/MainMenu1/N3/MenuLoSpeed` (TMenuItem) → `OnClick` — Caption: `&Низкая`; Hint: `Низкая скорость выполнения`
- Компоненты: `StatusBar1`, `Timer1`

```c
int __fastcall MenuLoSpeedClick(int this, int a2)
{
  Menus::TMenuItem *v3; // eax
  Classes::TCollectionItem *v4; // eax

  v3 = (Menus::TMenuItem *)System::__linkproc__ AsClass(a2, cls_Menus_TMenuItem);
  Menus::TMenuItem::SetChecked(v3, 1);
  v4 = (Classes::TCollectionItem *)sub_439110(*(Webcomp::TWebComponentList **)(this->StatusBar1 + 520), 2);
  unknown_libname_627(v4);
  return unknown_libname_548(this->Timer1, 1000);
}
```

## `SBOpenClick` — `TFormPerforator000001` @ `0x482640`

- Привязан: `FormPerforator000001/SBOpen` (TSpeedButton) → `OnClick` — Hint: `Открыть файл с микропрограммой|Чтение микропрограммы из файла в окно редактирования`

```c
// attributes: thunk
int __usercall SBOpenClick@<eax>(Stdctrls::TCustomEdit **this@<eax>, int a2@<ebx>, int a3@<esi>)
{
  return MenuOpenClick(this, a2, a3);
}
```

## `SBSaveClick` — `TFormPerforator000001` @ `0x482648`

- Привязан: `FormPerforator000001/SBSave` (TSpeedButton) → `OnClick` — Hint: `Сохранить микропрограмму|Записать микропрограмму из окна редактирования в файл`

```c
// attributes: thunk
int __fastcall SBSaveClick(Controls::TControl *this, int a2)
{
  return MenuSaveClick(this, a2);
}
```

## `SBCopyClick` — `TFormPerforator000001` @ `0x482650`

- Привязан: `FormPerforator000001/SBCopy` (TSpeedButton) → `OnClick` — Hint: `Копировать в буфер|Копировать выделенной части микропрограммы в буфер`

```c
// attributes: thunk
int __fastcall SBCopyClick(Controls::TWinControl *this)
{
  return MenuCopyClick(this);
}
```

## `SBPasteClick` — `TFormPerforator000001` @ `0x482658`

- Привязан: `FormPerforator000001/SBPaste` (TSpeedButton) → `OnClick` — Hint: `Вставить из буфера|Вставка части микропрограммы из буфера в текущую позицию`

```c
// attributes: thunk
int __fastcall SBPasteClick(Controls::TWinControl *this)
{
  return MenuPasteClick(this);
}
```

## `SBCutClick` — `TFormPerforator000001` @ `0x482660`

- Привязан: `FormPerforator000001/SBCut` (TSpeedButton) → `OnClick` — Hint: `Вырезать в буфер|Вырезать выделенную часть микропрограммы в буфер`

```c
// attributes: thunk
int __fastcall SBCutClick(Controls::TWinControl *this)
{
  return MenuCutClick(this);
}
```

## `SBClearClick` — `TFormPerforator000001` @ `0x482668`

- Привязан: `FormPerforator000001/SBClear` (TSpeedButton) → `OnClick` — Hint: `Очистить выделенное|Обнулить выделенную часть микропрограммы`

```c
// attributes: thunk
int __fastcall SBClearClick(Controls::TWinControl *this)
{
  return MenuClearClick(this);
}
```

## `SBPlayClick` — `TFormPerforator000001` @ `0x482670`

- Привязан: `FormPerforator000001/SBPlay` (TSpeedButton) → `OnClick` — Hint: `Выполнить микропрограмму`

```c
// attributes: thunk
int __fastcall SBPlayClick(int this)
{
  return MenuExecMPClick(this);
}
```

## `SBStepClick` — `TFormPerforator000001` @ `0x482678`

- Привязан: `FormPerforator000001/SBStep` (TSpeedButton) → `OnClick` — Hint: `Выполнить микрокоманду|Выполнить микрокоманду с автоматическим переходом к следующей`

```c
// attributes: thunk
int __fastcall SBStepClick(int this)
{
  return MenuExecMKAndStepClick(this);
}
```

## `SBPauseClick` — `TFormPerforator000001` @ `0x482680`

- Привязан: `FormPerforator000001/SBPause` (TSpeedButton) → `OnClick` — Hint: `Остановить выполнение микропрограммы`

```c
// attributes: thunk
int __fastcall SBPauseClick(int this)
{
  return MenuProgramResetClick(this);
}
```

## `SBStopClick` — `TFormPerforator000001` @ `0x482688`

- Привязан: `FormPerforator000001/SBStop` (TSpeedButton) → `OnClick` — Hint: `Выполнить микрокоманду без перехода к следующей|Выполнить микрокоманду без автоматического перехода к следующей`

```c
// attributes: thunk
int __fastcall SBStopClick(int this, int a2)
{
  return Model(this, a2);
}
```

## `MKMemo1DblClick` — `TFormPerforator000001` @ `0x482690`

- Привязан: `FormPerforator000001/MKMemo1` (TMKMemo) → `OnDblClick` — Hint: `Щелкните здесь два раза|Микропрограмма АЛУ`

```c
Controls::TControl *__fastcall MKMemo1DblClick(Controls::TControl *result)
{
  if ( !*(_BYTE *)(*((_DWORD *)result + 324) + 64) )
  {
    if ( *(_BYTE *)(*((_DWORD *)result + 221) + 87) )
      return (Controls::TControl *)MenuEnterMKClick(result);
    else
      return (Controls::TControl *)MenuExecMKClick((Controls::TWinControl **)result);
  }
  return result;
}
```

## `SwitchModeClick` — `TFormPerforator000001` @ `0x4826b8`

- Привязан: `FormPerforator000001/MainMenu1/N9/SwitchMode` (TMenuItem) → `OnClick` — Caption: `&Переключить`; ShortCut: `Ctrl+Tab`

```c
// attributes: thunk
Controls::TControl *__fastcall SwitchModeClick(Controls::TControl *this)
{
  return MKMemo1DblClick(this);
}
```

## `FormResize` — `TFormPerforator000001` @ `0x4826c0`

- Привязан: `FormPerforator000001` (TFormPerforator000001) → `OnResize` — Caption: `Имитатор операционного устройства`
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
    v3 = sub_46F6F4(20, ClientHeight - 412);
    sub_46FF2C(*this->MKMemo1, v3);
  }
  else
  {
    v4 = Controls::TControl::GetClientHeight((Controls::TControl *)this);
    sub_46FF2C(*this->MKMemo1, v4 - 130);
  }
  Controls::TControl::SetTop(*this->Edit1, *((_DWORD *)*this->MKMemo1 + 19) + *((_DWORD *)*this->MKMemo1 + 17));
  Controls::TControl::SetTop(*this->pHelp, *((_DWORD *)*this->Edit1 + 19) + *((_DWORD *)*this->Edit1 + 17));
  return Controls::TControl::SetTop(*this->Panel1, *((_DWORD *)*this->pHelp + 19) + *((_DWORD *)*this->pHelp + 17));
}
```

## `MenuReportClick` — `TFormPerforator000001` @ `0x48275c`

- Привязан: `FormPerforator000001/MainMenu1/N1/MenuReport` (TMenuItem) → `OnClick` — Caption: `Создать отчет по ЛР...`; Hint: `создать отчет по лабораторной работе`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int MenuReportClick()
{
  return Action1Execute(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
}
```

## `PopupCutClick` — `TFormPerforator000001` @ `0x48287c`

- Привязан: `FormPerforator000001/PopupMenu1/PopupCut` (TMenuItem) → `OnClick` — Caption: `&Вырезать`

```c
// attributes: thunk
int __fastcall PopupCutClick(Controls::TWinControl *this)
{
  return MenuCutClick(this);
}
```

## `PopupCopyClick` — `TFormPerforator000001` @ `0x482884`

- Привязан: `FormPerforator000001/PopupMenu1/PopupCopy` (TMenuItem) → `OnClick` — Caption: `&Копировать`

```c
// attributes: thunk
int __fastcall PopupCopyClick(Controls::TWinControl *this)
{
  return MenuCopyClick(this);
}
```

## `PopupPasteClick` — `TFormPerforator000001` @ `0x48288c`

- Привязан: `FormPerforator000001/PopupMenu1/PopupPaste` (TMenuItem) → `OnClick` — Caption: `Вст&авить`

```c
// attributes: thunk
int __fastcall PopupPasteClick(Controls::TWinControl *this)
{
  return MenuPasteClick(this);
}
```

## `PopupClearClick` — `TFormPerforator000001` @ `0x482894`

- Привязан: `FormPerforator000001/PopupMenu1/PopupClear` (TMenuItem) → `OnClick` — Caption: `&Очистить`

```c
// attributes: thunk
int __fastcall PopupClearClick(Controls::TWinControl *this)
{
  return MenuClearClick(this);
}
```

## `CheckEdit1` — `TFormPerforator000001` @ `0x48289c`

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
    v6 = (Clipbrd::TClipboard *)sub_4322D4(v4);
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
    return Menus::TMenuItem::SetEnabled(v1[314], 1);
  }
  return this;
}
```

## `Edit1Enter` — `TFormPerforator000001` @ `0x482940`

- Привязан: `FormPerforator000001/Edit1` (TEdit) → `OnEnter` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1Enter(Controls::TWinControl *this)
{
  int v2; // eax

  v2 = sub_4735B8(*((_DWORD *)this + 190));
  *((_DWORD *)this + 384) = v2;
  *((_DWORD *)this + 422) = v2;
  *((_DWORD *)this + 385) = *((_DWORD *)this + 384);
  sub_473A18(*((Controls::TWinControl **)this + 190));
  CheckEdit1((int)this);
  Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 316), 0);
  return Menus::TMenuItem::SetEnabled(*((Menus::TMenuItem **)this + 317), 0);
}
```

## `Edit1KeyUp` — `TFormPerforator000001` @ `0x4829a0`

- Привязан: `FormPerforator000001/Edit1` (TEdit) → `OnKeyUp` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1KeyUp(int this, int a2, int a3, int a4)
{
  return CheckEdit1(this);
}
```

## `Edit1MouseDown` — `TFormPerforator000001` @ `0x4829ac`

- Привязан: `FormPerforator000001/Edit1` (TEdit) → `OnMouseDown` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1MouseDown(int this, int a2, int a3, int a4, int a5, int a6)
{
  return CheckEdit1(this);
}
```

## `Edit1MouseUp` — `TFormPerforator000001` @ `0x4829b8`

- Привязан: `FormPerforator000001/Edit1` (TEdit) → `OnMouseUp` — Hint: `Комментарии к микрокоманде`

```c
int __fastcall Edit1MouseUp(int this, int a2, int a3, int a4, int a5, int a6)
{
  return CheckEdit1(this);
}
```

## `Edit1KeyDown` — `TFormPerforator000001` @ `0x482b10`

- Привязан: `FormPerforator000001/Edit1` (TEdit) → `OnKeyDown` — Hint: `Комментарии к микрокоманде`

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
  v15[1] = (unsigned int)&loc_482E31;
  v15[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v15);
  switch ( *a2 )
  {
    case '!':
      *a2 = 0;
      Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1384));
      sub_473AAC(*(_DWORD *)(v25 + 760), *(_DWORD *)(v25 + 1536), v22);
      if ( (a5 & 4) != 0 )
      {
        *(_DWORD *)(v25 + 1536) = 0;
      }
      else
      {
        v8 = sub_46F6F4(0, *(_DWORD *)(v25 + 1536) - *(__int16 *)(*(_DWORD *)(v25 + 760) + 2228));
        *(_DWORD *)(v25 + 1536) = v8;
        v13 = -*(__int16 *)(*(_DWORD *)(v25 + 760) + 2228);
        Handle = (HWND)Controls::TWinControl::GetHandle(*(Controls::TWinControl **)(v25 + 760));
        SendMessageA(Handle, 0xB6u, 0, v13);
      }
      goto LABEL_9;
    case '"':
      *a2 = 0;
      Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1384));
      sub_473AAC(*(_DWORD *)(v25 + 760), *(_DWORD *)(v25 + 1536), v21);
      if ( (a5 & 4) != 0 )
      {
        *(_DWORD *)(v25 + 1536) = *(_DWORD *)(*(_DWORD *)(v25 + 760) + 2220) - 1;
      }
      else
      {
        v10 = sub_46F6EC(
                *(_DWORD *)(*(_DWORD *)(v25 + 760) + 2220) - 1,
                *(__int16 *)(*(_DWORD *)(v25 + 760) + 2228) + *(_DWORD *)(v25 + 1536));
        *(_DWORD *)(v25 + 1536) = v10;
        v14 = *(__int16 *)(*(_DWORD *)(v25 + 760) + 2228);
        v11 = (HWND)Controls::TWinControl::GetHandle(*(Controls::TWinControl **)(v25 + 760));
        SendMessageA(v11, 0xB6u, 0, v14);
      }
LABEL_9:
      sub_482A68(&savedregs);
      break;
    case '#':
      if ( (a5 & 4) != 0 )
      {
        *a2 = 0;
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1384));
        sub_473AAC(*(_DWORD *)(v25 + 760), *(_DWORD *)(v25 + 1536), v19);
        *(_DWORD *)(v25 + 1536) = *(_DWORD *)(*(_DWORD *)(v25 + 760) + 2220) - 1;
        sub_482A68(&savedregs);
      }
      break;
    case '$':
      if ( (a5 & 4) != 0 )
      {
        *a2 = 0;
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1384));
        sub_473AAC(*(_DWORD *)(v25 + 760), *(_DWORD *)(v25 + 1536), v20);
        *(_DWORD *)(v25 + 1536) = 0;
        sub_482A68(&savedregs);
      }
      break;
    case '&':
      *a2 = 0;
      v5 = *(_DWORD *)(v25 + 1536);
      if ( v5 > 0 )
      {
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1384));
        sub_473AAC(*(_DWORD *)(v25 + 760), v5, v24);
        --*(_DWORD *)(v25 + 1536);
        sub_482A68(&savedregs);
      }
      break;
    case '(':
      *a2 = 0;
      v6 = *(_DWORD *)(v25 + 1536);
      v7 = *(_DWORD *)(v25 + 760);
      if ( v6 < *(_DWORD *)(v7 + 2220) - 1 )
      {
        Controls::TControl::GetText(*(Controls::TControl **)(v25 + 1384));
        sub_473AAC(v7, v6, v23);
        ++*(_DWORD *)(v25 + 1536);
        sub_482A68(&savedregs);
      }
      break;
    default:
      break;
  }
  __writefsdword(0, v15[0]);
  v16 = (int *)&loc_482E38;
  return System::__linkproc__ LStrArrayClr(&v19, 6);
}
```

## `Edit1Exit` — `TFormPerforator000001` @ `0x482e40`

- Привязан: `FormPerforator000001/Edit1` (TEdit) → `OnExit` — Hint: `Комментарии к микрокоманде`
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
  v3[1] = (unsigned int)&loc_482EDC;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->Edit1);
  sub_473AAC(this->MKMemo1, *(_DWORD *)(this + 1536), v6);
  sub_473A54(this->MKMemo1, *(_DWORD *)(this + 1540), &v5);
  sub_482EE8(this, v5);
  *(_DWORD *)(this + 1688) = *(_DWORD *)(this + 1540);
  Menus::TMenuItem::SetEnabled(this->MenuDelLine, 1);
  Menus::TMenuItem::SetEnabled(this->MenuInsLine, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_482EE3;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `HeaderControl2MouseDown` — `TFormPerforator000001` @ `0x482ffc`

- Привязан: `FormPerforator000001/HeaderControl2` (THeaderControl) → `OnMouseDown`
- Компоненты: `HeaderControl2`, `HeaderControl1`, `Panel7`, `ListBox1`, `MaskEdit1`, `UpDown1`, `ListBox2`, `L1`, `L11`, `Label61`, `RGd19`, `Label62`, `Rgd20`, `Label63`, `Rgd21`, `Label64`, `Rgd22`, `Label65`, `Rgd23`, `Label66`, `Rgd24`, `Label67`, `Rgd25`, `Label68`, `Rgd26`, `Label81`, `RGd38`, `Label82`, `RGd39`, `Label83`, `RGd40`, `Label84`, `RGd41`, `Label85`, `RGd42`, `Label86`, `RGd43`, `Label87`, `RGd44`, `Label88`, `RGd45`
- Строки:
  - `  Микрокод  Источник`
  - `I2  I1 I0   код    R   S`
  - ` 0   0   0     0     A    Q`
  - ` 0   0   1     1     A    B`
  - ` 0   1   0     2     0    Q`
  - ` 0   1   1     3     0    B`
  - ` 1   0   0     4     0    A`
  - ` 1   0   1     5     D    A`
  - ` 1   1   0     6     D    Q`
  - ` 1   1   1     7     D    0`
  - `  Микрокод  Операция`
  - `I5  I4 I3   код      Алу`
  - ` 0   0   0     0     R+S+C0`
  - ` 0   0   1     1     S-R-1+C0`
  - ` 0   1   0     2     R-S-1+C0`
  - ` 0   1   1     3     R or S`
  - ` 1   0   0     4     R and S`
  - ` 1   0   1     5     ^R and S`
  - ` 1   1   0     6     R xor S`
  - ` 1   1   1     7     ^(R xor S)`
  - `  Микрокод              РЗУ                     PQ              Вых.    СДА              CP`
  - `I8   I7  I6  код сдвиг  загрузка   сдвиг   загрузка   Y   PR0   PR7   PQ0   PQ7`
  - ` 0   0   0     0     х             нет         нет         F->Q        F    x        x         x          x`
  - ` 0   0   1     1     х             нет         х             нет          F    x        x         x          x`
  - ` 0   1   0     2     нет         F->B       х             нет          A    x        x         x          x`
  - ` 0   1   1     3     нет         F->B       х             нет          F    x         x         x         x`
  - ` 1   0   0     4     вправо   F/2->B   вправо   Q/2->Q   F    F0       вход   Q0      вход`
  - ` 1   0   1     5     вправо   F/2->B   х             нет          F    F0       вход   Q0      x`
  - ` 1   1   0     6     влево     2F->B     влево     2Q->B     F    вход   F7       вход   Q7`
  - ` 1   1   1     7     влево     2F->B     х             нет          F    вход   F7       x         Q7`
  - `  Ввведите данные`
  - `  от 0 да 255`
  - `  Регистры`
  - ` 0`
  - ` 1`
  - ` 2`
  - ` 3`
  - ` 4`
  - ` 5`
  - ` 6`
  - ` 7`
  - ` 8`
  - ` 9`
  - ` 10`
  - ` 11`
  - ` 12`
  - ` 13`
  - ` 14`
  - ` 15`
  - `Необходимо выполнить инициализацию регистров`
  - `Внимание`
  - `  Микрокод                 Вид сдвига`
  - `I8 I7 SC1 SC0  `
  - `  0    .     .     .     сдвига нет`
  - `  1   0    0    0     логический вправо`
  - `  1   0    0    1     циклический вправо`
  - `  1   0    1    0     циклический двойного слова вправо`
  - `  1   0    1    1     арифметический двойного слова вправо`
  - `  1   1    0    0     логический влево`
  - `  1   1    0    1     циклический влево`
  - `  1   1    1    0     циклический двойного слова влево`
  - `  1   1    1    1     арифметический двойного слова влево`
  - `0`
  - `1`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall HeaderControl2MouseDown(int this, __int32 a2, __int32 a3, int a4, int a5, int a6)
{
  int v7; // edi
  int v8; // edi
  _DWORD *v9; // eax
  Controls::TControl *v10; // edi
  int ItemHeight; // eax
  int v12; // eax
  int v14; // [esp-10h] [ebp-ACh]
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-Ch] [ebp-A8h] BYREF
  void *v16; // [esp-8h] [ebp-A4h]
  int *v17; // [esp-4h] [ebp-A0h]
  int v18; // [esp+Ch] [ebp-90h] BYREF
  int v19; // [esp+10h] [ebp-8Ch] BYREF
  int v20; // [esp+14h] [ebp-88h] BYREF
  int v21; // [esp+18h] [ebp-84h] BYREF
  int v22; // [esp+1Ch] [ebp-80h] BYREF
  int v23; // [esp+20h] [ebp-7Ch] BYREF
  int v24; // [esp+24h] [ebp-78h] BYREF
  int v25; // [esp+28h] [ebp-74h] BYREF
  int v26; // [esp+2Ch] [ebp-70h] BYREF
  int v27; // [esp+30h] [ebp-6Ch] BYREF
  int v28; // [esp+34h] [ebp-68h] BYREF
  int v29; // [esp+38h] [ebp-64h] BYREF
  int v30; // [esp+3Ch] [ebp-60h] BYREF
  int v31; // [esp+40h] [ebp-5Ch] BYREF
  int v32; // [esp+44h] [ebp-58h] BYREF
  int v33; // [esp+48h] [ebp-54h] BYREF
  int v34; // [esp+4Ch] [ebp-50h] BYREF
  int v35; // [esp+50h] [ebp-4Ch] BYREF
  int v36; // [esp+54h] [ebp-48h] BYREF
  int v37; // [esp+58h] [ebp-44h] BYREF
  int v38; // [esp+5Ch] [ebp-40h] BYREF
  int v39; // [esp+60h] [ebp-3Ch] BYREF
  int v40; // [esp+64h] [ebp-38h] BYREF
  int v41; // [esp+68h] [ebp-34h] BYREF
  int v42; // [esp+6Ch] [ebp-30h] BYREF
  int v43; // [esp+70h] [ebp-2Ch] BYREF
  int v44; // [esp+74h] [ebp-28h] BYREF
  int v45; // [esp+78h] [ebp-24h] BYREF
  int v46; // [esp+7Ch] [ebp-20h] BYREF
  int v47; // [esp+80h] [ebp-1Ch] BYREF
  int v48; // [esp+84h] [ebp-18h] BYREF
  int v49; // [esp+88h] [ebp-14h] BYREF
  int v50; // [esp+8Ch] [ebp-10h]
  int v51; // [esp+90h] [ebp-Ch]
  _BYTE v52[4]; // [esp+94h] [ebp-8h] BYREF
  __int32 v53; // [esp+98h] [ebp-4h] BYREF
  int savedregs; // [esp+9Ch] [ebp+0h] BYREF

  _InterlockedExchange(&v53, a3);
  v53 = a2;
  v17 = &savedregs;
  v16 = &loc_483E3F;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  v7 = *(_DWORD *)(this->HeaderControl2 + 12);
  v50 = *(_DWORD *)(this->HeaderControl1 + 12);
  if ( a5 <= 325 || a5 >= 361 )
  {
    if ( a5 <= 360 || a5 >= 395 )
    {
      Controls::TControl::SetVisible(this->Panel7, 0);
      Stdctrls::TCustomListBox::SetColumns(this->ListBox1, 0);
      Controls::TControl::SetVisible(this->MaskEdit1, 0);
      Controls::TControl::SetVisible(this->UpDown1, 0);
      (*(void (__fastcall **)(_DWORD))(*this->ListBox1 + 216))(this->ListBox1);
      (*(void (__fastcall **)(_DWORD))(*this->ListBox2 + 216))(this->ListBox2);
      Controls::TControl::SetLeft(this->Panel7, a5 + *(_DWORD *)(this->HeaderControl2 + 64));
      if ( a5 > 110 && a5 < 151 )
      {
        Controls::TControl::SetVisible(this->ListBox1, 1);
        Controls::TControl::SetVisible(this->Panel7, 1);
        v51 = 3;
        Controls::TControl::SetText(this->L1, (const int)"  Микрокод  Источник");
        Controls::TControl::SetText(this->L11, (const int)"I2  I1 I0   код    R   S");
        (*(void (__fastcall **)(_DWORD, _strings *, __int32, int *, void *, struct _EXCEPTION_REGISTRATION_RECORD *))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   0   0     0     A    Q",
          v53,
          v17,
          v16,
          ExceptionList);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   0   1     1     A    B",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   1   0     2     0    Q",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   1   1     3     0    B",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   0   0     4     0    A",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   0   1     5     D    A",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   1   0     6     D    Q",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   1   1     7     D    0",
          v53);
        Controls::TControl::SetWidth(this->Panel7, 123);
      }
      if ( a5 > 70 && a5 < 111 )
      {
        Controls::TControl::SetVisible(this->ListBox1, 1);
        Controls::TControl::SetVisible(this->Panel7, 1);
        v51 = 2;
        Controls::TControl::SetText(this->L1, (const int)"  Микрокод  Операция");
        Controls::TControl::SetText(this->L11, (const int)"I5  I4 I3   код      Алу");
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   0   0     0     R+S+C0",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   0   1     1     S-R-1+C0",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   1   0     2     R-S-1+C0",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   1   1     3     R or S",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   0   0     4     R and S",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   0   1     5     ^R and S",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   1   0     6     R xor S",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   1   1     7     ^(R xor S)",
          v53);
        Controls::TControl::SetWidth(this->Panel7, 134);
      }
      if ( a5 > 30 && a5 < 71 )
      {
        Controls::TControl::SetVisible(this->ListBox1, 1);
        Controls::TControl::SetVisible(this->Panel7, 1);
        v51 = 1;
        Controls::TControl::SetText(this->L1, (const int)"  Микрокод              РЗУ                     PQ              Вых.    СДА              CP");
        Controls::TControl::SetText(this->L11, (const int)"I8   I7  I6  код сдвиг  загрузка   сдвиг   загрузка   Y   PR0   PR7   PQ0   PQ7");
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   0   0     0     х             нет         нет         F->Q        F    x        x         x          x",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   0   1     1     х             нет         х             нет          F    x        x         x          x",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   1   0     2     нет         F->B       х             нет          A    x        x         x          x",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 0   1   1     3     нет         F->B       х             нет          F    x         x         x         x",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   0   0     4     вправо   F/2->B   вправо   Q/2->Q   F    F0       вход   Q0      вход",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   0   1     5     вправо   F/2->B   х             нет          F    F0       вход   Q0      x",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   1   0     6     влево     2F->B     влево     2Q->B     F    вход   F7       вход   Q7",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          " 1   1   1     7     влево     2F->B     х             нет          F    вход   F7       x         Q7",
          v53);
        Controls::TControl::SetWidth(this->Panel7, 403);
      }
      if ( a5 > 150 && a5 < 233 )
      {
        Controls::TControl::SetVisible(this->Panel7, 1);
        v51 = 4;
        Controls::TControl::SetText(this->L1, (const int)"  Ввведите данные");
        Controls::TControl::SetText(this->L11, (const int)"  от 0 да 255");
        Controls::TControl::SetVisible(this->MaskEdit1, 1);
        (*(void (__fastcall **)(_DWORD))(*this->MaskEdit1 + 196))(this->MaskEdit1);
        Controls::TControl::SetVisible(this->ListBox1, 0);
        Controls::TControl::SetVisible(this->UpDown1, 1);
        Controls::TControl::SetWidth(this->Panel7, 120);
      }
      if ( a5 > 232 && a5 < 326 )
      {
        Controls::TControl::SetText(this->L1, (const int)"  Регистры");
        Controls::TControl::SetText(this->L11, 0);
        if ( a5 >= 280 )
          v51 = 6;
        else
          v51 = 5;
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label61 + 80))(this->Label61) == 1 )
        {
          Controls::TControl::GetText(this->RGd19);
          Sysutils::Trim(v48);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v49,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 0",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label62 + 80))(this->Label62) == 1 )
        {
          Controls::TControl::GetText(this->Rgd20);
          Sysutils::Trim(v46);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v47,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 1",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label63 + 80))(this->Label63) == 1 )
        {
          Controls::TControl::GetText(this->Rgd21);
          Sysutils::Trim(v44);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v45,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 2",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label64 + 80))(this->Label64) == 1 )
        {
          Controls::TControl::GetText(this->Rgd22);
          Sysutils::Trim(v42);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v43,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 3",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label65 + 80))(this->Label65) == 1 )
        {
          Controls::TControl::GetText(this->Rgd23);
          Sysutils::Trim(v40);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v41,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 4",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label66 + 80))(this->Label66) == 1 )
        {
          Controls::TControl::GetText(this->Rgd24);
          Sysutils::Trim(v38);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v39,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 5",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label67 + 80))(this->Label67) == 1 )
        {
          Controls::TControl::GetText(this->Rgd25);
          Sysutils::Trim(v36);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v37,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 6",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label68 + 80))(this->Label68) == 1 )
        {
          Controls::TControl::GetText(this->Rgd26);
          Sysutils::Trim(v34);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v35,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 7",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label81 + 80))(this->Label81) == 1 )
        {
          Controls::TControl::GetText(this->RGd38);
          Sysutils::Trim(v32);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v33,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 8",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label82 + 80))(this->Label82) == 1 )
        {
          Controls::TControl::GetText(this->RGd39);
          Sysutils::Trim(v30);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v31,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 9",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label83 + 80))(this->Label83) == 1 )
        {
          Controls::TControl::GetText(this->RGd40);
          Sysutils::Trim(v28);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v29,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 10",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label84 + 80))(this->Label84) == 1 )
        {
          Controls::TControl::GetText(this->RGd41);
          Sysutils::Trim(v26);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v27,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 11",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label85 + 80))(this->Label85) == 1 )
        {
          Controls::TControl::GetText(this->RGd42);
          Sysutils::Trim(v24);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v25,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 12",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label86 + 80))(this->Label86) == 1 )
        {
          Controls::TControl::GetText(this->RGd43);
          Sysutils::Trim(v22);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v23,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 13",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label87 + 80))(this->Label87) == 1 )
        {
          Controls::TControl::GetText(this->RGd44);
          Sysutils::Trim(v20);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v21,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 14",
            v53);
        }
        if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label88 + 80))(this->Label88) == 1 )
        {
          Controls::TControl::GetText(this->RGd45);
          Sysutils::Trim(v18);
          (*(void (__fastcall **)(_DWORD, int, __int32))(*this->ListBox1 + 212))(
            this->ListBox1,
            v19,
            v53);
          (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox2 + 212))(
            this->ListBox2,
            " 15",
            v53);
        }
        Controls::TControl::SetWidth(this->Panel7, 100);
        if ( (*(int (__fastcall **)(_DWORD))(*this->ListBox1 + 200))(this->ListBox1) >= 1 )
        {
          Controls::TControl::SetVisible(this->Panel7, 1);
          Controls::TControl::SetVisible(this->ListBox1, 1);
        }
        else
        {
          Forms::TApplication::MessageBox(*(Forms::TApplication **)off_48B450[0], "Необходимо выполнить инициализацию регистров", "Внимание", 0);
        }
      }
      if ( a5 > 395 && a5 < 480 )
      {
        Controls::TControl::SetVisible(this->ListBox1, 1);
        Controls::TControl::SetVisible(this->Panel7, 1);
        v51 = 9;
        Controls::TControl::SetText(this->L1, (const int)"  Микрокод                 Вид сдвига");
        Controls::TControl::SetText(this->L11, (const int)"I8 I7 SC1 SC0  ");
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          "  0    .     .     .     сдвига нет",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          "  1   0    0    0     логический вправо",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          "  1   0    0    1     циклический вправо",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          "  1   0    1    0     циклический двойного слова вправо",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          "  1   0    1    1     арифметический двойного слова вправо",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          "  1   1    0    0     логический влево",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          "  1   1    0    1     циклический влево",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          "  1   1    1    0     циклический двойного слова влево",
          v53);
        (*(void (__fastcall **)(_DWORD, _strings *, __int32))(*this->ListBox1 + 212))(
          this->ListBox1,
          "  1   1    1    1     арифметический двойного слова влево",
          v53);
        Controls::TControl::SetWidth(this->Panel7, 292);
        Controls::TControl::SetLeft(
          this->Panel7,
          a5 + *(_DWORD *)(this->HeaderControl2 + 64) - 292);
      }
      v9 = this->ListBox1;
      v9[3] = v51;
      (*(void (__fastcall **)(_DWORD *, _DWORD))(*v9 + 208))(v9, 0);
      v10 = this->ListBox1;
      if ( *((_DWORD *)v10 + 139) )
      {
        ItemHeight = Stdctrls::TCustomListBox::GetItemHeight(this->ListBox1);
        Controls::TControl::SetHeight(v10, 8 * ItemHeight + 5);
      }
      else
      {
        v14 = (*(int (__fastcall **)(_DWORD))(**(_DWORD **)(this->ListBox1 + 536) + 20))(*(_DWORD *)(this->ListBox1 + 536));
        v12 = Stdctrls::TCustomListBox::GetItemHeight(v10);
        Controls::TControl::SetHeight(v10, v12 * v14 + 5);
      }
      Controls::TControl::SetHeight(this->Panel7, *(_DWORD *)(this->ListBox1 + 76) + 30);
      if ( v51 == 4 )
        Controls::TControl::SetHeight(this->Panel7, 60);
    }
    else
    {
      if ( v50 )
      {
        v50 = 0;
        System::__linkproc__ LStrLAsg(v52, "0");
      }
      else
      {
        v50 = 1;
        System::__linkproc__ LStrLAsg(v52, "1");
      }
      Controls::TControl::SetVisible(this->Panel7, 0);
      v51 = 8;
      sub_472C38(*(Controls::TControl **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 760));
      *(_DWORD *)(this->HeaderControl1 + 12) = v50;
    }
  }
  else
  {
    if ( v7 )
    {
      v8 = 0;
      System::__linkproc__ LStrLAsg(v52, "0");
    }
    else
    {
      v8 = 1;
      System::__linkproc__ LStrLAsg(v52, "1");
    }
    Controls::TControl::SetVisible(this->Panel7, 0);
    v51 = 7;
    sub_472C38(*(Controls::TControl **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 760));
    *(_DWORD *)(this->HeaderControl2 + 12) = v8;
  }
  if ( a5 < 31 )
    Controls::TControl::SetVisible(this->Panel7, 0);
  __writefsdword(0, (unsigned int)ExceptionList);
  v17 = (int *)&loc_483E49;
  System::__linkproc__ LStrClr(&v18);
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
  System::__linkproc__ LStrClr(&v30);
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
  System::__linkproc__ LStrClr(&v45);
  System::__linkproc__ LStrClr(&v46);
  System::__linkproc__ LStrClr(&v47);
  System::__linkproc__ LStrClr(&v48);
  System::__linkproc__ LStrClr(&v49);
  return System::__linkproc__ LStrClr(v52);
}
```

## `ListBox1DblClick` — `TFormPerforator000001` @ `0x484904`

- Привязан: `FormPerforator000001/Panel7/ListBox1` (TListBox) → `OnDblClick`
- Компоненты: `ListBox1`, `ListBox2`, `Panel7`
- Строки:
  - `0000`
  - `0001`
  - `0010`
  - `0011`
  - `0100`
  - `0101`
  - `0110`
  - `0111`
  - `1000`
  - `1001`
  - `1010`
  - `1011`
  - `1100`
  - `1101`
  - `1110`
  - `1111`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall ListBox1DblClick(int this)
{
  _DWORD *v2; // eax
  int v3; // esi
  int v4; // edi
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-Ch] [ebp-40h] BYREF
  void *v7; // [esp-8h] [ebp-3Ch]
  int *v8; // [esp-4h] [ebp-38h]
  void *v9; // [esp+0h] [ebp-34h]
  int v10; // [esp+Ch] [ebp-28h] BYREF
  _DWORD v11[2]; // [esp+10h] [ebp-24h] BYREF
  _DWORD v12[2]; // [esp+18h] [ebp-1Ch] BYREF
  _DWORD v13[2]; // [esp+20h] [ebp-14h] BYREF
  int v14[2]; // [esp+28h] [ebp-Ch] BYREF
  _BYTE v15[4]; // [esp+30h] [ebp-4h] BYREF
  int savedregs; // [esp+34h] [ebp+0h] BYREF

  v8 = &savedregs;
  v7 = &loc_484BFB;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  v2 = this->ListBox1;
  v3 = v2[3];
  v4 = (*(int (__fastcall **)(_DWORD *, _DWORD))(*v2 + 204))(v2, *v2);
  if ( v3 == 5 || v3 == 6 )
  {
    sub_41AF68(*(Classes::TStrings **)(this->ListBox2 + 536), v4);
    v4 = Sysutils::StrToInt(v14[1]);
    switch ( v4 )
    {
      case 0:
        System::__linkproc__ LStrLAsg(v15, "0000");
        break;
      case 1:
        System::__linkproc__ LStrLAsg(v15, "0001");
        break;
      case 2:
        System::__linkproc__ LStrLAsg(v15, "0010");
        break;
      case 3:
        System::__linkproc__ LStrLAsg(v15, "0011");
        break;
      case 4:
        System::__linkproc__ LStrLAsg(v15, "0100");
        break;
      case 5:
        System::__linkproc__ LStrLAsg(v15, "0101");
        break;
      case 6:
        System::__linkproc__ LStrLAsg(v15, "0110");
        break;
      case 7:
        System::__linkproc__ LStrLAsg(v15, "0111");
        break;
      case 8:
        System::__linkproc__ LStrLAsg(v15, "1000");
        break;
      case 9:
        System::__linkproc__ LStrLAsg(v15, "1001");
        break;
      case 10:
        System::__linkproc__ LStrLAsg(v15, "1010");
        break;
      case 11:
        System::__linkproc__ LStrLAsg(v15, "1011");
        break;
      case 12:
        System::__linkproc__ LStrLAsg(v15, "1100");
        break;
      case 13:
        System::__linkproc__ LStrLAsg(v15, "1101");
        break;
      case 14:
        System::__linkproc__ LStrLAsg(v15, "1110");
        break;
      case 15:
        System::__linkproc__ LStrLAsg(v15, "1111");
        break;
      default:
        break;
    }
  }
  switch ( v3 )
  {
    case 1:
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v15;
      sub_41AF68(*(Classes::TStrings **)(this->ListBox1 + 536), v4);
      sub_482F38(v13[1], v14);
      System::__linkproc__ LStrCopy(ExceptionList);
      break;
    case 2:
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v15;
      sub_41AF68(*(Classes::TStrings **)(this->ListBox1 + 536), v4);
      sub_482F38(v12[1], v13);
      System::__linkproc__ LStrCopy(ExceptionList);
      break;
    case 3:
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v15;
      sub_41AF68(*(Classes::TStrings **)(this->ListBox1 + 536), v4);
      sub_482F38(v11[1], v12);
      System::__linkproc__ LStrCopy(ExceptionList);
      break;
    case 9:
      ExceptionList = (struct _EXCEPTION_REGISTRATION_RECORD *)v15;
      sub_41AF68(*(Classes::TStrings **)(this->ListBox1 + 536), v4);
      sub_482F38(v10, v11);
      System::__linkproc__ LStrCopy(ExceptionList);
      break;
  }
  sub_472C38(*(Controls::TControl **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 760));
  Controls::TControl::SetVisible(this->Panel7, 0);
  __writefsdword(0, (unsigned int)v7);
  v9 = &loc_484C02;
  return System::__linkproc__ LStrArrayClr(&v10, 10);
}
```

## `Action1Execute` — `TFormPerforator000001` @ `0x484d0c`

- Привязан: `FormPerforator000001/ActionList1/Action1` (TAction) → `OnExecute` — Caption: `Action1`
- Строки:
  - `Word.Basic`
  - `ФЕДЕРАЛЬНОЕ АГЕНСТВО ПО ОБРАЗОВАНИЮ`
  - `высшего профессионального образования`
  - `ВЯТСКИЙ ГОСУДАРСТВЕННЫЙ УНИВЕРСИТЕТ`
  - `Факультет автоматики и вычислительной техники`
  - `Кафедра Электронные вычислительные машины`
  - `ОТЧЁТ`
  - `по лабораторной работе №1 `
  - `"Операционное устройство"`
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
  - `I8-6`
  - `I5-3`
  - `I2-0`
  - `D`
  - `A`
  - `B`
  - `C0`
  - `OE`
  - `SC1-0`
  - `Изменение регистров:`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `MK`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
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
  char *v25; // esi
  int v26; // eax
  int v27; // eax
  __int16 v28; // bx
  int v29; // esi
  int v30; // edi
  int v31; // eax
  __int16 v32; // bx
  int v33; // esi
  __int16 v34; // si
  int *v35; // ebx
  int *v36; // edi
  int ExceptionList; // [esp-Ch] [ebp-74h] BYREF
  void *v39; // [esp-8h] [ebp-70h]
  int *v40; // [esp-4h] [ebp-6Ch]
  void *v41; // [esp+0h] [ebp-68h]
  int v42; // [esp+Ch] [ebp-5Ch] BYREF
  int v43; // [esp+14h] [ebp-54h] BYREF
  int v44; // [esp+18h] [ebp-50h] BYREF
  int v45; // [esp+1Ch] [ebp-4Ch] BYREF
  int v46; // [esp+20h] [ebp-48h] BYREF
  int v47; // [esp+24h] [ebp-44h] BYREF
  int v48; // [esp+28h] [ebp-40h] BYREF
  int v49; // [esp+2Ch] [ebp-3Ch] BYREF
  int v50; // [esp+30h] [ebp-38h] BYREF
  int v51; // [esp+34h] [ebp-34h] BYREF
  int v52; // [esp+38h] [ebp-30h] BYREF
  _DWORD v53[2]; // [esp+3Ch] [ebp-2Ch] BYREF
  int v54; // [esp+44h] [ebp-24h] BYREF
  VARIANTARG pvarg; // [esp+48h] [ebp-20h] BYREF
  int v56; // [esp+58h] [ebp-10h]
  int v57; // [esp+5Ch] [ebp-Ch]
  _BYTE v58[4]; // [esp+60h] [ebp-8h] BYREF
  int v59; // [esp+64h] [ebp-4h]
  int savedregs; // [esp+68h] [ebp+0h] BYREF

  v59 = this;
  v40 = &savedregs;
  v39 = &loc_486512;
  ExceptionList = (int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  Forms::TScreen::SetCursor((Forms::TScreen *)*off_48B5CC);
  Forms::TCustomForm::Show(*(Forms::TCustomForm **)off_48B4C8);
  Comctrls::TProgressBar::SetPosition(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760), 0);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Comobj::CreateOleObject((const int)"Word.Basic");
  Variants::__linkproc__ VarFromDisp(&pvarg);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486534, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486548, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486560, 14);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "ФЕДЕРАЛЬНОЕ АГЕНСТВО ПО ОБРАЗОВАНИЮ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, nullsub_3);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "высшего профессионального образования");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "ВЯТСКИЙ ГОСУДАРСТВЕННЫЙ УНИВЕРСИТЕТ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Факультет автоматики и вычислительной техники");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Кафедра Электронные вычислительные машины");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "ОТЧЁТ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "по лабораторной работе №1 ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4866E8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "\"Операционное устройство\"");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4866E8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Дисциплина: ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4866E8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "\"Организация ЭВМ и систем\"");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4866E8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Специальность:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4866E8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, " 230101 (220100) - Вычислительные машины, комплексы, системы и сети");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4866E8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486560, 13);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4867B8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Выполнил:              студент группы ВМ-3");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "_________________________");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, " . .                .");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Проверил: Преподаватель кафедры ЭВМ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "______________________");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "К.Н. Гагарский");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486560, 14);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486548, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Киров");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "2006");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, ExceptionList);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4868C4, ExceptionList);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Вариант № ");
  v1 = (*(int (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(*(_DWORD *)off_48B42C + 760) + 204))(
         *(_DWORD *)(*(_DWORD *)off_48B42C + 760),
         **(_DWORD **)(*(_DWORD *)off_48B42C + 760));
  Sysutils::IntToStr(v1 + 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, v53[1]);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Задание: ");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, v39);
  switch ( (*(int (__fastcall **)(_DWORD))(**(_DWORD **)(*(_DWORD *)off_48B42C + 760) + 204))(*(_DWORD *)(*(_DWORD *)off_48B42C + 760)) )
  {
    case 0:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Определить остаток от деления числа X на число Y (X и Y - целые числа от 0 до 255)");
      break;
    case 1:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Вычислить: Y равный сумме i  при изменении i от 1 до N, где N может принимать значения от 1 до 22");
      break;
    case 2:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная с младшего (нулевого) разряда, цифра \"1\". Число X представлено 8-разрядным двоичным кодом");
      break;
    case 3:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Выполнить умножение: Z=XY (X и Y - целые числа от 0 до 255) путем Y-кратного суммирования множимого X");
      break;
    case 4:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Подсчитать число N комбинаций цифр \"01\" в 8-разрядном двоичном коде, начиная со старших разрядов");
      break;
    case 5:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Выполнить преобразование двоично-десятичного кода (8421) целого числа в диапазоне от 0 до 99 в двоичный код");
      break;
    case 6:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Подсчитать число N единиц в 8-разрядном двоичном коде X");
      break;
    case 7:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону младших разрядов (сдвиг логический)");
      break;
    case 8:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Выполнить умножение положительных чисел с фиксированной запятой методом \"младшими разрядами вперед\". Произведение представлено 16-разрядным, а множители 8-разрядными двоичными числами");
      break;
    case 9:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Подсчитать число одинаковых цифр, расположенных в одноименных разрядах xi  и yi 8-разрядных двоичных чисел X и Y");
      break;
    case 10:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг арифметический)");
      break;
    case 11:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Определить номер N разряда двоичного кода числа X, в котором находится первая, начиная со старшего (седьмого) разряда, цифра \"0\"");
      break;
    case 12:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Подсчитать число N комбинаций цифр \"11\" в 8-разрядном двоичном коде, начиная с младших разрядов");
      break;
    case 13:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Выполнить сдвиг 8-разрядного двоичного кода X на N разрядов в сторону старших разрядов (сдвиг логический)");
      break;
    case 14:
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Выполнить умножение положительных чисел с фиксированной запятой методом \"старшими разрядами вперед\". Произведение представлено 16-разрядным, а множители - 8-разрядными двоичными числами");
      break;
    default:
      break;
  }
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, ".");
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "ГСА:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Mикропрограммa:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  ExceptionList = 10;
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487094, 2);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870AC, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486548, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486560, 9);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "МК");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870DC, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "I8-6");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "I5-3");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "I2-0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "D");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "A");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "B");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "C0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "OE");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "SC1-0");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  v2 = *(_WORD *)(*(_DWORD *)(v59 + 760) + 2220);
  v3 = 0;
  do
  {
    v57 = v3;
    (*(void (__fastcall **)(_DWORD, _DWORD, _DWORD *))(**(_DWORD **)(*(_DWORD *)(v59 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v59 + 760) + 544),
      v3,
      v53);
    if ( unknown_libname_86(".", v53[0]) > 0 )
      break;
    ++v3;
    --v2;
  }
  while ( v2 );
  v4 = v57 + 1;
  v5 = 0;
  do
  {
    ExceptionList = (int)v58;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v59 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v59 + 760) + 544),
      (unsigned __int16)v5,
      &v52);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    ++v5;
    --v4;
  }
  while ( v4 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  v6 = v57 + 1;
  v7 = 0;
  do
  {
    ExceptionList = (int)v58;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v59 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v59 + 760) + 544),
      (unsigned __int16)v7,
      &v51);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    ++v7;
    --v6;
  }
  while ( v6 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  v8 = v57 + 1;
  v9 = 0;
  do
  {
    ExceptionList = (int)v58;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v59 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v59 + 760) + 544),
      (unsigned __int16)v9,
      &v50);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    ++v9;
    --v8;
  }
  while ( v8 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  v10 = v57 + 1;
  v11 = 0;
  do
  {
    ExceptionList = (int)v58;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v59 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v59 + 760) + 544),
      (unsigned __int16)v11,
      &v49);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    ++v11;
    --v10;
  }
  while ( v10 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  v12 = v57 + 1;
  v13 = 0;
  do
  {
    ExceptionList = (int)v58;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v59 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v59 + 760) + 544),
      (unsigned __int16)v13,
      &v48);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    ++v13;
    --v12;
  }
  while ( v12 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  v14 = v57 + 1;
  v15 = 0;
  do
  {
    ExceptionList = (int)v58;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v59 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v59 + 760) + 544),
      (unsigned __int16)v15,
      &v47);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    ++v15;
    --v14;
  }
  while ( v14 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  v16 = v57 + 1;
  v17 = 0;
  do
  {
    ExceptionList = (int)v58;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v59 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v59 + 760) + 544),
      (unsigned __int16)v17,
      &v46);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    ++v17;
    --v16;
  }
  while ( v16 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  v18 = v57 + 1;
  v19 = 0;
  do
  {
    ExceptionList = (int)v58;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v59 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v59 + 760) + 544),
      (unsigned __int16)v19,
      &v45);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    ++v19;
    --v18;
  }
  while ( v18 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  v20 = v57 + 1;
  v21 = 0;
  do
  {
    ExceptionList = (int)v58;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v59 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v59 + 760) + 544),
      (unsigned __int16)v21,
      &v44);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    ++v21;
    --v20;
  }
  while ( v20 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  v22 = v57 + 1;
  v23 = 0;
  do
  {
    ExceptionList = (int)v58;
    (*(void (__fastcall **)(_DWORD, _DWORD, int *))(**(_DWORD **)(*(_DWORD *)(v59 + 760) + 544) + 12))(
      *(_DWORD *)(*(_DWORD *)(v59 + 760) + 544),
      (unsigned __int16)v23,
      &v43);
    System::__linkproc__ LStrCopy(ExceptionList);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    ++v23;
    --v22;
  }
  while ( v22 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48717C, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486560, 14);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Изменение регистров:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  ExceptionList = "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 1;
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487094, 2);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870AC, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486560, 9);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "MK");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  v24 = "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя";
  if ( (_WORD)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" )
  {
    v25 = (char *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя";
    do
    {
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v25);
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
      v25 += 4;
      --v24;
    }
    while ( v24 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  v26 = *(_DWORD *)(*(_DWORD *)(*(_DWORD *)off_48B55C + 760) + 536);
  if ( (*(int (__fastcall **)(int))(*(_DWORD *)v26 + 20))(v26) > 0 )
  {
    v27 = *(_DWORD *)(*(_DWORD *)(*(_DWORD *)off_48B55C + 760) + 536);
    v28 = (*(int (__fastcall **)(int))(*(_DWORD *)v27 + 20))(v27);
    v29 = 0;
    do
    {
      ExceptionList = (int)v58;
      sub_41AF68(*(Classes::TStrings **)(*(_DWORD *)(*(_DWORD *)off_48B55C + 760) + 536), (unsigned __int16)v29);
      System::__linkproc__ LStrCopy(ExceptionList);
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
      ++v29;
      --v28;
    }
    while ( v28 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
  if ( "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" > 0 )
  {
    v56 = "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя";
    v30 = 1;
    do
    {
      v31 = *(_DWORD *)(*(_DWORD *)(*(_DWORD *)off_48B55C + 760) + 536);
      v32 = (*(int (__fastcall **)(int))(*(_DWORD *)v31 + 20))(v31);
      v33 = 0;
      do
      {
        ExceptionList = (int)v58;
        sub_41AF68(*(Classes::TStrings **)(*(_DWORD *)(*(_DWORD *)off_48B55C + 760) + 536), (unsigned __int16)v33);
        System::__linkproc__ LStrCopy(ExceptionList);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
        Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
        ++v33;
        --v32;
      }
      while ( v32 );
      Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
      Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4870CC, 1);
      ++v30;
      --v56;
    }
    while ( v56 );
  }
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48717C, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486560, 14);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_48659C, "Вопросы:");
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_486558, v39);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
  v34 = 9;
  v35 = (int *)off_48B43C;
  v36 = (int *)off_48B4F8;
  do
  {
    System::__linkproc__ LStrLAsg(v58, *v35);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    System::__linkproc__ LStrLAsg(v58, *v36);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_487170, v58);
    Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4865A8, v39);
    ++v36;
    ++v35;
    --v34;
  }
  while ( v34 );
  Comctrls::TProgressBar::StepIt(*(Comctrls::TProgressBar **)(*(_DWORD *)off_48B4C8 + 760));
  Forms::TCustomForm::Close(*(Forms::TCustomForm **)off_48B4C8);
  Variants::__linkproc__ DispInvoke(0, &pvarg, dword_4871C8, v39);
  Forms::TScreen::SetCursor((Forms::TScreen *)*off_48B5CC);
  __writefsdword(0, (unsigned int)v39);
  v41 = &loc_486519;
  System::__linkproc__ LStrArrayClr(&v42, 14);
  System::__linkproc__ IntfClear(&v54);
  sub_40F964(&pvarg);
  return System::__linkproc__ LStrClr(v58);
}
```

## `Panel7Exit` — `TFormPerforator000001` @ `0x4871d4`

- Привязан: `FormPerforator000001/Panel7` (TPanel) → `OnExit`
- Компоненты: `Panel7`

```c
int __fastcall Panel7Exit(int this)
{
  return Controls::TControl::SetVisible(this->Panel7, 0);
}
```

## `ListBox1KeyPress` — `TFormPerforator000001` @ `0x4871e4`

- Привязан: `FormPerforator000001/Panel7/ListBox1` (TListBox) → `OnKeyPress`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall ListBox1KeyPress(int this, int a2, _BYTE *a3)
{
  int result; // eax

  if ( *a3 == 13 )
    return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  return result;
}
```

## `Button2Click` — `TFormPerforator000001` @ `0x4871f4`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)
- Компоненты: `Panel7`

```c
int __fastcall TFormPerforator000001_Button2Click(int this)
{
  return Controls::TControl::SetVisible(this->Panel7, 0);
}
```

## `MaskEdit1KeyPress` — `TFormPerforator000001` @ `0x487204`

- Привязан: `FormPerforator000001/Panel7/MaskEdit1` (TMaskEdit) → `OnKeyPress`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall MaskEdit1KeyPress(int this, int a2, _BYTE *a3)
{
  int result; // eax

  if ( *a3 == 13 )
    return MaskEdit1DblClick(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
  return result;
}
```

## `MaskEdit1DblClick` — `TFormPerforator000001` @ `0x487214`

- Привязан: `FormPerforator000001/Panel7/MaskEdit1` (TMaskEdit) → `OnDblClick`
- Компоненты: `MaskEdit1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall MaskEdit1DblClick@<eax>(int this@<eax>, int a2@<ebx>, int a3@<edi>, int a4@<esi>)
{
  int v4; // ebx
  unsigned int v6[3]; // [esp-24h] [ebp-30h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-18h] [ebp-24h] BYREF
  void *v8; // [esp-14h] [ebp-20h]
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
  v12 = a2;
  v11 = a4;
  v10 = a3;
  v15 = this;
  v9 = &savedregs;
  v8 = &loc_4872E5;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  v6[2] = (unsigned int)&savedregs;
  v6[1] = (unsigned int)&loc_487264;
  v6[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v6);
  Mask::TCustomMaskEdit::GetText(this->MaskEdit1);
  v4 = Sysutils::StrToInt(v13);
  __writefsdword(0, v6[0]);
  if ( v4 > 255 )
    v4 = 255;
  sub_46F840(v4, 8, &v14, v9, v8, ExceptionList);
  sub_472C38(*(Controls::TControl **)(*(_DWORD *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" + 760));
  Controls::TControl::SetVisible(*(Controls::TControl **)(v15 + 1408), 0);
  __writefsdword(0, (unsigned int)ExceptionList);
  v9 = (int *)&loc_4872EC;
  System::__linkproc__ LStrClr(&v13);
  return System::__linkproc__ LStrClr(&v14);
}
```

## `Label19DblClick` — `TFormPerforator000001` @ `0x487300`

- Привязан: `FormPerforator000001/Panel1/Label19` (TLabel) → `OnDblClick` — Caption: `                  :`
- Компоненты: `RGd19`, `Label61`, `Action2`

```c
int __fastcall Label19DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->RGd19 + 100))(this->RGd19, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label61 + 100))(this->Label61, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1560) + 100))(*(_DWORD *)(this + 1560), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1624) + 100))(*(_DWORD *)(this + 1624), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `RGd19Change` — `TFormPerforator000001` @ `0x487348`

- Привязан: `FormPerforator000001/Panel1/RGd19` (TEdit) → `OnChange`
- Компоненты: `RGd19`, `Label61`, `Panel17`, `Action2`
- Строки:
  - `: `

```c
int __fastcall RGd19Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_4873D6;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->RGd19);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label61, v6);
  Controls::TControl::SetLeft(
    this->Label61,
    *(_DWORD *)(this->Panel17 + 64) - *(_DWORD *)(this->Label61 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_4873DD;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `FormMouseDown` — `TFormPerforator000001` @ `0x4873f0`

- Привязан: `FormPerforator000001` (TFormPerforator000001) → `OnMouseDown` — Caption: `Имитатор операционного устройства`
- Компоненты: `Panel7`

```c
int __fastcall FormMouseDown(int this, int a2, int a3, int a4, int a5, int a6)
{
  return Controls::TControl::SetVisible(this->Panel7, 0);
}
```

## `Label20DblClick` — `TFormPerforator000001` @ `0x487404`

- Привязан: `FormPerforator000001/Panel1/Label20` (TLabel) → `OnDblClick` — Caption: `                  :`
- Компоненты: `Rgd20`, `Label62`, `Action2`

```c
int __fastcall Label20DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->Rgd20 + 100))(this->Rgd20, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label62 + 100))(this->Label62, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1564) + 100))(*(_DWORD *)(this + 1564), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1628) + 100))(*(_DWORD *)(this + 1628), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label21DblClick` — `TFormPerforator000001` @ `0x48744c`

- Привязан: `FormPerforator000001/Panel1/Label21` (TLabel) → `OnDblClick` — Caption: `                  :`
- Компоненты: `Rgd21`, `Label63`, `Action2`

```c
int __fastcall Label21DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->Rgd21 + 100))(this->Rgd21, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label63 + 100))(this->Label63, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1568) + 100))(*(_DWORD *)(this + 1568), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1632) + 100))(*(_DWORD *)(this + 1632), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label22DblClick` — `TFormPerforator000001` @ `0x487494`

- Привязан: `FormPerforator000001/Panel1/Label22` (TLabel) → `OnDblClick` — Caption: `                  :`
- Компоненты: `Rgd22`, `Label64`, `Action2`

```c
int __fastcall Label22DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->Rgd22 + 100))(this->Rgd22, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label64 + 100))(this->Label64, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1572) + 100))(*(_DWORD *)(this + 1572), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1636) + 100))(*(_DWORD *)(this + 1636), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label23DblClick` — `TFormPerforator000001` @ `0x4874dc`

- Привязан: `FormPerforator000001/Panel1/Label23` (TLabel) → `OnDblClick` — Caption: `                  :`
- Компоненты: `Rgd23`, `Label65`, `Action2`

```c
int __fastcall Label23DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->Rgd23 + 100))(this->Rgd23, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label65 + 100))(this->Label65, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1576) + 100))(*(_DWORD *)(this + 1576), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1640) + 100))(*(_DWORD *)(this + 1640), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label24DblClick` — `TFormPerforator000001` @ `0x487524`

- Привязан: `FormPerforator000001/Panel1/Label24` (TLabel) → `OnDblClick` — Caption: `                  :`
- Компоненты: `Rgd24`, `Label66`, `Action2`

```c
int __fastcall Label24DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->Rgd24 + 100))(this->Rgd24, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label66 + 100))(this->Label66, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1580) + 100))(*(_DWORD *)(this + 1580), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1644) + 100))(*(_DWORD *)(this + 1644), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label25DblClick` — `TFormPerforator000001` @ `0x48756c`

- Привязан: `FormPerforator000001/Panel1/Label25` (TLabel) → `OnDblClick` — Caption: `                  :`
- Компоненты: `Rgd25`, `Label67`, `Action2`

```c
int __fastcall Label25DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->Rgd25 + 100))(this->Rgd25, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label67 + 100))(this->Label67, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1584) + 100))(*(_DWORD *)(this + 1584), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1648) + 100))(*(_DWORD *)(this + 1648), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label26DblClick` — `TFormPerforator000001` @ `0x4875b4`

- Привязан: `FormPerforator000001/Panel1/Label26` (TLabel) → `OnDblClick` — Caption: `                  :`
- Компоненты: `Rgd26`, `Label68`, `Action2`

```c
int __fastcall Label26DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->Rgd26 + 100))(this->Rgd26, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label68 + 100))(this->Label68, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1588) + 100))(*(_DWORD *)(this + 1588), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1652) + 100))(*(_DWORD *)(this + 1652), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label38DblClick` — `TFormPerforator000001` @ `0x4875fc`

- Привязан: `FormPerforator000001/Panel1/Label38` (TLabel) → `OnDblClick` — Caption: `                   :`
- Компоненты: `RGd38`, `Label81`, `Action2`

```c
int __fastcall Label38DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->RGd38 + 100))(this->RGd38, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label81 + 100))(this->Label81, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1592) + 100))(*(_DWORD *)(this + 1592), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1656) + 100))(*(_DWORD *)(this + 1656), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label39DblClick` — `TFormPerforator000001` @ `0x487644`

- Привязан: `FormPerforator000001/Panel1/Label39` (TLabel) → `OnDblClick` — Caption: `                   :`
- Компоненты: `RGd39`, `Label82`, `Action2`

```c
int __fastcall Label39DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->RGd39 + 100))(this->RGd39, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label82 + 100))(this->Label82, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1596) + 100))(*(_DWORD *)(this + 1596), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1660) + 100))(*(_DWORD *)(this + 1660), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label40DblClick` — `TFormPerforator000001` @ `0x48768c`

- Привязан: `FormPerforator000001/Panel1/Label40` (TLabel) → `OnDblClick` — Caption: `                   :`
- Компоненты: `RGd40`, `Label83`, `Action2`

```c
int __fastcall Label40DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->RGd40 + 100))(this->RGd40, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label83 + 100))(this->Label83, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1600) + 100))(*(_DWORD *)(this + 1600), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1664) + 100))(*(_DWORD *)(this + 1664), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label41DblClick` — `TFormPerforator000001` @ `0x4876d4`

- Привязан: `FormPerforator000001/Panel1/Label41` (TLabel) → `OnDblClick` — Caption: `                   :`
- Компоненты: `RGd41`, `Label84`, `Action2`

```c
int __fastcall Label41DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->RGd41 + 100))(this->RGd41, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label84 + 100))(this->Label84, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1604) + 100))(*(_DWORD *)(this + 1604), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1668) + 100))(*(_DWORD *)(this + 1668), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label42DblClick` — `TFormPerforator000001` @ `0x48771c`

- Привязан: `FormPerforator000001/Panel1/Label42` (TLabel) → `OnDblClick` — Caption: `                   :`
- Компоненты: `RGd42`, `Label85`, `Action2`

```c
int __fastcall Label42DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->RGd42 + 100))(this->RGd42, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label85 + 100))(this->Label85, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1608) + 100))(*(_DWORD *)(this + 1608), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1672) + 100))(*(_DWORD *)(this + 1672), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label43DblClick` — `TFormPerforator000001` @ `0x487764`

- Привязан: `FormPerforator000001/Panel1/Label43` (TLabel) → `OnDblClick` — Caption: `                   :`
- Компоненты: `RGd43`, `Label86`, `Action2`

```c
int __fastcall Label43DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->RGd43 + 100))(this->RGd43, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label86 + 100))(this->Label86, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1612) + 100))(*(_DWORD *)(this + 1612), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1676) + 100))(*(_DWORD *)(this + 1676), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label44DblClick` — `TFormPerforator000001` @ `0x4877ac`

- Привязан: `FormPerforator000001/Panel1/Label44` (TLabel) → `OnDblClick` — Caption: `                   :`
- Компоненты: `RGd44`, `Label87`, `Action2`

```c
int __fastcall Label44DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->RGd44 + 100))(this->RGd44, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label87 + 100))(this->Label87, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1616) + 100))(*(_DWORD *)(this + 1616), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1680) + 100))(*(_DWORD *)(this + 1680), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Label45DblClick` — `TFormPerforator000001` @ `0x4877f4`

- Привязан: `FormPerforator000001/Panel1/Label45` (TLabel) → `OnDblClick` — Caption: `                   :`
- Компоненты: `RGd45`, `Label88`, `Action2`

```c
int __fastcall Label45DblClick(int this)
{
  int v2; // edx
  int v3; // edx
  int v4; // edx

  (*(void (__fastcall **)(_DWORD, char))(*this->RGd45 + 100))(this->RGd45, 1);
  LOBYTE(v2) = 1;
  (*(void (__fastcall **)(_DWORD, int))(*this->Label88 + 100))(this->Label88, v2);
  LOBYTE(v3) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1620) + 100))(*(_DWORD *)(this + 1620), v3);
  LOBYTE(v4) = 1;
  (*(void (__fastcall **)(_DWORD, int))(**(_DWORD **)(this + 1684) + 100))(*(_DWORD *)(this + 1684), v4);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Rgd20Change` — `TFormPerforator000001` @ `0x48783c`

- Привязан: `FormPerforator000001/Panel1/Rgd20` (TEdit) → `OnChange`
- Компоненты: `Rgd20`, `Label62`, `Panel17`, `Action2`
- Строки:
  - `: `

```c
int __fastcall Rgd20Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_4878CA;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->Rgd20);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label62, v6);
  Controls::TControl::SetLeft(
    this->Label62,
    *(_DWORD *)(this->Panel17 + 64) - *(_DWORD *)(this->Label62 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_4878D1;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `Rgd21Change` — `TFormPerforator000001` @ `0x4878e4`

- Привязан: `FormPerforator000001/Panel1/Rgd21` (TEdit) → `OnChange`
- Компоненты: `Rgd21`, `Label63`, `Panel17`, `Action2`
- Строки:
  - `: `

```c
int __fastcall Rgd21Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_487972;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->Rgd21);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label63, v6);
  Controls::TControl::SetLeft(
    this->Label63,
    *(_DWORD *)(this->Panel17 + 64) - *(_DWORD *)(this->Label63 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_487979;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `Rgd22Change` — `TFormPerforator000001` @ `0x48798c`

- Привязан: `FormPerforator000001/Panel1/Rgd22` (TEdit) → `OnChange`
- Компоненты: `Rgd22`, `Label64`, `Panel17`, `Action2`
- Строки:
  - `: `

```c
int __fastcall Rgd22Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_487A1A;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->Rgd22);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label64, v6);
  Controls::TControl::SetLeft(
    this->Label64,
    *(_DWORD *)(this->Panel17 + 64) - *(_DWORD *)(this->Label64 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_487A21;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `Rgd23Change` — `TFormPerforator000001` @ `0x487a34`

- Привязан: `FormPerforator000001/Panel1/Rgd23` (TEdit) → `OnChange`
- Компоненты: `Rgd23`, `Label65`, `Panel17`, `Action2`
- Строки:
  - `: `

```c
int __fastcall Rgd23Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_487AC2;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->Rgd23);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label65, v6);
  Controls::TControl::SetLeft(
    this->Label65,
    *(_DWORD *)(this->Panel17 + 64) - *(_DWORD *)(this->Label65 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_487AC9;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `Rgd24Change` — `TFormPerforator000001` @ `0x487adc`

- Привязан: `FormPerforator000001/Panel1/Rgd24` (TEdit) → `OnChange`
- Компоненты: `Rgd24`, `Label66`, `Panel17`, `Action2`
- Строки:
  - `: `

```c
int __fastcall Rgd24Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_487B6A;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->Rgd24);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label66, v6);
  Controls::TControl::SetLeft(
    this->Label66,
    *(_DWORD *)(this->Panel17 + 64) - *(_DWORD *)(this->Label66 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_487B71;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `Rgd25Change` — `TFormPerforator000001` @ `0x487b84`

- Привязан: `FormPerforator000001/Panel1/Rgd25` (TEdit) → `OnChange`
- Компоненты: `Rgd25`, `Label67`, `Panel17`, `Action2`
- Строки:
  - `: `

```c
int __fastcall Rgd25Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_487C12;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->Rgd25);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label67, v6);
  Controls::TControl::SetLeft(
    this->Label67,
    *(_DWORD *)(this->Panel17 + 64) - *(_DWORD *)(this->Label67 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_487C19;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `Rgd26Change` — `TFormPerforator000001` @ `0x487c2c`

- Привязан: `FormPerforator000001/Panel1/Rgd26` (TEdit) → `OnChange`
- Компоненты: `Rgd26`, `Label68`, `Panel17`, `Action2`
- Строки:
  - `: `

```c
int __fastcall Rgd26Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_487CBA;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->Rgd26);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label68, v6);
  Controls::TControl::SetLeft(
    this->Label68,
    *(_DWORD *)(this->Panel17 + 64) - *(_DWORD *)(this->Label68 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_487CC1;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `RGd38Change` — `TFormPerforator000001` @ `0x487cd4`

- Привязан: `FormPerforator000001/Panel1/RGd38` (TEdit) → `OnChange`
- Компоненты: `RGd38`, `Label81`, `Panel16`, `Action2`
- Строки:
  - `: `

```c
int __fastcall RGd38Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_487D62;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->RGd38);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label81, v6);
  Controls::TControl::SetLeft(
    this->Label81,
    *(_DWORD *)(this->Panel16 + 64) - *(_DWORD *)(this->Label81 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_487D69;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `RGd39Change` — `TFormPerforator000001` @ `0x487d7c`

- Привязан: `FormPerforator000001/Panel1/RGd39` (TEdit) → `OnChange`
- Компоненты: `RGd39`, `Label82`, `Panel16`, `Action2`
- Строки:
  - `: `

```c
int __fastcall RGd39Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_487E0A;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->RGd39);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label82, v6);
  Controls::TControl::SetLeft(
    this->Label82,
    *(_DWORD *)(this->Panel16 + 64) - *(_DWORD *)(this->Label82 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_487E11;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `RGd40Change` — `TFormPerforator000001` @ `0x487e24`

- Привязан: `FormPerforator000001/Panel1/RGd40` (TEdit) → `OnChange`
- Компоненты: `RGd40`, `Label83`, `Panel16`, `Action2`
- Строки:
  - `: `

```c
int __fastcall RGd40Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_487EB2;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->RGd40);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label83, v6);
  Controls::TControl::SetLeft(
    this->Label83,
    *(_DWORD *)(this->Panel16 + 64) - *(_DWORD *)(this->Label83 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_487EB9;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `RGd41Change` — `TFormPerforator000001` @ `0x487ecc`

- Привязан: `FormPerforator000001/Panel1/RGd41` (TEdit) → `OnChange`
- Компоненты: `RGd41`, `Label84`, `Panel16`, `Action2`
- Строки:
  - `: `

```c
int __fastcall RGd41Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_487F5A;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->RGd41);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label84, v6);
  Controls::TControl::SetLeft(
    this->Label84,
    *(_DWORD *)(this->Panel16 + 64) - *(_DWORD *)(this->Label84 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_487F61;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `RGd42Change` — `TFormPerforator000001` @ `0x487f74`

- Привязан: `FormPerforator000001/Panel1/RGd42` (TEdit) → `OnChange`
- Компоненты: `RGd42`, `Label85`, `Panel16`, `Action2`
- Строки:
  - `: `

```c
int __fastcall RGd42Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_488002;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->RGd42);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label85, v6);
  Controls::TControl::SetLeft(
    this->Label85,
    *(_DWORD *)(this->Panel16 + 64) - *(_DWORD *)(this->Label85 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_488009;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `RGd43Change` — `TFormPerforator000001` @ `0x48801c`

- Привязан: `FormPerforator000001/Panel1/RGd43` (TEdit) → `OnChange`
- Компоненты: `RGd43`, `Label86`, `Panel16`, `Action2`
- Строки:
  - `: `

```c
int __fastcall RGd43Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_4880AA;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->RGd43);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label86, v6);
  Controls::TControl::SetLeft(
    this->Label86,
    *(_DWORD *)(this->Panel16 + 64) - *(_DWORD *)(this->Label86 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_4880B1;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `RGd44Change` — `TFormPerforator000001` @ `0x4880c4`

- Привязан: `FormPerforator000001/Panel1/RGd44` (TEdit) → `OnChange`
- Компоненты: `RGd44`, `Label87`, `Panel16`, `Action2`
- Строки:
  - `: `

```c
int __fastcall RGd44Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_488152;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->RGd44);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label87, v6);
  Controls::TControl::SetLeft(
    this->Label87,
    *(_DWORD *)(this->Panel16 + 64) - *(_DWORD *)(this->Label87 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_488159;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `RGd45Change` — `TFormPerforator000001` @ `0x48816c`

- Привязан: `FormPerforator000001/Panel1/RGd45` (TEdit) → `OnChange`
- Компоненты: `RGd45`, `Label88`, `Panel16`, `Action2`
- Строки:
  - `: `

```c
int __fastcall RGd45Change(int this)
{
  unsigned int v3[2]; // [esp-10h] [ebp-18h] BYREF
  int *v4; // [esp-8h] [ebp-10h]
  int v5; // [esp+0h] [ebp-8h] BYREF
  int v6; // [esp+4h] [ebp-4h] BYREF
  int savedregs; // [esp+8h] [ebp+0h] BYREF

  v6 = 0;
  v5 = 0;
  v4 = &savedregs;
  v3[1] = (unsigned int)&loc_4881FA;
  v3[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v3);
  Controls::TControl::GetText(this->RGd45);
  Sysutils::Trim(v5);
  System::__linkproc__ LStrCat((int)&v6, ": ");
  Controls::TControl::SetText(this->Label88, v6);
  Controls::TControl::SetLeft(
    this->Label88,
    *(_DWORD *)(this->Panel16 + 64) - *(_DWORD *)(this->Label88 + 72));
  Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
  __writefsdword(0, v3[0]);
  v4 = (int *)&loc_488201;
  System::__linkproc__ LStrClr(&v5);
  return System::__linkproc__ LStrClr(&v6);
}
```

## `RGd19DblClick` — `TFormPerforator000001` @ `0x488214`

- Привязан: `FormPerforator000001/Panel1/RGd19` (TEdit) → `OnDblClick`
- Компоненты: `RGd19`, `Label61`, `Action2`

```c
int __fastcall RGd19DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd19 + 100))(this->RGd19, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label61 + 100))(this->Label61, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1560) + 100))(*(_DWORD *)(this + 1560), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1624) + 100))(*(_DWORD *)(this + 1624), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Rgd20DblClick` — `TFormPerforator000001` @ `0x48825c`

- Привязан: `FormPerforator000001/Panel1/Rgd20` (TEdit) → `OnDblClick`
- Компоненты: `Rgd20`, `Label62`, `Action2`

```c
int __fastcall Rgd20DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd20 + 100))(this->Rgd20, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label62 + 100))(this->Label62, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1564) + 100))(*(_DWORD *)(this + 1564), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1628) + 100))(*(_DWORD *)(this + 1628), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Rgd21DblClick` — `TFormPerforator000001` @ `0x4882a4`

- Привязан: `FormPerforator000001/Panel1/Rgd21` (TEdit) → `OnDblClick`
- Компоненты: `Rgd21`, `Label63`, `Action2`

```c
int __fastcall Rgd21DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd21 + 100))(this->Rgd21, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label63 + 100))(this->Label63, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1568) + 100))(*(_DWORD *)(this + 1568), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1632) + 100))(*(_DWORD *)(this + 1632), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Rgd22DblClick` — `TFormPerforator000001` @ `0x4882ec`

- Привязан: `FormPerforator000001/Panel1/Rgd22` (TEdit) → `OnDblClick`
- Компоненты: `Rgd22`, `Label64`, `Action2`

```c
int __fastcall Rgd22DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd22 + 100))(this->Rgd22, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label64 + 100))(this->Label64, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1572) + 100))(*(_DWORD *)(this + 1572), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1636) + 100))(*(_DWORD *)(this + 1636), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Rgd23DblClick` — `TFormPerforator000001` @ `0x488334`

- Привязан: `FormPerforator000001/Panel1/Rgd23` (TEdit) → `OnDblClick`
- Компоненты: `Rgd23`, `Label65`, `Action2`

```c
int __fastcall Rgd23DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd23 + 100))(this->Rgd23, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label65 + 100))(this->Label65, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1576) + 100))(*(_DWORD *)(this + 1576), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1640) + 100))(*(_DWORD *)(this + 1640), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Rgd24DblClick` — `TFormPerforator000001` @ `0x48837c`

- Привязан: `FormPerforator000001/Panel1/Rgd24` (TEdit) → `OnDblClick`
- Компоненты: `Rgd24`, `Label66`, `Action2`

```c
int __fastcall Rgd24DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd24 + 100))(this->Rgd24, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label66 + 100))(this->Label66, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1580) + 100))(*(_DWORD *)(this + 1580), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1644) + 100))(*(_DWORD *)(this + 1644), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Rgd25DblClick` — `TFormPerforator000001` @ `0x4883c4`

- Привязан: `FormPerforator000001/Panel1/Rgd25` (TEdit) → `OnDblClick`
- Компоненты: `Rgd25`, `Label67`, `Action2`

```c
int __fastcall Rgd25DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd25 + 100))(this->Rgd25, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label67 + 100))(this->Label67, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1584) + 100))(*(_DWORD *)(this + 1584), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1648) + 100))(*(_DWORD *)(this + 1648), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `Rgd26DblClick` — `TFormPerforator000001` @ `0x48840c`

- Привязан: `FormPerforator000001/Panel1/Rgd26` (TEdit) → `OnDblClick`
- Компоненты: `Rgd26`, `Label68`, `Action2`

```c
int __fastcall Rgd26DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Rgd26 + 100))(this->Rgd26, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label68 + 100))(this->Label68, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1588) + 100))(*(_DWORD *)(this + 1588), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1652) + 100))(*(_DWORD *)(this + 1652), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `RGd38DblClick` — `TFormPerforator000001` @ `0x488454`

- Привязан: `FormPerforator000001/Panel1/RGd38` (TEdit) → `OnDblClick`
- Компоненты: `RGd38`, `Label81`, `Action2`

```c
int __fastcall RGd38DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd38 + 100))(this->RGd38, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label81 + 100))(this->Label81, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1592) + 100))(*(_DWORD *)(this + 1592), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1656) + 100))(*(_DWORD *)(this + 1656), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `RGd39DblClick` — `TFormPerforator000001` @ `0x48849c`

- Привязан: `FormPerforator000001/Panel1/RGd39` (TEdit) → `OnDblClick`
- Компоненты: `RGd39`, `Label82`, `Action2`

```c
int __fastcall RGd39DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd39 + 100))(this->RGd39, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label82 + 100))(this->Label82, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1596) + 100))(*(_DWORD *)(this + 1596), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1660) + 100))(*(_DWORD *)(this + 1660), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `RGd40DblClick` — `TFormPerforator000001` @ `0x4884e4`

- Привязан: `FormPerforator000001/Panel1/RGd40` (TEdit) → `OnDblClick`
- Компоненты: `RGd40`, `Label83`, `Action2`

```c
int __fastcall RGd40DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd40 + 100))(this->RGd40, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label83 + 100))(this->Label83, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1600) + 100))(*(_DWORD *)(this + 1600), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1664) + 100))(*(_DWORD *)(this + 1664), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `RGd41DblClick` — `TFormPerforator000001` @ `0x48852c`

- Привязан: `FormPerforator000001/Panel1/RGd41` (TEdit) → `OnDblClick`
- Компоненты: `RGd41`, `Label84`, `Action2`

```c
int __fastcall RGd41DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd41 + 100))(this->RGd41, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label84 + 100))(this->Label84, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1604) + 100))(*(_DWORD *)(this + 1604), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1668) + 100))(*(_DWORD *)(this + 1668), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `RGd42DblClick` — `TFormPerforator000001` @ `0x488574`

- Привязан: `FormPerforator000001/Panel1/RGd42` (TEdit) → `OnDblClick`
- Компоненты: `RGd42`, `Label85`, `Action2`

```c
int __fastcall RGd42DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd42 + 100))(this->RGd42, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label85 + 100))(this->Label85, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1608) + 100))(*(_DWORD *)(this + 1608), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1672) + 100))(*(_DWORD *)(this + 1672), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `RGd43DblClick` — `TFormPerforator000001` @ `0x4885bc`

- Привязан: `FormPerforator000001/Panel1/RGd43` (TEdit) → `OnDblClick`
- Компоненты: `RGd43`, `Label86`, `Action2`

```c
int __fastcall RGd43DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd43 + 100))(this->RGd43, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label86 + 100))(this->Label86, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1612) + 100))(*(_DWORD *)(this + 1612), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1676) + 100))(*(_DWORD *)(this + 1676), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `RGd44DblClick` — `TFormPerforator000001` @ `0x488604`

- Привязан: `FormPerforator000001/Panel1/RGd44` (TEdit) → `OnDblClick`
- Компоненты: `RGd44`, `Label87`, `Action2`

```c
int __fastcall RGd44DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd44 + 100))(this->RGd44, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label87 + 100))(this->Label87, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1616) + 100))(*(_DWORD *)(this + 1616), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1680) + 100))(*(_DWORD *)(this + 1680), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `RGd45DblClick` — `TFormPerforator000001` @ `0x48864c`

- Привязан: `FormPerforator000001/Panel1/RGd45` (TEdit) → `OnDblClick`
- Компоненты: `RGd45`, `Label88`, `Action2`

```c
int __fastcall RGd45DblClick(int this)
{
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->RGd45 + 100))(this->RGd45, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(*this->Label88 + 100))(this->Label88, 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1620) + 100))(*(_DWORD *)(this + 1620), 0);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**(_DWORD **)(this + 1684) + 100))(*(_DWORD *)(this + 1684), 0);
  return Actnlist::TCustomAction::SetEnabled(this->Action2, 1);
}
```

## `N13Click` — `TFormPerforator000001` @ `0x488694`

- Привязан: `FormPerforator000001/MainMenu1/N9/N13` (TMenuItem) → `OnClick` — Caption: `&Окно трассировки`; ShortCut: `F11`

```c
int N13Click()
{
  return Forms::TCustomForm::Show(*(Forms::TCustomForm **)off_48B55C);
}
```

## `Action2Execute` — `TFormPerforator000001` @ `0x4886a4`

- Привязан: `FormPerforator000001/ActionList1/Action2` (TAction) → `OnExecute` — Caption: `Action2`
- Компоненты: `Label61`, `RGd19`, `Label62`, `Rgd20`, `Label63`, `Rgd21`, `Label64`, `Rgd22`, `Label65`, `Rgd23`, `Label66`, `Rgd24`, `Label67`, `Rgd25`, `Label68`, `Rgd26`, `Label81`, `RGd38`, `Label82`, `RGd39`, `Label83`, `RGd40`, `Label84`, `RGd41`, `Label85`, `RGd42`, `Label86`, `RGd43`, `Label87`, `RGd44`, `Label88`, `RGd45`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __fastcall Action2Execute(int this)
{
  Controls::TControl **v2; // edi
  int i; // ebx
  Classes::TCollectionItem *v4; // eax
  int v5; // ebx
  Classes::TCollectionItem *v6; // eax
  Classes::TCollectionItem *v7; // eax
  Classes::TCollectionItem *v8; // eax
  Classes::TCollectionItem *v9; // eax
  Classes::TCollectionItem *v10; // eax
  Classes::TCollectionItem *v11; // eax
  Classes::TCollectionItem *v12; // eax
  Classes::TCollectionItem *v13; // eax
  Classes::TCollectionItem *v14; // eax
  Classes::TCollectionItem *v15; // eax
  Classes::TCollectionItem *v16; // eax
  Classes::TCollectionItem *v17; // eax
  Classes::TCollectionItem *v18; // eax
  Classes::TCollectionItem *v19; // eax
  Classes::TCollectionItem *v20; // eax
  Classes::TCollectionItem *v21; // eax
  struct _EXCEPTION_REGISTRATION_RECORD *ExceptionList; // [esp-Ch] [ebp-118h] BYREF
  void *v24; // [esp-8h] [ebp-114h]
  int *v25; // [esp-4h] [ebp-110h]
  void *v26; // [esp+0h] [ebp-10Ch]
  int v27; // [esp+Ch] [ebp-100h] BYREF
  int v28; // [esp+10h] [ebp-FCh] BYREF
  int v29; // [esp+14h] [ebp-F8h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v30; // [esp+18h] [ebp-F4h] BYREF
  int v31; // [esp+1Ch] [ebp-F0h] BYREF
  int v32; // [esp+20h] [ebp-ECh] BYREF
  int v33; // [esp+24h] [ebp-E8h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v34; // [esp+28h] [ebp-E4h] BYREF
  int v35; // [esp+2Ch] [ebp-E0h] BYREF
  int v36; // [esp+30h] [ebp-DCh] BYREF
  int v37; // [esp+34h] [ebp-D8h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v38; // [esp+38h] [ebp-D4h] BYREF
  int v39; // [esp+3Ch] [ebp-D0h] BYREF
  int v40; // [esp+40h] [ebp-CCh] BYREF
  int v41; // [esp+44h] [ebp-C8h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v42; // [esp+48h] [ebp-C4h] BYREF
  int v43; // [esp+4Ch] [ebp-C0h] BYREF
  int v44; // [esp+50h] [ebp-BCh] BYREF
  int v45; // [esp+54h] [ebp-B8h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v46; // [esp+58h] [ebp-B4h] BYREF
  int v47; // [esp+5Ch] [ebp-B0h] BYREF
  int v48; // [esp+60h] [ebp-ACh] BYREF
  int v49; // [esp+64h] [ebp-A8h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v50; // [esp+68h] [ebp-A4h] BYREF
  int v51; // [esp+6Ch] [ebp-A0h] BYREF
  int v52; // [esp+70h] [ebp-9Ch] BYREF
  int v53; // [esp+74h] [ebp-98h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v54; // [esp+78h] [ebp-94h] BYREF
  int v55; // [esp+7Ch] [ebp-90h] BYREF
  int v56; // [esp+80h] [ebp-8Ch] BYREF
  int v57; // [esp+84h] [ebp-88h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v58; // [esp+88h] [ebp-84h] BYREF
  int v59; // [esp+8Ch] [ebp-80h] BYREF
  int v60; // [esp+90h] [ebp-7Ch] BYREF
  int v61; // [esp+94h] [ebp-78h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v62; // [esp+98h] [ebp-74h] BYREF
  int v63; // [esp+9Ch] [ebp-70h] BYREF
  int v64; // [esp+A0h] [ebp-6Ch] BYREF
  int v65; // [esp+A4h] [ebp-68h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v66; // [esp+A8h] [ebp-64h] BYREF
  int v67; // [esp+ACh] [ebp-60h] BYREF
  int v68; // [esp+B0h] [ebp-5Ch] BYREF
  int v69; // [esp+B4h] [ebp-58h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v70; // [esp+B8h] [ebp-54h] BYREF
  int v71; // [esp+BCh] [ebp-50h] BYREF
  int v72; // [esp+C0h] [ebp-4Ch] BYREF
  int v73; // [esp+C4h] [ebp-48h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v74; // [esp+C8h] [ebp-44h] BYREF
  int v75; // [esp+CCh] [ebp-40h] BYREF
  int v76; // [esp+D0h] [ebp-3Ch] BYREF
  int v77; // [esp+D4h] [ebp-38h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v78; // [esp+D8h] [ebp-34h] BYREF
  int v79; // [esp+DCh] [ebp-30h] BYREF
  int v80; // [esp+E0h] [ebp-2Ch] BYREF
  int v81; // [esp+E4h] [ebp-28h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v82; // [esp+E8h] [ebp-24h] BYREF
  int v83; // [esp+ECh] [ebp-20h] BYREF
  int v84; // [esp+F0h] [ebp-1Ch] BYREF
  int v85; // [esp+F4h] [ebp-18h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v86; // [esp+F8h] [ebp-14h] BYREF
  int v87; // [esp+FCh] [ebp-10h] BYREF
  int v88; // [esp+100h] [ebp-Ch] BYREF
  int v89; // [esp+104h] [ebp-8h] BYREF
  struct _EXCEPTION_REGISTRATION_RECORD *v90; // [esp+108h] [ebp-4h] BYREF
  int savedregs; // [esp+10Ch] [ebp+0h] BYREF

  v2 = (Controls::TControl **)off_48B55C;
  v25 = &savedregs;
  v24 = &loc_489150;
  ExceptionList = NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)&ExceptionList);
  (*(void (__fastcall **)(_DWORD, _DWORD))(**((_DWORD **)*v2 + 190) + 216))(
    *((_DWORD *)*v2 + 190),
    **((_DWORD **)*v2 + 190));
  for ( i = 1; i != 17; ++i )
  {
    v4 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), i);
    unknown_libname_632(v4);
  }
  v5 = 1;
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label61 + 80))(this->Label61) == 1 )
  {
    Controls::TControl::GetText(this->RGd19);
    Sysutils::Trim(v89);
    ExceptionList = v90;
    v6 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), 1);
    unknown_libname_632(v6);
    Controls::TControl::GetText(this->RGd19);
    Sysutils::Trim(v87);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", v88);
    v5 = 2;
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label62 + 80))(this->Label62) == 1 )
  {
    Controls::TControl::GetText(this->Rgd20);
    Sysutils::Trim(v85);
    ExceptionList = v86;
    v7 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v7);
    Controls::TControl::GetText(this->Rgd20);
    Sysutils::Trim(v83);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v84);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label63 + 80))(this->Label63) == 1 )
  {
    Controls::TControl::GetText(this->Rgd21);
    Sysutils::Trim(v81);
    ExceptionList = v82;
    v8 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v8);
    Controls::TControl::GetText(this->Rgd21);
    Sysutils::Trim(v79);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v80);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label64 + 80))(this->Label64) == 1 )
  {
    Controls::TControl::GetText(this->Rgd22);
    Sysutils::Trim(v77);
    ExceptionList = v78;
    v9 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v9);
    Controls::TControl::GetText(this->Rgd22);
    Sysutils::Trim(v75);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v76);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label65 + 80))(this->Label65) == 1 )
  {
    Controls::TControl::GetText(this->Rgd23);
    Sysutils::Trim(v73);
    ExceptionList = v74;
    v10 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v10);
    Controls::TControl::GetText(this->Rgd23);
    Sysutils::Trim(v71);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v72);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label66 + 80))(this->Label66) == 1 )
  {
    Controls::TControl::GetText(this->Rgd24);
    Sysutils::Trim(v69);
    ExceptionList = v70;
    v11 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v11);
    Controls::TControl::GetText(this->Rgd24);
    Sysutils::Trim(v67);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v68);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label67 + 80))(this->Label67) == 1 )
  {
    Controls::TControl::GetText(this->Rgd25);
    Sysutils::Trim(v65);
    ExceptionList = v66;
    v12 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v12);
    Controls::TControl::GetText(this->Rgd25);
    Sysutils::Trim(v63);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v64);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label68 + 80))(this->Label68) == 1 )
  {
    Controls::TControl::GetText(this->Rgd26);
    Sysutils::Trim(v61);
    ExceptionList = v62;
    v13 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v13);
    Controls::TControl::GetText(this->Rgd26);
    Sysutils::Trim(v59);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v60);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label81 + 80))(this->Label81) == 1 )
  {
    Controls::TControl::GetText(this->RGd38);
    Sysutils::Trim(v57);
    ExceptionList = v58;
    v14 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v14);
    Controls::TControl::GetText(this->RGd38);
    Sysutils::Trim(v55);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v56);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label82 + 80))(this->Label82) == 1 )
  {
    Controls::TControl::GetText(this->RGd39);
    Sysutils::Trim(v53);
    ExceptionList = v54;
    v15 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v15);
    Controls::TControl::GetText(this->RGd39);
    Sysutils::Trim(v51);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v52);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label83 + 80))(this->Label83) == 1 )
  {
    Controls::TControl::GetText(this->RGd40);
    Sysutils::Trim(v49);
    ExceptionList = v50;
    v16 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v16);
    Controls::TControl::GetText(this->RGd40);
    Sysutils::Trim(v47);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v48);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label84 + 80))(this->Label84) == 1 )
  {
    Controls::TControl::GetText(this->RGd41);
    Sysutils::Trim(v45);
    ExceptionList = v46;
    v17 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v17);
    Controls::TControl::GetText(this->RGd41);
    Sysutils::Trim(v43);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v44);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label85 + 80))(this->Label85) == 1 )
  {
    Controls::TControl::GetText(this->RGd42);
    Sysutils::Trim(v41);
    ExceptionList = v42;
    v18 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v18);
    Controls::TControl::GetText(this->RGd42);
    Sysutils::Trim(v39);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v40);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label86 + 80))(this->Label86) == 1 )
  {
    Controls::TControl::GetText(this->RGd43);
    Sysutils::Trim(v37);
    ExceptionList = v38;
    v19 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v19);
    Controls::TControl::GetText(this->RGd43);
    Sysutils::Trim(v35);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v36);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label87 + 80))(this->Label87) == 1 )
  {
    Controls::TControl::GetText(this->RGd44);
    Sysutils::Trim(v33);
    ExceptionList = v34;
    v20 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v20);
    Controls::TControl::GetText(this->RGd44);
    Sysutils::Trim(v31);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v32);
  }
  if ( (*(unsigned __int8 (__fastcall **)(_DWORD))(*this->Label88 + 80))(this->Label88) == 1 )
  {
    Controls::TControl::GetText(this->RGd45);
    Sysutils::Trim(v29);
    ExceptionList = v30;
    v21 = (Classes::TCollectionItem *)sub_43A168(*(Webcomp::TWebComponentList **)(*((_DWORD *)*v2 + 191) + 520), v5);
    unknown_libname_632(v21);
    Controls::TControl::GetText(this->RGd45);
    Sysutils::Trim(v27);
    System::__linkproc__ LStrAsg("яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя"[v5++], v28);
  }
  "яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя" = v5 - 1;
  if ( v5 > 5 )
    Controls::TControl::SetWidth(*v2, 62 * (v5 - 1) + 40);
  __writefsdword(0, (unsigned int)v24);
  v26 = &loc_48915A;
  System::__linkproc__ LStrClr(&v27);
  System::__linkproc__ LStrClr(&v28);
  System::__linkproc__ LStrClr(&v29);
  System::__linkproc__ LStrClr(&v30);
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
  System::__linkproc__ LStrClr(&v45);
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
  System::__linkproc__ LStrClr(&v59);
  System::__linkproc__ LStrClr(&v60);
  System::__linkproc__ LStrClr(&v61);
  System::__linkproc__ LStrClr(&v62);
  System::__linkproc__ LStrClr(&v63);
  System::__linkproc__ LStrClr(&v64);
  System::__linkproc__ LStrClr(&v65);
  System::__linkproc__ LStrClr(&v66);
  System::__linkproc__ LStrClr(&v67);
  System::__linkproc__ LStrClr(&v68);
  System::__linkproc__ LStrClr(&v69);
  System::__linkproc__ LStrClr(&v70);
  System::__linkproc__ LStrClr(&v71);
  System::__linkproc__ LStrClr(&v72);
  System::__linkproc__ LStrClr(&v73);
  System::__linkproc__ LStrClr(&v74);
  System::__linkproc__ LStrClr(&v75);
  System::__linkproc__ LStrClr(&v76);
  System::__linkproc__ LStrClr(&v77);
  System::__linkproc__ LStrClr(&v78);
  System::__linkproc__ LStrClr(&v79);
  System::__linkproc__ LStrClr(&v80);
  System::__linkproc__ LStrClr(&v81);
  System::__linkproc__ LStrClr(&v82);
  System::__linkproc__ LStrClr(&v83);
  System::__linkproc__ LStrClr(&v84);
  System::__linkproc__ LStrClr(&v85);
  System::__linkproc__ LStrClr(&v86);
  System::__linkproc__ LStrClr(&v87);
  System::__linkproc__ LStrClr(&v88);
  System::__linkproc__ LStrClr(&v89);
  return System::__linkproc__ LStrClr(&v90);
}
```

## `Button1Click` — `TFormPerforator000001` @ `0x489164`

- Привязан: нет DFM-события (RTTI-метод / вспомогательный)

```c
int __fastcall TFormPerforator000001_Button1Click(int this)
{
  return System::__linkproc__ CallDynaInst(this);
}
```

## `N18Click` — `TFormPerforator000001` @ `0x489178`

- Привязан: `FormPerforator000001/MainMenu1/N15/N18` (TMenuItem) → `OnClick` — Caption: `Вариант задания`

```c
int N18Click()
{
  return Forms::TCustomForm::Show(*(Forms::TCustomForm **)off_48B42C);
}
```

## `HeaderControl2MouseMove` — `TFormPerforator000001` @ `0x489188`

- Привязан: `FormPerforator000001/HeaderControl2` (THeaderControl) → `OnMouseMove`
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
  v16[1] = (unsigned int)&loc_4892CA;
  v16[0] = (unsigned int)NtCurrentTeb()->NtTib.ExceptionList;
  __writefsdword(0, (unsigned int)v16);
  System::__linkproc__ LStrLAsg(&v19, *(_DWORD *)(this + 1704));
  v6 = sub_419E38(*(_DWORD *)(this->HeaderControl2 + 520));
  if ( v6 - 1 >= 0 )
  {
    v7 = v6;
    v8 = 0;
    do
    {
      v9 = sub_419E38(*(_DWORD *)(this->HeaderControl2 + 520));
      v10 = (Comctrls::THeaderSection *)sub_43A168(
                                          *(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520),
                                          v9 - 1);
      if ( Comctrls::THeaderSection::GetLeft(v10) < a4
        || (v11 = (Comctrls::THeaderSection *)sub_43A168(
                                                *(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520),
                                                v8),
            Comctrls::THeaderSection::GetLeft(v11) < a4)
        && (v12 = (Comctrls::THeaderSection *)sub_43A168(
                                                *(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520),
                                                v8 + 1),
            Comctrls::THeaderSection::GetLeft(v12) > a4) )
      {
        v13 = sub_43A168(*(Webcomp::TWebComponentList **)(this->HeaderControl2 + 520), v8);
        System::__linkproc__ LStrAsg(this + 1704, *(_DWORD *)(v13 + 12));
      }
      ++v8;
      --v7;
    }
    while ( v7 );
  }
  v18[0] = a4;
  v18[1] = a5;
  System::__linkproc__ LStrCmp(v19, *(_DWORD *)(this + 1704));
  if ( !v14 )
    Forms::TApplication::ActivateHint(*off_48B450[0], v18);
  __writefsdword(0, v16[0]);
  v17 = (int *)&loc_4892D1;
  return System::__linkproc__ LStrClr(&v19);
}
```

## `N16Click` — `TFormPerforator000001` @ `0x4892dc`

- Привязан: `FormPerforator000001/MainMenu1/N15/N16` (TMenuItem) → `OnClick` — Caption: `Содержание`; ShortCut: `F1`
- Строки:
  - `help.chm`

```c
HINSTANCE N16Click()
{
  HWND Handle; // eax

  Handle = (HWND)Controls::TWinControl::GetHandle(*(Controls::TWinControl **)(*off_48B450[0] + 68));
  return ShellExecuteA(Handle, nullptr, "help.chm", nullptr, nullptr, 1);
}
```

## `L11DblClick` — `TFormPerforator000001` @ `0x48930c`

- Привязан: `FormPerforator000001/Panel7/L11` (TLabel) → `OnDblClick` — Caption: `I8 I7 SC1 SC0   `
- Компоненты: `MaskEdit1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall L11DblClick@<eax>(int this@<eax>, int a2@<ebx>, int a3@<edi>, int a4@<esi>)
{
  if ( *(_BYTE *)(this->MaskEdit1 + 87) )
    return MaskEdit1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a2, a3, a4);
  else
    return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
}
```

## `Panel7DblClick` — `TFormPerforator000001` @ `0x489330`

- Привязан: `FormPerforator000001/Panel7` (TPanel) → `OnDblClick`
- Компоненты: `MaskEdit1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall Panel7DblClick@<eax>(int this@<eax>, int a2@<ebx>, int a3@<edi>, int a4@<esi>)
{
  if ( *(_BYTE *)(this->MaskEdit1 + 87) )
    return MaskEdit1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a2, a3, a4);
  else
    return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
}
```

## `L1DblClick` — `TFormPerforator000001` @ `0x489354`

- Привязан: `FormPerforator000001/Panel7/L1` (TLabel) → `OnDblClick` — Caption: `  Микрокод                     Вид сдвига`
- Компоненты: `MaskEdit1`
- Строки:
  - `яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя`

```c
int __usercall L1DblClick@<eax>(int this@<eax>, int a2@<ebx>, int a3@<edi>, int a4@<esi>)
{
  if ( *(_BYTE *)(this->MaskEdit1 + 87) )
    return MaskEdit1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя", a2, a3, a4);
  else
    return ListBox1DblClick(*(int *)"яяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяяя");
}
```

## `SpeedButton1Click` — `TFormPerforator000001` @ `0x489378`

- Привязан: `FormPerforator000001/SpeedButton1` (TSpeedButton) → `OnClick` — Hint: `Сброс|Сброс`

```c
// attributes: thunk
int __fastcall TFormPerforator000001_SpeedButton1Click(Controls::TControl **this)
{
  return MenuResetClick(this);
}
```

## `SBBreakPointClick` — `TFormPerforator000001` @ `0x489380`

- Привязан: `FormPerforator000001/SBBreakPoint` (TSpeedButton) → `OnClick` — Hint: `Точка останова|Поставить точку останова в текущей позиции`

```c
// attributes: thunk
int __fastcall SBBreakPointClick(int this)
{
  return MenuSetBreakpointClick(this);
}
```

## `N10Click` — `TFormPerforator000001` @ `0x489388`

- Привязан: `FormPerforator000001/MainMenu1/N15/N10` (TMenuItem) → `OnClick` — Caption: `Вопросы`

```c
int N10Click()
{
  return (*(int (__fastcall **)(_DWORD))(*(_DWORD *)*off_48B59C + 236))(*off_48B59C);
}
```
