object FormPerforator000000: TFormPerforator000000
  Left = 197
  Top = 129
  Width = 700
  Height = 491
  HorzScrollBar.Visible = False
  VertScrollBar.Visible = False
  Caption = 'Имитатор микропрограммируемого микропроцессора'
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'MS Sans Serif'
  Font.Style = []
  Menu = MainMenu1
  OldCreateOrder = True
  Position = poScreenCenter
  Scaled = False
  OnClose = FormClose
  OnCreate = FormCreate
  OnResize = FormResize
  PixelsPerInch = 96
  TextHeight = 13
  object Bevel1: TBevel
    Left = 0
    Top = 0
    Width = 692
    Height = 9
    Shape = bsTopLine
  end
  object PageControl1: TPageControl
    Left = 0
    Top = 15
    Width = 2000
    Height = 2000
    ActivePage = TabSheet1
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clBlack
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    ParentFont = False
    TabOrder = 0
    TabStop = False
    OnChange = PageControl1Change
    object TabSheet1: TTabSheet
      Caption = 'ОУ и УУ'
      object HeaderControl1: THeaderControl
        Left = 0
        Top = 0
        Width = 540
        Height = 17
        Cursor = crArrow
        Align = alNone
        Sections = <
          item
            Alignment = taCenter
            AllowClick = False
            ImageIndex = -1
            MaxWidth = 28
            MinWidth = 28
            Text = '№'
            Width = 28
          end
          item
            Alignment = taCenter
            AllowClick = False
            ImageIndex = -1
            MaxWidth = 33
            MinWidth = 33
            Text = 'МИ'
            Width = 33
          end
          item
            Alignment = taCenter
            AllowClick = False
            ImageIndex = -1
            MaxWidth = 38
            MinWidth = 38
            Text = 'РЗУ'
            Width = 38
          end
          item
            Alignment = taCenter
            AllowClick = False
            ImageIndex = -1
            MaxWidth = 84
            MinWidth = 84
            Text = 'Упр. АЛУ'
            Width = 84
          end
          item
            Alignment = taCenter
            AllowClick = False
            ImageIndex = -1
            MaxWidth = 95
            MinWidth = 95
            Text = 'Упр. ОЗУ'
            Width = 95
          end
          item
            Alignment = taCenter
            AllowClick = False
            ImageIndex = -1
            MaxWidth = 41
            MinWidth = 41
            Text = 'Шина'
            Width = 41
          end
          item
            Alignment = taCenter
            AllowClick = False
            ImageIndex = -1
            MaxWidth = 30
            MinWidth = 30
            Text = 'МИ'
            Width = 30
          end
          item
            Alignment = taCenter
            AllowClick = False
            ImageIndex = -1
            MaxWidth = 82
            MinWidth = 82
            Text = 'Упр. усл.'
            Width = 82
          end
          item
            Alignment = taCenter
            AllowClick = False
            ImageIndex = -1
            MaxWidth = 109
            MinWidth = 109
            Text = 'Упр. УУ'
            Width = 109
          end
        >
      end
      object HeaderControl2: THeaderControl
        Left = 0
        Top = 17
        Width = 540
        Height = 17
        Cursor = crArrow
        Align = alNone
        HotTrack = True
        Sections = <
          item
            Alignment = taCenter
            AllowClick = False
            ImageIndex = -1
            MaxWidth = 28
            MinWidth = 28
            Text = 'МК'
            Width = 28
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 33
            MinWidth = 33
            Text = 'I8-0'
            Width = 33
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 19
            MinWidth = 19
            Text = 'A'
            Width = 19
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 19
            MinWidth = 19
            Text = 'B'
            Width = 19
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 25
            MinWidth = 25
            Text = 'C0'
            Width = 25
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 33
            MinWidth = 33
            Text = '^0E'
            Width = 33
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 26
            MinWidth = 26
            Text = 'SC'
            Width = 26
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 32
            MinWidth = 32
            Text = '^CS'
            Width = 32
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 29
            MinWidth = 29
            Text = '^W'
            Width = 29
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 34
            MinWidth = 34
            Text = '^EA'
            Width = 34
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 41
            MinWidth = 41
            Text = 'D11-0'
            Width = 41
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 30
            MinWidth = 30
            Text = 'I3-0'
            Width = 30
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 23
            MinWidth = 23
            Text = 'A'
            Width = 23
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 20
            MinWidth = 20
            Text = 'U'
            Width = 20
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 39
            MinWidth = 39
            Text = '^CCE'
            Width = 39
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 27
            MinWidth = 27
            Text = 'CO'
            Width = 27
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 40
            MinWidth = 40
            Text = '^RLD'
            Width = 40
          end
          item
            Alignment = taCenter
            ImageIndex = -1
            MaxWidth = 42
            MinWidth = 42
            Text = '^OE'
            Width = 42
          end
        >
        OnSectionClick = HeaderControl2SectionClick
        ShowHint = True
        ParentShowHint = False
        OnMouseMove = HeaderControl2MouseMove
      end
      object Panel1: TPanel
        Left = 0
        Top = 110
        Width = 2000
        Height = 2000
        BevelOuter = bvNone
        TabOrder = 2
        object Bevel3: TBevel
          Left = 342
          Top = 19
          Width = 5
          Height = 264
          Shape = bsLeftLine
        end
        object Label58: TLabel
          Left = 70
          Top = 31
          Width = 65
          Height = 13
          Caption = 'РЗУ (R0-R7):'
        end
        object Label59: TLabel
          Left = 229
          Top = 31
          Width = 71
          Height = 13
          Caption = 'РЗУ (R8-R15):'
        end
        object Label80: TLabel
          Left = 20
          Top = 158
          Width = 10
          Height = 13
          Caption = 'Y:'
        end
        object Label98: TLabel
          Left = 181
          Top = 158
          Width = 18
          Height = 13
          Caption = 'PQ:'
        end
        object Label99: TLabel
          Left = 22
          Top = 178
          Width = 7
          Height = 13
          Caption = 'Z'
        end
        object Label100: TLabel
          Left = 52
          Top = 178
          Width = 18
          Height = 13
          Caption = 'F15'
        end
        object Label101: TLabel
          Left = 88
          Top = 178
          Width = 23
          Height = 13
          Caption = 'OVR'
        end
        object Label102: TLabel
          Left = 132
          Top = 178
          Width = 19
          Height = 13
          Caption = 'C16'
        end
        object Label103: TLabel
          Left = 178
          Top = 178
          Width = 21
          Height = 13
          Caption = 'PR0'
        end
        object Label104: TLabel
          Left = 215
          Top = 178
          Width = 27
          Height = 13
          Caption = 'PR15'
        end
        object Label106: TLabel
          Left = 257
          Top = 178
          Width = 21
          Height = 13
          Caption = 'PQ0'
        end
        object Label108: TLabel
          Left = 293
          Top = 178
          Width = 27
          Height = 13
          Caption = 'PQ15'
        end
        object Label110: TLabel
          Left = 25
          Top = 206
          Width = 40
          Height = 13
          Caption = 'Шина Y:'
        end
        object Label111: TLabel
          Left = 32
          Top = 226
          Width = 33
          Height = 13
          Caption = 'РСМК:'
        end
        object Label112: TLabel
          Left = 28
          Top = 246
          Width = 37
          Height = 13
          Caption = 'РА/СЦ:'
        end
        object Label113: TLabel
          Left = 9
          Top = 266
          Width = 20
          Height = 13
          Caption = '^PE'
          Transparent = True
        end
        object Label114: TLabel
          Left = 49
          Top = 266
          Width = 22
          Height = 13
          Caption = '^ME'
        end
        object Label115: TLabel
          Left = 93
          Top = 266
          Width = 20
          Height = 13
          Caption = '^VE'
        end
        object Label116: TLabel
          Left = 137
          Top = 266
          Width = 18
          Height = 13
          Caption = '^FL'
        end
        object Label117: TLabel
          Left = 240
          Top = 198
          Width = 24
          Height = 13
          Caption = 'Стек'
        end
        object Panel3: TPanel
          Left = 344
          Top = 32
          Width = 343
          Height = 300
          BevelOuter = bvNone
          Ctl3D = True
          ParentCtl3D = False
          TabOrder = 22
          object Label16: TLabel
            Left = 22
            Top = 174
            Width = 40
            Height = 13
            Caption = 'Шина Y:'
          end
          object Label18: TLabel
            Left = 7
            Top = 234
            Width = 20
            Height = 13
            Caption = '^PE'
            Transparent = True
          end
          object Label19: TLabel
            Left = 47
            Top = 234
            Width = 22
            Height = 13
            Caption = '^ME'
          end
          object Label20: TLabel
            Left = 91
            Top = 234
            Width = 20
            Height = 13
            Caption = '^VE'
          end
          object Label21: TLabel
            Left = 135
            Top = 234
            Width = 18
            Height = 13
            Caption = '^FL'
          end
          object Label22: TLabel
            Left = 29
            Top = 194
            Width = 33
            Height = 13
            Caption = 'РСМК:'
          end
          object Label23: TLabel
            Left = 25
            Top = 214
            Width = 37
            Height = 13
            Caption = 'РА/СЦ:'
          end
          object Label24: TLabel
            Left = 245
            Top = 166
            Width = 24
            Height = 13
            Caption = 'Стек'
          end
          object Label69: TLabel
            Left = 67
            Top = -1
            Width = 65
            Height = 13
            Caption = 'РЗУ (R0-R7):'
          end
          object Label70: TLabel
            Left = 183
            Top = 126
            Width = 18
            Height = 13
            Caption = 'PQ:'
          end
          object Label97: TLabel
            Left = 235
            Top = -1
            Width = 71
            Height = 13
            Caption = 'РЗУ (R8-R15):'
          end
          object Label12: TLabel
            Left = 21
            Top = 126
            Width = 10
            Height = 13
            Caption = 'Y:'
          end
          object Label50: TLabel
            Left = 23
            Top = 146
            Width = 7
            Height = 13
            Caption = 'Z'
          end
          object Label51: TLabel
            Left = 53
            Top = 146
            Width = 18
            Height = 13
            Caption = 'F15'
          end
          object Label52: TLabel
            Left = 89
            Top = 146
            Width = 23
            Height = 13
            Caption = 'OVR'
          end
          object Label53: TLabel
            Left = 133
            Top = 146
            Width = 19
            Height = 13
            Caption = 'C16'
          end
          object Label54: TLabel
            Left = 181
            Top = 146
            Width = 21
            Height = 13
            Caption = 'PR0'
          end
          object Label55: TLabel
            Left = 217
            Top = 146
            Width = 27
            Height = 13
            Caption = 'PR15'
          end
          object Label56: TLabel
            Left = 259
            Top = 146
            Width = 21
            Height = 13
            Caption = 'PQ0'
          end
          object Label57: TLabel
            Left = 295
            Top = 146
            Width = 27
            Height = 13
            Caption = 'PQ15'
          end
          object pRSMK2: TPanel
            Left = 65
            Top = 191
            Width = 105
            Height = 20
            Hint = 'Регистр счетчика микрокоманд'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '123456789012'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 0
          end
          object pRASC2: TPanel
            Left = 65
            Top = 211
            Width = 105
            Height = 20
            Hint = 'Регистр адреса/счетчик циклов'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '123456789012'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 1
          end
          object pStack2: TPanel
            Left = 203
            Top = 178
            Width = 105
            Height = 73
            Hint = 'Стек УУ'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            TabOrder = 2
          end
          object pPE2: TPanel
            Left = 31
            Top = 231
            Width = 13
            Height = 20
            Hint = 'Разрешение выходов РМК'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 3
          end
          object pME2: TPanel
            Left = 73
            Top = 231
            Width = 13
            Height = 20
            Hint = 'Разрешение выходов ПНА'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 4
          end
          object pVE2: TPanel
            Left = 115
            Top = 231
            Width = 13
            Height = 20
            Hint = 'Разрешение выходов ПВА'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 5
          end
          object pFL2: TPanel
            Left = 157
            Top = 231
            Width = 13
            Height = 20
            Hint = 'Признак переполнения стека'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 6
          end
          object pBusY2: TPanel
            Left = 65
            Top = 171
            Width = 105
            Height = 20
            Hint = 'Выходная шина адреса'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '123456789012'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 7
          end
          object pRegs22: TPanel
            Left = 203
            Top = 13
            Width = 134
            Height = 110
            Hint = 'Регистры АЛУ'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            ParentShowHint = False
            ShowHint = True
            TabOrder = 8
          end
          object pRegs12: TPanel
            Left = 33
            Top = 13
            Width = 134
            Height = 110
            Hint = 'Регистры АЛУ'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            ParentShowHint = False
            ShowHint = True
            TabOrder = 9
          end
          object pPQ2: TPanel
            Left = 203
            Top = 123
            Width = 134
            Height = 20
            Hint = 'Регистр PQ'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '1234567890123456'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 10
          end
          object pALUBusY2: TPanel
            Left = 33
            Top = 123
            Width = 134
            Height = 20
            Hint = 'Выходная шина АЛУ'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '1234567890123456'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 11
          end
          object pZ2: TPanel
            Left = 33
            Top = 143
            Width = 13
            Height = 20
            Hint = 'Признак нулевого результата ОУ'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 12
          end
          object pF2: TPanel
            Left = 73
            Top = 143
            Width = 13
            Height = 20
            Hint = 'Знак результата операции ОУ'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 13
          end
          object pOVR2: TPanel
            Left = 113
            Top = 143
            Width = 13
            Height = 20
            Hint = 'Признак переполнения ОУ'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 14
          end
          object pC2: TPanel
            Left = 154
            Top = 143
            Width = 13
            Height = 20
            Hint = 'Перенос из ОУ'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 15
          end
          object pPR02: TPanel
            Left = 203
            Top = 143
            Width = 13
            Height = 20
            Hint = 'Сигналы сдвига'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 16
          end
          object pPR152: TPanel
            Left = 245
            Top = 143
            Width = 13
            Height = 20
            Hint = 'Сигналы сдвига'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 17
          end
          object pPQ02: TPanel
            Left = 281
            Top = 143
            Width = 13
            Height = 20
            Hint = 'Сигналы сдвига'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 18
          end
          object pPQ152: TPanel
            Left = 323
            Top = 143
            Width = 13
            Height = 20
            Hint = 'Сигналы сдвига'
            BevelOuter = bvNone
            BorderStyle = bsSingle
            Caption = '0'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            ParentShowHint = False
            ShowHint = True
            TabOrder = 19
          end
        end
        object pBeforeTitle: TPanel
          Left = 0
          Top = 17
          Width = 340
          Height = 14
          Hint = 'Состояние регистров и шин УУ до выполнения микрокоманды'
          Caption = 'До выполнения микрокоманды'
          ParentShowHint = False
          ShowHint = True
          TabOrder = 0
        end
        object pAfterTitle: TPanel
          Left = 345
          Top = 17
          Width = 340
          Height = 14
          Hint = 'Состояние регистров и шин УУ после выполнения микрокоманды'
          Caption = 'После выполнения микрокоманды'
          ParentShowHint = False
          ShowHint = True
          TabOrder = 1
        end
        object pRegs11: TPanel
          Left = 32
          Top = 45
          Width = 134
          Height = 110
          Hint = 'Регистры АЛУ'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          ParentShowHint = False
          ShowHint = True
          TabOrder = 2
        end
        object pRegs21: TPanel
          Left = 200
          Top = 45
          Width = 134
          Height = 110
          Hint = 'Регистры АЛУ'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          ParentShowHint = False
          ShowHint = True
          TabOrder = 3
        end
        object pALUBusY1: TPanel
          Left = 32
          Top = 155
          Width = 134
          Height = 20
          Hint = 'Выходная шина АЛУ'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '1234567890123456'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 4
          object Label60: TLabel
            Left = 16
            Top = 64
            Width = 56
            Height = 16
            Caption = 'Label32'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
          end
        end
        object pPQ1: TPanel
          Left = 200
          Top = 155
          Width = 134
          Height = 20
          Hint = 'Регистр PQ'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '1234567890123456'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 5
          object Label71: TLabel
            Left = 16
            Top = 64
            Width = 56
            Height = 16
            Caption = 'Label32'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
          end
        end
        object pZ1: TPanel
          Left = 32
          Top = 175
          Width = 13
          Height = 20
          Hint = 'Признак нулевого результата ОУ'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 6
        end
        object pF1: TPanel
          Left = 72
          Top = 175
          Width = 13
          Height = 20
          Hint = 'Знак результата операции ОУ'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 7
        end
        object pOVR1: TPanel
          Left = 112
          Top = 175
          Width = 13
          Height = 20
          Hint = 'Признак переполнения ОУ'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 8
        end
        object pC1: TPanel
          Left = 153
          Top = 175
          Width = 13
          Height = 20
          Hint = 'Перенос из ОУ'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 9
        end
        object pPR01: TPanel
          Left = 200
          Top = 175
          Width = 13
          Height = 20
          Hint = 'Сигналы сдвига'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 10
        end
        object pPR151: TPanel
          Left = 243
          Top = 175
          Width = 13
          Height = 20
          Hint = 'Сигналы сдвига'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 11
        end
        object pPQ01: TPanel
          Left = 279
          Top = 175
          Width = 13
          Height = 20
          Hint = 'Сигналы сдвига'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 12
        end
        object pPQ151: TPanel
          Left = 321
          Top = 175
          Width = 13
          Height = 20
          Hint = 'Сигналы сдвига'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 13
        end
        object pBusY1: TPanel
          Left = 67
          Top = 203
          Width = 105
          Height = 20
          Hint = 'Выходная шина адреса'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '123456789012'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 14
        end
        object pRSMK1: TPanel
          Left = 67
          Top = 223
          Width = 105
          Height = 20
          Hint = 'Регистр счетчика микрокоманд'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '123456789012'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 15
        end
        object pRASC1: TPanel
          Left = 67
          Top = 243
          Width = 105
          Height = 20
          Hint = 'Регистр адреса/счетчик циклов'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '123456789012'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 16
        end
        object pPE1: TPanel
          Left = 33
          Top = 263
          Width = 13
          Height = 20
          Hint = 'Разрешение выходов РМК'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 17
        end
        object pME1: TPanel
          Left = 75
          Top = 263
          Width = 13
          Height = 20
          Hint = 'Разрешение выходов ПНА'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 18
        end
        object pVE1: TPanel
          Left = 117
          Top = 263
          Width = 13
          Height = 20
          Hint = 'Разрешение выходов ПВА'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 19
        end
        object pFL1: TPanel
          Left = 159
          Top = 263
          Width = 13
          Height = 20
          Hint = 'Признак переполнения стека'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Caption = '0'
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          ParentShowHint = False
          ShowHint = True
          TabOrder = 20
        end
        object pStack1: TPanel
          Left = 200
          Top = 210
          Width = 105
          Height = 73
          Hint = 'Стек УУ'
          BevelOuter = bvNone
          BorderStyle = bsSingle
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clBlack
          Font.Height = -11
          Font.Name = 'Fixedsys'
          Font.Style = []
          ParentFont = False
          TabOrder = 21
        end
        object Panel9: TPanel
          Left = 0
          Top = 197
          Width = 625
          Height = 2
          BevelOuter = bvNone
          TabOrder = 23
          object Bevel2: TBevel
            Left = 0
            Top = 0
            Width = 625
            Height = 2
            Shape = bsTopLine
          end
        end
        object Panel2: TPanel
          Left = 0
          Top = 1
          Width = 685
          Height = 16
          Hint = 'Состояние регистров и шин УУ до выполнения микрокоманды'
          ParentShowHint = False
          ShowHint = True
          TabOrder = 24
          object lMKExec: TLabel
            Left = 3
            Top = 0
            Width = 56
            Height = 16
            Caption = 'lMKExec'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clBlack
            Font.Height = -11
            Font.Name = 'Fixedsys'
            Font.Style = []
            ParentFont = False
            Transparent = True
          end
        end
      end
      object MKMemo1: TMKMemo
        Left = 0
        Top = 33
        Width = 540
        Height = 24
        Hint = 'Щелкните здесь два раза|Микропрограмма УУ'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clBlack
        Font.Height = -11
        Font.Name = 'Fixedsys'
        Font.Style = []
        HideSelection = False
        Lines.Strings = ['NN: ... . .  .   .  ..| .   .   . | ...  .  .. .   .   .   .   .']
        ParentFont = False
        ParentShowHint = False
        PopupMenu = PopupMenu1
        ScrollBars = ssVertical
        ShowHint = True
        TabOrder = 3
        WantReturns = False
        WordWrap = False
        OnDblClick = MKMemo1DblClick
      end
      object pHelp: TPanel
        Left = 0
        Top = 78
        Width = 540
        Height = 32
        BevelOuter = bvLowered
        TabOrder = 4
        object lDecHelp1: TLabel
          Left = 5
          Top = 1
          Width = 50
          Height = 13
          Hint = 'Расшифровка смысла микрокоманды'
          Caption = 'lDecHelp1'
          ParentShowHint = False
          ShowHint = True
          Transparent = True
        end
        object lOZUhelp: TLabel
          Left = 186
          Top = 1
          Width = 89
          Height = 13
          Alignment = taCenter
          AutoSize = False
          Caption = 'lOZUhelp'
          Transparent = True
        end
        object Bevel10: TBevel
          Left = 182
          Top = 1
          Width = 2
          Height = 15
          Shape = bsLeftLine
        end
        object lUUHelp: TLabel
          Left = 283
          Top = 1
          Width = 40
          Height = 13
          Caption = 'lUUHelp'
          Transparent = True
        end
        object Bevel11: TBevel
          Left = 278
          Top = 1
          Width = 2
          Height = 15
          Shape = bsRightLine
        end
        object Bevel4: TBevel
          Left = 0
          Top = 15
          Width = 540
          Height = 4
          Shape = bsTopLine
        end
        object lDecHelp2: TLabel
          Left = 5
          Top = 17
          Width = 50
          Height = 13
          Caption = 'lDecHelp2'
          Transparent = True
        end
      end
      object Edit1: TEdit
        Left = 0
        Top = 57
        Width = 540
        Height = 21
        Hint = 'Комментарии к микрокоманде'
        ParentShowHint = False
        ShowHint = True
        TabOrder = 5
        OnEnter = Edit1Enter
        OnExit = Edit1Exit
        OnKeyDown = Edit1KeyDown
        OnKeyUp = Edit1KeyUp
        OnMouseDown = Edit1MouseDown
        OnMouseUp = Edit1MouseUp
      end
      object Panel4: TPanel
        Left = 94
        Top = 27
        Width = 507
        Height = 38
        BorderWidth = 2
        TabOrder = 6
        Visible = False
        OnDblClick = Panel4DblClick
        object L1: TLabel
          Left = 2
          Top = 1
          Width = 501
          Height = 13
          Caption = ' Код         РЗУ                       PQ              Вых.      СДА            CP              Код  Операция Код Источник'
          OnDblClick = L1DblClick
        end
        object L11: TLabel
          Left = 3
          Top = 13
          Width = 501
          Height = 13
          Caption = 'I8-6  сдвиг  загрузка   сдвиг   загрузка   Y   PR0   PR7   PQ0   PQ7       I5-3       АЛУ       I2-0    R    S  '
          OnDblClick = L11DblClick
        end
        object ListBox1: TListBox
          Left = 3
          Top = 28
          Width = 350
          Height = 129
          Columns = 2
          Font.Charset = DEFAULT_CHARSET
          Font.Color = clWindowText
          Font.Height = -11
          Font.Name = 'MS Sans Serif'
          Font.Style = []
          ItemHeight = 13
          Items.Strings = ['  R0', '  R1  ', '  R2', '  R3', '  R4', '  R5  ', '  R6', '  R7', '  R8', '  R9  ', '  R10', '  R11', '  R12', '  R13', '  R14', '  R15']
          ParentFont = False
          TabOrder = 0
          OnDblClick = ListBox1DblClick
          OnKeyPress = ListBox1KeyPress
        end
        object ComboBox1: TComboBox
          Left = 8
          Top = 32
          Width = 73
          Height = 21
          Style = csDropDownList
          ItemHeight = 13
          ItemIndex = 0
          TabOrder = 1
          Text = '00:'
          OnDblClick = ComboBox1DblClick
          OnKeyPress = ComboBox1KeyPress
          Items.Strings = ['00:', '01:', '02:', '03:', '04:', '06:', '07:', '08:', '09:', '0A:', '0B:', '0C:', '0D:', '0E:', '0F:', '10:', '11:', '12:', '13:', '14:', '16:', '17:', '18:', '19:', '1A:', '1B:', '1C:', '1D:', '1E:', '1F:', '20:', '21:', '22:', '23:', '24:', '26:', '27:', '28:', '29:', '2A:', '2B:', '2C:', '2D:', '2E:', '2F:', '30:', '31:', '32:', '33:', '34:', '36:', '37:', '38:', '39:', '3A:', '3B:', '3C:', '3D:', '3E:', '3F:', '40:', '41:', '42:', '43:', '44:', '46:', '47:', '48:', '49:', '4A:', '4B:', '4C:', '4D:', '4E:', '4F:', '50:', '51:', '52:', '53:', '54:', '56:', '57:', '58:', '59:', '5A:', '5B:', '5C:', '5D:', '5E:', '5F:', '60:', '61:', '62:', '63:', '64:', '66:', '67:', '68:', '69:', '6A:', '6B:', '6C:', '6D:', '6E:', '6F:', '70:', '71:', '72:', '73:', '74:', '76:', '77:', '78:', '79:', '7A:', '7B:', '7C:', '7D:', '7E:', '7F:', '80:', '81:', '82:', '83:', '84:', '86:', '87:', '88:', '89:', '8A:', '8B:', '8C:', '8D:', '8E:', '8F:', '90:', '91:', '92:', '93:', '94:', '96:', '97:', '98:', '99:', '9A:', '9B:', '9C:', '9D:', '9E:', '9F:', 'A0:', 'A1:', 'A2:', 'A3:', 'A4:', 'A6:', 'A7:', 'A8:', 'A9:', 'AA:', 'AB:', 'AC:', 'AD:', 'AE:', 'AF:', 'B0:', 'B1:', 'B2:', 'B3:', 'B4:', 'B6:', 'B7:', 'B8:', 'B9:', 'BA:', 'BB:', 'BC:', 'BD:', 'BE:', 'BF:', 'C0:', 'C1:', 'C2:', 'C3:', 'C4:', 'C6:', 'C7:', 'C8:', 'C9:', 'CA:', 'CB:', 'CC:', 'CD:', 'CE:', 'CF:', 'D0:', 'D1:', 'D2:', 'D3:', 'D4:', 'D6:', 'D7:', 'D8:', 'D9:', 'DA:', 'DB:', 'DC:', 'DD:', 'DE:', 'DF:', 'E0:', 'E1:', 'E2:', 'E3:', 'E4:', 'E6:', 'E7:', 'E8:', 'E9:', 'EA:', 'EB:', 'EC:', 'ED:', 'EE:', 'EF:', 'F0:', 'F1:', 'F2:', 'F3:', 'F4:', 'F6:', 'F7:', 'F8:', 'F9:', 'FA:', 'FB:', 'FC:', 'FD:', 'FE:', 'FF:']
        end
        object ListBox2: TListBox
          Left = 355
          Top = 32
          Width = 86
          Height = 137
          ItemHeight = 13
          Items.Strings = [' 0     R+S+C0', ' 1     S-R-1+C0', ' 2     R-S-1+C0', ' 3     R or S', ' 4     R and S', ' 5     ^R and S', ' 6     R xor S', ' 7     ^(R xor S)']
          TabOrder = 2
          OnDblClick = ListBox2DblClick
          OnKeyPress = ListBox2KeyPress
        end
        object ListBox3: TListBox
          Left = 443
          Top = 32
          Width = 62
          Height = 129
          ItemHeight = 13
          Items.Strings = [' 0     A    Q', ' 1     A    B', ' 2     0    Q', ' 3     0    B', ' 4     0    A', ' 5     D    A', ' 6     D    Q', ' 7     D    0']
          TabOrder = 3
          OnDblClick = ListBox3DblClick
          OnKeyPress = ListBox3KeyPress
        end
        object ListBox4: TListBox
          Left = 296
          Top = 8
          Width = 25
          Height = 17
          ItemHeight = 13
          TabOrder = 4
          Visible = False
        end
      end
    end
    object TabSheet2: TTabSheet
      Caption = 'ОЗУ, ПНА и  ПА'
      object MKMemo2: TMKMemo
        Left = 5
        Top = 18
        Width = 364
        Height = 368
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clBlack
        Font.Height = -11
        Font.Name = 'Fixedsys'
        Font.Style = []
        Lines.Strings = ['NN: 1111111111111111 |$$$$$$$$$$$$$$$$$$$$']
        ParentFont = False
        ParentShowHint = False
        PopupMenu = PopupMenu1
        ScrollBars = ssVertical
        ShowHint = True
        TabOrder = 0
        WantReturns = False
        WordWrap = False
      end
      object MKMemo3: TMKMemo
        Left = 376
        Top = 18
        Width = 120
        Height = 367
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clBlack
        Font.Height = -11
        Font.Name = 'Fixedsys'
        Font.Style = []
        Lines.Strings = ['NN: 12345678']
        ParentFont = False
        ParentShowHint = False
        PopupMenu = PopupMenu1
        ScrollBars = ssVertical
        ShowHint = True
        TabOrder = 1
        WantReturns = False
        WordWrap = False
      end
      object MKMemo4: TMKMemo
        Left = 503
        Top = 18
        Width = 120
        Height = 367
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clBlack
        Font.Height = -11
        Font.Name = 'Fixedsys'
        Font.Style = []
        Lines.Strings = ['NN: 12345678']
        ParentFont = False
        ParentShowHint = False
        PopupMenu = PopupMenu1
        ScrollBars = ssVertical
        ShowHint = True
        TabOrder = 2
        WantReturns = False
        WordWrap = False
      end
      object Panel5: TPanel
        Left = 5
        Top = 1
        Width = 176
        Height = 17
        Caption = 'ОЗУ'
        ParentShowHint = False
        ShowHint = True
        TabOrder = 3
      end
      object Panel6: TPanel
        Left = 376
        Top = 1
        Width = 120
        Height = 17
        Caption = 'ПНА'
        ParentShowHint = False
        ShowHint = True
        TabOrder = 4
      end
      object Panel7: TPanel
        Left = 503
        Top = 1
        Width = 119
        Height = 17
        Caption = 'ПА'
        ParentShowHint = False
        ShowHint = True
        TabOrder = 5
      end
      object Panel8: TPanel
        Left = 181
        Top = 1
        Width = 188
        Height = 17
        Caption = 'Комментарии'
        ParentShowHint = False
        ShowHint = True
        TabOrder = 6
      end
    end
  end
  object Panel39: TPanel
    Left = 161
    Top = 6
    Width = 528
    Height = 25
    BevelOuter = bvNone
    TabOrder = 1
    object SBClear: TSpeedButton
      Left = 137
      Top = 0
      Width = 25
      Height = 25
      Hint = 'Очистить выделенное|Обнулить выделенную часть микропрограммы'
      Glyph.Data = {06020000424d0602000000000000760000002800000028000000140000000100040000000000900100000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff00333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333f333f33333333333333333333333333333333333f33fff33f3333333333333333333333333333333ffffffffff3333333333333333333ffff3333333ffffffff811133333333333333338888ff333333fffffff89dd51333333333333338f3388ff33333fffffff9d9dd5133333333333338f33388ff3333ffffff3d9f9dd503333333333338f333388ff333ff3fff39dfd9d0603333333333383f333888ff33f333f3339dfd024603333333333383f388888ff3f333333339d0a2246033333333333838388888ff33333333330aba220803333333333383f388888f333333333330aba048803333333333383f3888883333333333330a07b48833333333333383833888333333333333307fbb48333333333333383f3388333333333333330ffbb43333333333333383f3383333333333333330ffbb33333333333333383f3333333333333333330ffb33333333333333338333}
      NumGlyphs = 2
      ParentShowHint = False
      ShowHint = True
      OnClick = SBClearClick
    end
    object SBSave: TSpeedButton
      Left = 27
      Top = 0
      Width = 25
      Height = 25
      Hint = 'Сохранить микропрограмму|Записать микропрограмму из окна редактирования в файл'
      Glyph.Data = {06020000424d0602000000000000760000002800000028000000140000000100040000000000900100000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff00333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333ffffffffffff3333338000000000000833333338888888888883f333330cc08ccf770cc03333338f38f333338f38f333330cc08ccf770cc03333338f38f333338f38f333330cc07887770cc03333338f38ffffff8338f333330cc60000006cc03333338f338888883338f333330cccccccccccc03333338f33ffffffff38f333330c6000000006c03333338f3888888883f8f333330c0ffffffff0c03333338f8f33333338f8f333330c0ffffffff0c03333338f8f33333338f8f333330c0ffffffff0c03333338f8f33333338f8f333330c0ffffffff0c03333338f8f33333338f8f33333000ffffffff0003333338f8f33333338f8f333330c0ffffffff0c03333338f8ffffffff8f83333338000000000000833333338888888888883333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333}
      NumGlyphs = 2
      ParentShowHint = False
      ShowHint = True
      OnClick = SBSaveClick
    end
    object SBCopy: TSpeedButton
      Left = 62
      Top = 0
      Width = 25
      Height = 25
      Hint = 'Копировать в буфер|Копировать выделенной части микропрограммы в буфер'
      Enabled = False
      Glyph.Data = {06020000424d0602000000000000760000002800000028000000140000000100040000000000900100000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff003333333333333333333333333333ffffffffff333333333000000000033333333338888888888f3333333330ffffffff033333333338f33333338f3333333330bfbfbfbf033333333338f3ffffff8f3333333330f888888f033333333338f88888838f3333333330bfbfbfbf0333333ffff8f3ffffff8f3333000000f888888f033333888888f88888838f33330ffff0bfbfbfbf0333338f3338f3ffffff8f33330ffff0f888888f0333338f3338f88888838f33330f7770bfbfbfbf0333338f3338f333333f8f33330ffff0ffffff000333338f3338f33333888333330f7770bfbfbf003333338f3338ffffff883333330ffff0000000033333338f3338888888833333330f777777f033333333338f33333338f3333333330ffffffff033333333338f333333f8f3333333330ffffff00033333333338f3333388833333333330ffffff00333333333338ffffff88333333333330000000033333333333388888888333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333}
      NumGlyphs = 2
      ParentShowHint = False
      ShowHint = True
      OnClick = SBCopyClick
    end
    object SBPaste: TSpeedButton
      Left = 87
      Top = 0
      Width = 25
      Height = 25
      Hint = 'Вставить из буфера|Вставка части микропрограммы из буфера в текущую позицию'
      Enabled = False
      Glyph.Data = {06020000424d0602000000000000760000002800000028000000140000000100040000000000900100000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff003333333333333333333333333333333fffffffff333333333300000000033333333333888888888f33333333330bfbfbfb03333fffffff8f3fffff8f33000000000f88888f0333888888888f8888838f307f7f7f7f0bfbfbfb0338f33333338f333fff8f30f7f7f7f70f77888f0338f33333338fff88838f307f7f7f74444bfbfb0338f3333338888f3fff8f30f7f7f7f7c447888f0338f3333333888f88838f307f7f7f744c4bfbfb0338f3333338888f333f8f30f7f7f7444f4fff880338f33333888f83338883307f7f74440bfbfb803338f33338888fffff883330f7f74447000000033338f33388838888888333307f7f747f7f0333333338f3333833338f33333330f7f7f7f7f70333333338f3333333338f333333307f7f7f7f7f0333333338f33ffffff38f33333330f7444444f703333333383f888888ff833333333300ecccc40033333333338838888888333333333333ecccc433333333333333388888333333333333333eeee33333333333333333333333333333333333333333333333333333333333333333333333}
      NumGlyphs = 2
      ParentShowHint = False
      ShowHint = True
      OnClick = SBPasteClick
    end
    object SBCut: TSpeedButton
      Left = 112
      Top = 0
      Width = 25
      Height = 25
      Hint = 'Вырезать в буфер|Вырезать выделенную часть микропрограммы в буфер'
      Enabled = False
      Glyph.Data = {06020000424d0602000000000000760000002800000028000000140000000100040000000000900100000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff003333333333333333333333333333333333333333333333333333333333333333ffff333333ffff33333844833333384483333338888ff33338888ff3338433483333843348333388f388f333883388f3338433343333433348333388f338f3338f3388f3338433343333433348333388ff38ff338f3388333338433483384334833333388ff88ff88ff8833333338444488444483333333388888888888833333333334444444433333333333388888888333333333333346ff6433333333333333883f88f33333333333330f00f0333333333333338388383f333333333330ffff0f03333333333338333f8383f3333333330fff00fff033333333338333883f383f33333330fff0330fff033333333833383383f383f333330fff033330fff033333383338333383f383f3330fff03333330fff033338f33833333383f38f3330ff0333333330ff033338f383333333383f8f3330f033333333330f033338f83333333333838f333003333333333330033338833333333333388333333333333333333333333333333333333333333}
      NumGlyphs = 2
      ParentShowHint = False
      ShowHint = True
      OnClick = SBCutClick
    end
    object SBPlay: TSpeedButton
      Left = 172
      Top = 0
      Width = 25
      Height = 25
      Hint = 'Выполнить микропрограмму'
      Glyph.Data = {06010000424d060100000000000076000000280000000b000000120000000100040000000000900000000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff00333333333330000033833333333000003088333333300000300883333330000030a088333330000030aa088333300000307a70883330000030aaaa088330000030a7a7a08830000030aaaaaa03300000307a7a703330000030aaaa033330000030a7a0333330000030aa0333333000003070333333300000300333333330000030333333333000003333333333300000}
      ParentShowHint = False
      ShowHint = True
      OnClick = SBPlayClick
    end
    object SBPause: TSpeedButton
      Left = 197
      Top = 0
      Width = 25
      Height = 25
      Hint = 'Остановить выполнение микропрограммы'
      Enabled = False
      Glyph.Data = {f6000000424df600000000000000760000002800000010000000100000000100040000000000800000000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff0033333333333333333388888338888833300000830000083330bbb0830bbb083330b7b0830b7b083330bbb0830bbb0833307b708307b7083330bbb0830bbb083330b7b0830b7b083330bbb0830bbb0833307b708307b7083330bbb0830bbb083330b7b0830b7b083330bbb0830bbb083330000033000003333333333333333333}
      ParentShowHint = False
      ShowHint = True
      OnClick = SBPauseClick
    end
    object SBStep: TSpeedButton
      Left = 222
      Top = 0
      Width = 25
      Height = 25
      Hint = 'Выполнить микрокоманду|Выполнить микрокоманду с автоматическим переходом к следующей'
      Glyph.Data = {de010000424dde01000000000000760000002800000024000000120000000100040000000000680100000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff0034444633333444433333ffff333333ffff33000033aaa43333332a4333338833f33333883f3300003332a46333332a4333333383f33333383f3300003332a2433336a663333333833f333383f33300003333aa463362a433333333383f333833f333000033336aa4462a46333333333833ff833f33330000333332aa2224633333333333833333f3333300003333336aaa22646333333333383333f8ff33000033444466aa436a43333338fff8833f383f330000336aa246a2436a43333338833f833f383f33000033336a24aa442a433333333833f33ff83f330000333333a2aa2aa4333333333383333333f3330000333333322aaa4333333333333833333f333300003333333322a4333333333333338333f333330000333333344a4333333333333333383f333333000033333336a24333333333333333833f333333000033333336aa4333333333333333833f33333300003333333366633333333333333338883333330000}
      NumGlyphs = 2
      ParentShowHint = False
      ShowHint = True
      OnClick = SBStepClick
    end
    object SBOpen: TSpeedButton
      Left = 2
      Top = 0
      Width = 25
      Height = 25
      Glyph.Data = {06020000424d0602000000000000760000002800000028000000140000000100040000000000900100000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff0033333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333ffffffffffffff3333380000000000000333333888888888888883f3333007b7b7b7b7b7b033333883f33333333338f33330f07b7b7b7b7b70333338f8f333333333383f3330b0b7b7b7b7b7b7033338f83f33333333338f3330fb0b7b7b7b7b7b033338f38f333333333383f330bf07b7b7b7b7b7b03338f383fffff3333338f330fbf000007b7b7b703338f33888883ffffff83330bfbfbfbf000000033338f3333333888888833330fbfbfbfbfbfb03333338f333333333338f333330bfbfbfbfbfbf03333338f33333ffffff83333330fbfbf0000000333333387ffff88888883333333300000333333333333333888883333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333}
      NumGlyphs = 2
      OnClick = SBOpenClick
    end
    object SBSwitch: TSpeedButton
      Left = 460
      Top = 0
      Width = 65
      Height = 25
      Glyph.Data = {b6020000424db60200000000000076000000280000003900000012000000010004000000000040020000ce0e0000c40e0000100000000000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff0033333333333333333333333333333333333333333333333333333333300000003bbbbbbbbbbbbbbbbeeeeeeeeeeeeeeeeaaaaaaaaaaaaaaaaaaaaaaa300000003bbbbbbbbbbbbbbbbeeeeeeeeeeeeeeeeaaaaaaaaaaaaaaaaaaaaaaa300000003bbbbbbbbbbbbbbbbeeeeeeeeeeeeeeeeaaaaaaaaaaaaaaaaaaaaaaa300000003b000000b00bbbbbbee0000ee00eeeeeea00aa0000aaa000aaa000aa300000003b000000bb0bbbbbbe000000ee0eeeeeea00a000000a00000a00000a300000003b000bbbbb00bbbbbe00ee00ee00eeeeea00a00aa00a00a00a00a00a300000003bb000bbbbb0bbbbbe00ee00eee0eeeeea00a00aa00a00aaaa00aaaa300000003bbb000bbbb00bbbbe00ee00eee00eeeea00a00aa00a00a00a00a00a300000003bbbb000bbbb0bbbbe000000eeee0eeeea00a000000a00000a00000a300000003bbbbb00bbbb00bbbee0000eeeee00eeea00a00000aaa000aaa000aa300000003b00bb00bbbbb0bbbe00ee00eeeee0eeea00a00aaaaaaaaaaaaaaaaa300000003b00bb00bbbbb00bbe00ee00eeeee00eea00a00aa00aaaaaaaaaaaaa300000003b000000bbbbbb0bbe000000eeeeee0eea00a000000aaaaaaaaaaaaa300000003bb0000bbbbbbb0bbee0000eeeeeee0eea00aa0000aaaaaaaaaaaaaa300000003bbbbbbbbbbbbbbbbeeeeeeeeeeeeeeeeaaaaaaaaaaaaaaaaaaaaaaa300000003bbbbbbbbbbbbbbbbeeeeeeeeeeeeeeeeaaaaaaaaaaaaaaaaaaaaaaa300000003333333333333333333333333333333333333333333333333333333330000000}
      OnClick = SBSwitchClick
    end
    object SBBreakPoint: TSpeedButton
      Left = 247
      Top = 0
      Width = 25
      Height = 25
      Hint = 'Точка останова|Поставить точку останова в текущей позиции'
      Glyph.Data = {ca010000424dca0100000000000076000000280000002400000011000000010004000000000054010000ce0e0000c40e0000100000000000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff00333333333333333333333333fffffff3333300003333300000000333333333f88888888f33330000333309999999903333333f8333333338f333000033309999999999033333f833333333338f3300003309999999999990333383333333333338f3000030999999999999990338f88838838338838f0000309ff99f99f99f990338fff83f83f83f838f00003099f99f9f9f9f990338f8f83f8f8f8f838f00003099f99f9f9f9ff90338f8f83f8f8f8ff88f0000309ff99f9f9f9f9f0338fff33f8f8f8f8f8f0000309f999f9f9f9f9f0338ff833f8f8f8f8f830000309ff9fff9f99ff90338fff3fff8f33fff830000330999999999999033338f3333333333f83300003330999999999903333338f33333333f8333000033330999999990333333338ffffffff83333000033333000000003333333333888888883333300003333333333333333333333333333333333330000}
      NumGlyphs = 2
      ParentShowHint = False
      ShowHint = True
      OnClick = SBBreakPointClick
    end
    object SpeedButton1: TSpeedButton
      Left = 272
      Top = 0
      Width = 25
      Height = 25
      Hint = 'Сброс|Сброс'
      Glyph.Data = {5a010000424d5a01000000000000760000002800000014000000130000000100040000000000e40000000000000000000000100000000000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff003333333333333333333300003333333333333333333300003333330033333333333300003333330b033333333333000033333330b033333333330000333333307b033333333300003333333307b0333333330000333333000b0003333333000033333330b703333333330000333333330b703333333300003333333307b70333333300003333300007000033333300003333330b7b7033333333000033333330b7b7033333330000333333307b7b703333330000333333330000000333330000333333333333333333330000333333333333333333330000333333333333333333330000}
      ParentShowHint = False
      ShowHint = True
      OnClick = SpeedButton1Click
    end
  end
  object MainMenu1: TMainMenu
    Left = 576
    Top = 248
    object N1: TMenuItem
      Caption = '&Файл'
      Hint = 'Работа с файлами и выход из программы'
      object MenuOpen: TMenuItem
        Caption = '&Открыть...'
        Hint = 'Чтение микропрограммы из файла в окно редактирования'
        ShortCut = 16463
        OnClick = MenuOpenClick
      end
      object MenuSave: TMenuItem
        Caption = '&Сохранить'
        Hint = 'Записать микропрограмму из окна редактирования в файл'
        ShortCut = 16467
        OnClick = MenuSaveClick
      end
      object MenuSaveAs: TMenuItem
        Caption = 'Сохранить &как...'
        Hint = 'Записать микропрограмму в файл с новым именем'
        OnClick = MenuSaveAsClick
      end
      object N8: TMenuItem
        Caption = '-'
      end
      object MenuReport: TMenuItem
        Caption = 'Создать отчет по ЛР...'
        Hint = 'Создать отчет по лабораторной работе'
        OnClick = MenuReportClick
      end
      object N5: TMenuItem
        Caption = '-'
      end
      object MenuExit: TMenuItem
        Caption = 'Вы&xод'
        Hint = 'Выход из программы-имитатора'
        OnClick = MenuExitClick
      end
    end
    object N6: TMenuItem
      Caption = '&Р&едактирование'
      Hint = 'Работа с окном редактирования микропрограммы'
      object MenuCut: TMenuItem
        Caption = '&Вырезать'
        Enabled = False
        Hint = 'Вырезать выделенную часть микропрограммы в буфер'
        ShortCut = 16472
        OnClick = MenuCutClick
      end
      object MenuCopy: TMenuItem
        Caption = '&Копировать'
        Enabled = False
        Hint = 'Копировать выделенную часть микропрограммы  в буфер'
        ShortCut = 16451
        OnClick = MenuCopyClick
      end
      object MenuPaste: TMenuItem
        Caption = 'Вст&авить'
        Enabled = False
        Hint = 'Вставить фрагмент микропрограммы из буфера'
        ShortCut = 16470
        OnClick = MenuPasteClick
      end
      object MenuClear: TMenuItem
        Caption = '&Очистить'
        Hint = 'Обнулить выделенную часть микропрограммы'
        ShortCut = 46
        OnClick = MenuClearClick
      end
      object N4: TMenuItem
        Caption = '-'
      end
      object MenuDelLine: TMenuItem
        Caption = '&Удалить строку'
        Hint = 'Удалить текущую микрокоманду'
        ShortCut = 16473
        OnClick = MenuDelLineClick
      end
      object MenuInsLine: TMenuItem
        Caption = 'Вставить &пустую строку'
        Hint = 'Вставить пустую микрокоманду на место текущей'
        ShortCut = 16397
        OnClick = MenuInsLineClick
      end
    end
    object N9: TMenuItem
      Caption = '&Режим'
      Hint = 'Переключение режима работы имитатора (двойной щелчок по МП)'
      object MenuEnterMK: TMenuItem
        Caption = '&Ввода микрокоманд'
        GroupIndex = 1
        Hint = 'Режим удобного редактирования микропрограммы'
        RadioItem = True
        ShortCut = 32817
        OnClick = MenuEnterMKClick
      end
      object MenuExecMK: TMenuItem
        Caption = 'Выполнения &микрокоманд'
        Checked = True
        GroupIndex = 1
        Hint = 'Режим выполнения микрокоманд'
        RadioItem = True
        ShortCut = 32818
        OnClick = MenuExecMKClick
      end
      object MenuEditRAM: TMenuItem
        Caption = 'Редактирования ОЗУ, ПНА и ПА'
        GroupIndex = 1
        RadioItem = True
        ShortCut = 32819
        OnClick = MenuEditRAMClick
      end
      object N7: TMenuItem
        Caption = '-'
        GroupIndex = 1
      end
      object SwitchMode: TMenuItem
        Caption = '&Переключить'
        GroupIndex = 1
        ShortCut = 16393
        OnClick = SwitchModeClick
      end
      object N10: TMenuItem
        Caption = '-'
        GroupIndex = 1
      end
      object MenuSwitchConveyer: TMenuItem
        Caption = '&Конвейер микрокоманд'
        GroupIndex = 1
        OnClick = MenuSwitchConveyerClick
      end
    end
    object N12: TMenuItem
      Caption = '&Выполнить'
      Hint = 'Выполнение микрокоманд, задание точек останова и сброс УУ'
      object MenuExecMKAndStep: TMenuItem
        Caption = '&Микрокоманду'
        Hint = 'Выполнить микрокоманду с автоматическим переходом к следующей'
        ShortCut = 119
        OnClick = MenuExecMKAndStepClick
      end
      object MenuExecMP: TMenuItem
        Caption = 'Микро&программу'
        Hint = 'Выполнить микропрограмму'
        ShortCut = 16504
        OnClick = MenuExecMPClick
      end
      object MenuProgramReset: TMenuItem
        Caption = '&Остановку выполнения'
        Enabled = False
        Hint = 'Остановить выполнение микропрограммы'
        ShortCut = 16497
        OnClick = MenuProgramResetClick
      end
      object N2: TMenuItem
        Caption = '-'
      end
      object MenuSetBreakpoint: TMenuItem
        Caption = '&Точка останова'
        Hint = 'Задать точку останова'
        ShortCut = 16503
        OnClick = MenuSetBreakpointClick
      end
      object N22: TMenuItem
        Caption = '-'
      end
      object MenuReset: TMenuItem
        Caption = '&Сброс'
        Hint = 'Выполнить сброс УУ'
        ShortCut = 16466
        OnClick = MenuResetClick
      end
      object N13: TMenuItem
        Caption = '-'
      end
      object MenuSwitchCS: TMenuItem
        Caption = 'Переключение системы с&числения'
        OnClick = MenuSwitchCSClick
      end
    end
    object N3: TMenuItem
      Caption = 'С&корость'
      Hint = 'Задание скорости выполнения микропрограммы'
      object MenuHiSpeed: TMenuItem
        Caption = '&Высокая'
        GroupIndex = 2
        Hint = 'Высокая скорость выполнения'
        RadioItem = True
        OnClick = MenuHiSpeedClick
      end
      object MenuMedSpeed: TMenuItem
        Caption = '&Средняя'
        Checked = True
        GroupIndex = 2
        Hint = 'Средняя скорость выполнения'
        RadioItem = True
        OnClick = MenuMedSpeedClick
      end
      object MenuLoSpeed: TMenuItem
        Caption = '&Низкая'
        GroupIndex = 2
        Hint = 'Низкая скорость выполнения'
        RadioItem = True
        OnClick = MenuLoSpeedClick
      end
    end
    object N15: TMenuItem
      Caption = '&?'
      object N16: TMenuItem
        Caption = 'Содержание'
        ShortCut = 112
        OnClick = N16Click
      end
      object N17: TMenuItem
        Caption = 'Вариант задания'
        OnClick = N17Click
      end
      object N19: TMenuItem
        Caption = '-'
      end
      object MenuAbout: TMenuItem
        Caption = 'О программе...'
        OnClick = MenuAboutClick
      end
    end
  end
  object OpenDialog1: TOpenDialog
    DefaultExt = '*.mpr'
    Filter = 'Файлы микропрограмм (*.mpr)|*.mpr|Все файлы (*.*) |*.*'
    Left = 560
    Top = 248
  end
  object SaveDialog1: TSaveDialog
    DefaultExt = '*.mpr'
    Filter = 'Файлы микропрограмм (*.mpr)|*.mpr|Все файлы (*.*)|*.*'
    Left = 544
    Top = 248
  end
  object Timer1: TTimer
    Enabled = False
    Interval = 500
    OnTimer = Timer1Timer
    Left = 528
    Top = 248
  end
  object ReportDialog: TSaveDialog
    DefaultExt = '*.txt'
    Filter = 'Текстовые файлы (*.txt)|*.txt|Все файлы (*.*)|*.*'
    Left = 515
    Top = 246
  end
  object PopupMenu1: TPopupMenu
    Left = 500
    Top = 247
    object PopupCut: TMenuItem
      Caption = '&Вырезать'
      Enabled = False
      OnClick = PopupCutClick
    end
    object PopupCopy: TMenuItem
      Caption = '&Копировать'
      Enabled = False
      OnClick = PopupCopyClick
    end
    object PopupPaste: TMenuItem
      Caption = 'Вст&авить'
      Enabled = False
      OnClick = PopupPasteClick
    end
    object PopupClear: TMenuItem
      Caption = '&Очистить'
      OnClick = PopupClearClick
    end
  end
  object ActionList1: TActionList
    Left = 628
    Top = 47
    object Action1: TAction
      Caption = 'Action1'
      OnExecute = Action1Execute
    end
  end
end
