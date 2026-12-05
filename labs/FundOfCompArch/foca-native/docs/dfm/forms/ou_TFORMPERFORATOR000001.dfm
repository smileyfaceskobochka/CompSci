object FormPerforator000001: TFormPerforator000001
  Left = 199
  Top = 105
  HelpContext = 1
  ActiveControl = MKMemo1
  AutoScroll = False
  Caption = 'Имитатор операционного устройства'
  ClientHeight = 417
  ClientWidth = 632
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
  OnMouseDown = FormMouseDown
  OnResize = FormResize
  PixelsPerInch = 96
  TextHeight = 13
  object Bevel1: TBevel
    Left = 0
    Top = 0
    Width = 625
    Height = 9
    Shape = bsTopLine
  end
  object SBCopy: TSpeedButton
    Left = 35
    Top = 8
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
    Left = 60
    Top = 8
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
    Left = 35
    Top = 33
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
  object SBClear: TSpeedButton
    Left = 60
    Top = 33
    Width = 25
    Height = 25
    Hint = 'Очистить выделенное|Обнулить выделенную часть микропрограммы'
    Glyph.Data = {06020000424d0602000000000000760000002800000028000000140000000100040000000000900100000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff00333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333f333f33333333333333333333333333333333333f33fff33f3333333333333333333333333333333ffffffffff3333333333333333333ffff3333333ffffffff811133333333333333338888ff333333fffffff89dd51333333333333338f3388ff33333fffffff9d9dd5133333333333338f33388ff3333ffffff3d9f9dd503333333333338f333388ff333ff3fff39dfd9d0603333333333383f333888ff33f333f3339dfd024603333333333383f388888ff3f333333339d0a2246033333333333838388888ff33333333330aba220803333333333383f388888f333333333330aba048803333333333383f3888883333333333330a07b48833333333333383833888333333333333307fbb48333333333333383f3388333333333333330ffbb43333333333333383f3383333333333333330ffbb33333333333333383f3333333333333333330ffb33333333333333338333}
    NumGlyphs = 2
    ParentShowHint = False
    ShowHint = True
    OnClick = SBClearClick
  end
  object SBPlay: TSpeedButton
    Left = 91
    Top = 8
    Width = 25
    Height = 25
    Hint = 'Выполнить микропрограмму'
    Glyph.Data = {06010000424d060100000000000076000000280000000b000000120000000100040000000000900000000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff00333333333330000033833333333000003088333333300000300883333330000030a088333330000030aa088333300000307a70883330000030aaaa088330000030a7a7a08830000030aaaaaa03300000307a7a703330000030aaaa033330000030a7a0333330000030aa0333333000003070333333300000300333333330000030333333333000003333333333300000}
    ParentShowHint = False
    ShowHint = True
    OnClick = SBPlayClick
  end
  object SBStep: TSpeedButton
    Left = 91
    Top = 33
    Width = 25
    Height = 25
    Hint = 'Выполнить микрокоманду|Выполнить микрокоманду с автоматическим переходом к следующей'
    Glyph.Data = {de010000424dde01000000000000760000002800000024000000120000000100040000000000680100000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff0034444633333444433333ffff333333ffff33000033aaa43333332a4333338833f33333883f3300003332a46333332a4333333383f33333383f3300003332a2433336a663333333833f333383f33300003333aa463362a433333333383f333833f333000033336aa4462a46333333333833ff833f33330000333332aa2224633333333333833333f3333300003333336aaa22646333333333383333f8ff33000033444466aa436a43333338fff8833f383f330000336aa246a2436a43333338833f833f383f33000033336a24aa442a433333333833f33ff83f330000333333a2aa2aa4333333333383333333f3330000333333322aaa4333333333333833333f333300003333333322a4333333333333338333f333330000333333344a4333333333333333383f333333000033333336a24333333333333333833f333333000033333336aa4333333333333333833f33333300003333333366633333333333333338883333330000}
    NumGlyphs = 2
    ParentShowHint = False
    ShowHint = True
    OnClick = SBStepClick
  end
  object SBPause: TSpeedButton
    Left = 116
    Top = 8
    Width = 25
    Height = 25
    Hint = 'Остановить выполнение микропрограммы'
    Enabled = False
    Glyph.Data = {f6000000424df600000000000000760000002800000010000000100000000100040000000000800000000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff0033333333333333333388888338888833300000830000083330bbb0830bbb083330b7b0830b7b083330bbb0830bbb0833307b708307b7083330bbb0830bbb083330b7b0830b7b083330bbb0830bbb0833307b708307b7083330bbb0830bbb083330b7b0830b7b083330bbb0830bbb083330000033000003333333333333333333}
    ParentShowHint = False
    ShowHint = True
    OnClick = SBPauseClick
  end
  object SBStop: TSpeedButton
    Left = 116
    Top = 33
    Width = 25
    Height = 25
    Hint = 'Выполнить микрокоманду без перехода к следующей|Выполнить микрокоманду без автоматического перехода к следующей'
    Glyph.Data = {de010000424dde0100000000000076000000280000002400000012000000010004000000000068010000ce0e0000c40e0000100000000000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff0033333666464443333333333833f833f333330000333336aa46aa43333333333833f833f3333300003333336a46a433333333333383f83f33333300003333336a46a433333333333383f83f33333300003333336a46a433333333333383f83f33333300003333366a46a443333333333883f83ff33333000033336a6aaaa4a4333333338383333f3f3333000033336a6aaaa4a4333333338383333f3f3333000033336a6aaaa4a4333333338383333f3f3333000033336aaaaaaaa433333333833333333f3333000033336aaaaaaaa433333333833333333f33330000333336aaaaaa433333333338333333f3333300003333336aaaa433333333333383333f333333000033333336aa433333333333333833f33333330000333333336433333333333333338f33333333000033333336aa433333333333333833f3333333000033333336aa433333333333333833f333333300003333333366333333333333333388333333330000}
    NumGlyphs = 2
    ParentShowHint = False
    ShowHint = True
    OnClick = SBStopClick
  end
  object SBOpen: TSpeedButton
    Left = 3
    Top = 8
    Width = 25
    Height = 25
    Hint = 'Открыть файл с микропрограммой|Чтение микропрограммы из файла в окно редактирования'
    Glyph.Data = {06020000424d0602000000000000760000002800000028000000140000000100040000000000900100000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff0033333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333ffffffffffffff3333380000000000000333333888888888888883f3333007b7b7b7b7b7b033333883f33333333338f33330f07b7b7b7b7b70333338f8f333333333383f3330b0b7b7b7b7b7b7033338f83f33333333338f3330fb0b7b7b7b7b7b033338f38f333333333383f330bf07b7b7b7b7b7b03338f383fffff3333338f330fbf000007b7b7b703338f33888883ffffff83330bfbfbfbf000000033338f3333333888888833330fbfbfbfbfbfb03333338f333333333338f333330bfbfbfbfbfbf03333338f33333ffffff83333330fbfbf0000000333333387ffff88888883333333300000333333333333333888883333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333}
    NumGlyphs = 2
    ParentShowHint = False
    ShowHint = True
    OnClick = SBOpenClick
  end
  object SBSave: TSpeedButton
    Left = 3
    Top = 33
    Width = 25
    Height = 25
    Hint = 'Сохранить микропрограмму|Записать микропрограмму из окна редактирования в файл'
    Glyph.Data = {06020000424d0602000000000000760000002800000028000000140000000100040000000000900100000000000000000000100000001000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff00333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333ffffffffffff3333338000000000000833333338888888888883f333330cc08ccf770cc03333338f38f333338f38f333330cc08ccf770cc03333338f38f333338f38f333330cc07887770cc03333338f38ffffff8338f333330cc60000006cc03333338f338888883338f333330cccccccccccc03333338f33ffffffff38f333330c6000000006c03333338f3888888883f8f333330c0ffffffff0c03333338f8f33333338f8f333330c0ffffffff0c03333338f8f33333338f8f333330c0ffffffff0c03333338f8f33333338f8f333330c0ffffffff0c03333338f8f33333338f8f33333000ffffffff0003333338f8f33333338f8f333330c0ffffffff0c03333338f8ffffffff8f83333338000000000000833333338888888888883333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333333}
    NumGlyphs = 2
    ParentShowHint = False
    ShowHint = True
    OnClick = SBSaveClick
  end
  object SpeedButton1: TSpeedButton
    Left = 116
    Top = 58
    Width = 25
    Height = 25
    Hint = 'Сброс|Сброс'
    Glyph.Data = {5a010000424d5a01000000000000760000002800000014000000130000000100040000000000e40000000000000000000000100000000000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff003333333333333333333300003333333333333333333300003333330033333333333300003333330b033333333333000033333330b033333333330000333333307b033333333300003333333307b0333333330000333333000b0003333333000033333330b703333333330000333333330b703333333300003333333307b70333333300003333300007000033333300003333330b7b7033333333000033333330b7b7033333330000333333307b7b703333330000333333330000000333330000333333333333333333330000333333333333333333330000333333333333333333330000}
    ParentShowHint = False
    ShowHint = True
    OnClick = SpeedButton1Click
  end
  object SBBreakPoint: TSpeedButton
    Left = 91
    Top = 58
    Width = 25
    Height = 25
    Hint = 'Точка останова|Поставить точку останова в текущей позиции'
    Glyph.Data = {ca010000424dca0100000000000076000000280000002400000011000000010004000000000054010000ce0e0000c40e0000100000000000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff00333333333333333333333333fffffff3333300003333300000000333333333f88888888f33330000333309999999903333333f8333333338f333000033309999999999033333f833333333338f3300003309999999999990333383333333333338f3000030999999999999990338f88838838338838f0000309ff99f99f99f990338fff83f83f83f838f00003099f99f9f9f9f990338f8f83f8f8f8f838f00003099f99f9f9f9ff90338f8f83f8f8f8ff88f0000309ff99f9f9f9f9f0338fff33f8f8f8f8f8f0000309f999f9f9f9f9f0338ff833f8f8f8f8f830000309ff9fff9f99ff90338fff3fff8f33fff830000330999999999999033338f3333333333f83300003330999999999903333338f33333333f8333000033330999999990333333338ffffffff83333000033333000000003333333333888888883333300003333333333333333333333333333333333330000}
    NumGlyphs = 2
    ParentShowHint = False
    ShowHint = True
    OnClick = SBBreakPointClick
  end
  object MKMemo1: TMKMemo
    Left = 147
    Top = 40
    Width = 480
    Height = 25
    Hint = 'Щелкните здесь два раза|Микропрограмма АЛУ'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clBlack
    Font.Height = -11
    Font.Name = 'Fixedsys'
    Font.Style = []
    HideSelection = False
    Lines.Strings = ['NN: ...  ...  ...  ........  ....  ....  .    .   .   ..']
    ParentFont = False
    ParentShowHint = False
    PopupMenu = PopupMenu1
    ScrollBars = ssVertical
    ShowHint = True
    TabOrder = 0
    WantReturns = False
    WordWrap = False
    OnDblClick = MKMemo1DblClick
  end
  object StatusBar1: TStatusBar
    Left = 0
    Top = 398
    Width = 632
    Height = 19
    Panels = <
      item
        Width = 380
      end
      item
        Alignment = taCenter
        Width = 170
      end
      item
        Alignment = taCenter
        Width = 50
      end
    >
    ParentShowHint = False
    ShowHint = False
    SizeGrip = False
  end
  object HeaderControl1: THeaderControl
    Left = 147
    Top = 8
    Width = 480
    Height = 17
    Cursor = crArrow
    Align = alNone
    Sections = <
      item
        Alignment = taCenter
        AllowClick = False
        ImageIndex = -1
        MaxWidth = 30
        MinWidth = 30
        Text = '№'
        Width = 30
      end
      item
        Alignment = taCenter
        AllowClick = False
        ImageIndex = -1
        MaxWidth = 120
        MinWidth = 120
        Text = 'Код микрокоманды'
        Width = 120
      end
      item
        Alignment = taCenter
        AllowClick = False
        ImageIndex = -1
        MaxWidth = 85
        MinWidth = 85
        Text = 'Шина данных'
        Width = 85
      end
      item
        Alignment = taCenter
        AllowClick = False
        ImageIndex = -1
        MaxWidth = 45
        MinWidth = 45
        Text = 'Адрес'
        Width = 45
      end
      item
        Alignment = taCenter
        AllowClick = False
        ImageIndex = -1
        MaxWidth = 45
        MinWidth = 45
        Text = 'Адрес'
        Width = 45
      end
      item
        Alignment = taCenter
        AllowClick = False
        ImageIndex = -1
        MaxWidth = 155
        MinWidth = 155
        Text = 'Управляющие сигналы'
        Width = 155
      end
    >
  end
  object HeaderControl2: THeaderControl
    Left = 147
    Top = 24
    Width = 480
    Height = 17
    Cursor = crArrow
    Align = alNone
    HotTrack = True
    Sections = <
      item
        Alignment = taCenter
        AllowClick = False
        ImageIndex = -1
        MaxWidth = 30
        MinWidth = 30
        Text = 'МК'
        Width = 30
      end
      item
        Alignment = taCenter
        ImageIndex = -1
        MaxWidth = 40
        MinWidth = 40
        Text = 'I8 - I6'
        Width = 40
      end
      item
        Alignment = taCenter
        ImageIndex = -1
        MaxWidth = 40
        MinWidth = 40
        Text = 'I5 - I3'
        Width = 40
      end
      item
        Alignment = taCenter
        ImageIndex = -1
        MaxWidth = 40
        MinWidth = 40
        Text = 'I2 - I0'
        Width = 40
      end
      item
        Alignment = taCenter
        ImageIndex = -1
        MaxWidth = 85
        MinWidth = 85
        Text = 'D'
        Width = 85
      end
      item
        Alignment = taCenter
        ImageIndex = -1
        MaxWidth = 45
        MinWidth = 45
        Text = 'A'
        Width = 45
      end
      item
        Alignment = taCenter
        ImageIndex = -1
        MaxWidth = 45
        MinWidth = 45
        Text = 'B'
        Width = 45
      end
      item
        Alignment = taCenter
        ImageIndex = -1
        MaxWidth = 35
        MinWidth = 35
        Text = 'C0'
        Width = 35
      end
      item
        Alignment = taCenter
        ImageIndex = -1
        MaxWidth = 35
        MinWidth = 35
        Text = '^OE'
        Width = 35
      end
      item
        Alignment = taCenter
        ImageIndex = -1
        MaxWidth = 35
        MinWidth = 35
        Text = 'SC1'
        Width = 35
      end
      item
        Alignment = taCenter
        ImageIndex = -1
        MaxWidth = 50
        MinWidth = 50
        Text = 'SC0'
        Width = 50
      end
    >
    ShowHint = True
    ParentShowHint = False
    OnMouseDown = HeaderControl2MouseDown
    OnMouseMove = HeaderControl2MouseMove
  end
  object Panel1: TPanel
    Left = 0
    Top = 121
    Width = 633
    Height = 296
    BevelOuter = bvNone
    TabOrder = 4
    object Bevel3: TBevel
      Left = 312
      Top = 20
      Width = 9
      Height = 274
      Shape = bsLeftLine
    end
    object Label20: TLabel
      Left = 8
      Top = 76
      Width = 57
      Height = 13
      Caption = '                  :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label20DblClick
    end
    object Label21: TLabel
      Left = 8
      Top = 92
      Width = 57
      Height = 13
      Caption = '                  :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label21DblClick
    end
    object Label22: TLabel
      Left = 8
      Top = 108
      Width = 57
      Height = 13
      Caption = '                  :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label22DblClick
    end
    object Label23: TLabel
      Left = 8
      Top = 124
      Width = 57
      Height = 13
      Caption = '                  :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label23DblClick
    end
    object Label24: TLabel
      Left = 8
      Top = 140
      Width = 57
      Height = 13
      Caption = '                  :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label24DblClick
    end
    object Label25: TLabel
      Left = 8
      Top = 156
      Width = 57
      Height = 13
      Caption = '                  :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label25DblClick
    end
    object Label26: TLabel
      Left = 8
      Top = 172
      Width = 57
      Height = 13
      Caption = '                  :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label26DblClick
    end
    object Label35: TLabel
      Left = 72
      Top = 38
      Width = 65
      Height = 13
      Caption = 'РЗУ (R0-R7):'
      Color = clBtnFace
      ParentColor = False
    end
    object Label36: TLabel
      Left = 191
      Top = 196
      Width = 18
      Height = 13
      Caption = 'PQ:'
    end
    object Label38: TLabel
      Left = 149
      Top = 60
      Width = 60
      Height = 13
      Caption = '                   :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label38DblClick
    end
    object Label39: TLabel
      Left = 149
      Top = 76
      Width = 60
      Height = 13
      Caption = '                   :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label39DblClick
    end
    object Label40: TLabel
      Left = 149
      Top = 92
      Width = 60
      Height = 13
      Caption = '                   :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label40DblClick
    end
    object Label41: TLabel
      Left = 149
      Top = 108
      Width = 60
      Height = 13
      Caption = '                   :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label41DblClick
    end
    object Label42: TLabel
      Left = 149
      Top = 124
      Width = 60
      Height = 13
      Caption = '                   :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label42DblClick
    end
    object Label43: TLabel
      Left = 149
      Top = 140
      Width = 60
      Height = 13
      Caption = '                   :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label43DblClick
    end
    object Label44: TLabel
      Left = 149
      Top = 156
      Width = 60
      Height = 13
      Caption = '                   :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label44DblClick
    end
    object Label45: TLabel
      Left = 149
      Top = 172
      Width = 60
      Height = 13
      Caption = '                   :'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      OnDblClick = Label45DblClick
    end
    object Label27: TLabel
      Left = 213
      Top = 38
      Width = 71
      Height = 13
      Caption = 'РЗУ (R8-R15):'
    end
    object Label31: TLabel
      Left = 25
      Top = 219
      Width = 40
      Height = 13
      Caption = 'Шина Y:'
    end
    object Label34: TLabel
      Left = 200
      Top = 238
      Width = 57
      Height = 13
      Caption = 'Состояние:'
    end
    object Label37: TLabel
      Left = 178
      Top = 253
      Width = 12
      Height = 13
      Caption = 'F7'
    end
    object Label47: TLabel
      Left = 212
      Top = 253
      Width = 7
      Height = 13
      Caption = 'Z'
    end
    object Label49: TLabel
      Left = 236
      Top = 253
      Width = 23
      Height = 13
      Caption = 'OVR'
    end
    object Label51: TLabel
      Left = 272
      Top = 253
      Width = 13
      Height = 13
      Caption = 'C8'
    end
    object Label52: TLabel
      Left = 36
      Top = 238
      Width = 85
      Height = 13
      Caption = 'Сигналы сдвига:'
    end
    object Label54: TLabel
      Left = 22
      Top = 253
      Width = 21
      Height = 13
      Caption = 'PR0'
    end
    object Label56: TLabel
      Left = 54
      Top = 253
      Width = 21
      Height = 13
      Caption = 'PR7'
    end
    object Label58: TLabel
      Left = 86
      Top = 253
      Width = 21
      Height = 13
      Caption = 'PQ0'
    end
    object Label60: TLabel
      Left = 118
      Top = 253
      Width = 21
      Height = 13
      Caption = 'PQ7'
    end
    object Label61: TLabel
      Left = 376
      Top = 60
      Width = 9
      Height = 13
      Caption = '0:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label62: TLabel
      Left = 376
      Top = 76
      Width = 9
      Height = 13
      Caption = '1:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label63: TLabel
      Left = 376
      Top = 92
      Width = 9
      Height = 13
      Caption = '2:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label64: TLabel
      Left = 376
      Top = 108
      Width = 9
      Height = 13
      Caption = '3:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label65: TLabel
      Left = 376
      Top = 124
      Width = 9
      Height = 13
      Caption = '4:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label66: TLabel
      Left = 376
      Top = 140
      Width = 9
      Height = 13
      Caption = '5:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label67: TLabel
      Left = 376
      Top = 156
      Width = 9
      Height = 13
      Caption = '6:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label68: TLabel
      Left = 376
      Top = 172
      Width = 9
      Height = 13
      Caption = '7:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label69: TLabel
      Left = 392
      Top = 38
      Width = 65
      Height = 13
      Caption = 'РЗУ (R0-R7):'
    end
    object Label70: TLabel
      Left = 509
      Top = 196
      Width = 18
      Height = 13
      Caption = 'PQ:'
    end
    object Label81: TLabel
      Left = 518
      Top = 60
      Width = 9
      Height = 13
      Caption = '8:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label82: TLabel
      Left = 518
      Top = 76
      Width = 9
      Height = 13
      Caption = '9:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label83: TLabel
      Left = 512
      Top = 92
      Width = 15
      Height = 13
      Caption = '10:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label84: TLabel
      Left = 512
      Top = 108
      Width = 15
      Height = 13
      Caption = '11:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label85: TLabel
      Left = 512
      Top = 124
      Width = 15
      Height = 13
      Caption = '12:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label86: TLabel
      Left = 512
      Top = 140
      Width = 15
      Height = 13
      Caption = '13:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label87: TLabel
      Left = 512
      Top = 156
      Width = 15
      Height = 13
      Caption = '14:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label88: TLabel
      Left = 512
      Top = 172
      Width = 15
      Height = 13
      Caption = '15:'
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
    end
    object Label97: TLabel
      Left = 531
      Top = 38
      Width = 71
      Height = 13
      Caption = 'РЗУ (R8-R15):'
    end
    object Label98: TLabel
      Left = 345
      Top = 219
      Width = 40
      Height = 13
      Caption = 'Шина Y:'
    end
    object Label102: TLabel
      Left = 520
      Top = 238
      Width = 57
      Height = 13
      Caption = 'Состояние:'
    end
    object Label103: TLabel
      Left = 497
      Top = 253
      Width = 12
      Height = 13
      Caption = 'F7'
    end
    object Label105: TLabel
      Left = 532
      Top = 253
      Width = 7
      Height = 13
      Caption = 'Z'
    end
    object Label107: TLabel
      Left = 556
      Top = 253
      Width = 23
      Height = 13
      Caption = 'OVR'
    end
    object Label109: TLabel
      Left = 592
      Top = 253
      Width = 13
      Height = 13
      Caption = 'C8'
    end
    object Label110: TLabel
      Left = 348
      Top = 238
      Width = 85
      Height = 13
      Caption = 'Сигналы сдвига:'
    end
    object Label112: TLabel
      Left = 334
      Top = 253
      Width = 21
      Height = 13
      Caption = 'PR0'
    end
    object Label114: TLabel
      Left = 366
      Top = 253
      Width = 21
      Height = 13
      Caption = 'PR7'
    end
    object Label116: TLabel
      Left = 430
      Top = 253
      Width = 21
      Height = 13
      Caption = 'PQ0'
    end
    object Label118: TLabel
      Left = 398
      Top = 253
      Width = 21
      Height = 13
      Caption = 'PQ7'
    end
    object Label5: TLabel
      Left = 24
      Top = 196
      Width = 41
      Height = 13
      Caption = 'Шина D:'
    end
    object Label6: TLabel
      Left = 344
      Top = 196
      Width = 41
      Height = 13
      Caption = 'Шина D:'
    end
    object Label19: TLabel
      Left = 8
      Top = 60
      Width = 57
      Height = 13
      Caption = '                  :'
      OnDblClick = Label19DblClick
    end
    object RGd41: TEdit
      Left = 146
      Top = 108
      Width = 60
      Height = 21
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 41
      Text = '                11'
      OnChange = RGd41Change
      OnDblClick = RGd41DblClick
    end
    object RGd40: TEdit
      Left = 146
      Top = 92
      Width = 63
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 40
      Text = '                10'
      OnChange = RGd40Change
      OnDblClick = RGd40DblClick
    end
    object RGd39: TEdit
      Left = 146
      Top = 76
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 39
      Text = '                  9'
      OnChange = RGd39Change
      OnDblClick = RGd39DblClick
    end
    object RGd19: TEdit
      Left = 1
      Top = 60
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 29
      Text = '                  0'
      OnChange = RGd19Change
      OnDblClick = RGd19DblClick
    end
    object Panel3: TPanel
      Left = 0
      Top = 18
      Width = 310
      Height = 17
      Hint = 'Состояние регистров и шин АЛУ до выполнения микрокоманды'
      Caption = 'До выполнения микрокоманды'
      ParentShowHint = False
      ShowHint = True
      TabOrder = 0
    end
    object Panel4: TPanel
      Left = 315
      Top = 18
      Width = 315
      Height = 17
      Hint = 'Состояние регистров и шин АЛУ после выполнения микрокоманды'
      Caption = 'После выполнения микрокоманды'
      ParentShowHint = False
      ShowHint = True
      TabOrder = 1
    end
    object Panel5: TPanel
      Left = 211
      Top = 55
      Width = 75
      Height = 135
      Hint = 'Регистры АЛУ'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      ParentShowHint = False
      ShowHint = True
      TabOrder = 2
    end
    object Panel6: TPanel
      Left = 67
      Top = 55
      Width = 75
      Height = 135
      Hint = 'Регистры АЛУ|Двойной щелчёк по названию регистра для его инициализации'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      ParentShowHint = False
      ShowHint = True
      TabOrder = 3
    end
    object pBusY1: TPanel
      Left = 67
      Top = 216
      Width = 75
      Height = 20
      Hint = 'Выходная шина АЛУ'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '........'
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
    object pF31: TPanel
      Left = 176
      Top = 268
      Width = 17
      Height = 23
      Hint = 'Знак результата'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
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
    object Panel16: TPanel
      Left = 529
      Top = 55
      Width = 75
      Height = 135
      Hint = 'Регистры АЛУ'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      ParentShowHint = False
      ShowHint = True
      TabOrder = 6
    end
    object Panel17: TPanel
      Left = 387
      Top = 55
      Width = 75
      Height = 135
      Hint = 'Регистры АЛУ'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      ParentShowHint = False
      ShowHint = True
      TabOrder = 7
    end
    object pZ1: TPanel
      Left = 208
      Top = 268
      Width = 17
      Height = 23
      Hint = 'Признак нулевого результата'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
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
    object pOVR1: TPanel
      Left = 240
      Top = 268
      Width = 17
      Height = 23
      Hint = 'Признак переполнения'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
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
    object pC41: TPanel
      Left = 272
      Top = 268
      Width = 17
      Height = 23
      Hint = 'Перенос из АЛУ'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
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
    object pPR01: TPanel
      Left = 24
      Top = 268
      Width = 17
      Height = 23
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      TabOrder = 11
    end
    object pPR71: TPanel
      Left = 56
      Top = 268
      Width = 17
      Height = 23
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      TabOrder = 12
    end
    object pPQ01: TPanel
      Left = 88
      Top = 268
      Width = 17
      Height = 23
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      TabOrder = 13
    end
    object pPQ71: TPanel
      Left = 120
      Top = 268
      Width = 17
      Height = 23
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      TabOrder = 14
    end
    object pF32: TPanel
      Left = 496
      Top = 268
      Width = 17
      Height = 23
      Hint = 'Знак результата'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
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
    object pZ2: TPanel
      Left = 528
      Top = 268
      Width = 17
      Height = 23
      Hint = 'Признак нулевого результата'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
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
    object pOVR2: TPanel
      Left = 560
      Top = 268
      Width = 17
      Height = 23
      Hint = 'Признак переполнения'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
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
    object pC42: TPanel
      Left = 592
      Top = 268
      Width = 17
      Height = 23
      Hint = 'Перенос из АЛУ'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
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
    object pPR02: TPanel
      Left = 336
      Top = 268
      Width = 17
      Height = 23
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      TabOrder = 19
    end
    object pPR72: TPanel
      Left = 368
      Top = 268
      Width = 17
      Height = 23
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      TabOrder = 20
    end
    object pPQ02: TPanel
      Left = 400
      Top = 268
      Width = 17
      Height = 23
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      TabOrder = 21
    end
    object pPQ72: TPanel
      Left = 432
      Top = 268
      Width = 17
      Height = 23
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '.'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      TabOrder = 22
    end
    object pPQ1: TPanel
      Left = 211
      Top = 193
      Width = 75
      Height = 20
      Hint = 'Регистр PQ'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '........'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      ParentShowHint = False
      ShowHint = True
      TabOrder = 23
    end
    object pBusY2: TPanel
      Left = 387
      Top = 216
      Width = 75
      Height = 20
      Hint = 'Выходная шина АЛУ'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '........'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      ParentShowHint = False
      ShowHint = True
      TabOrder = 24
    end
    object pPQ2: TPanel
      Left = 529
      Top = 193
      Width = 75
      Height = 20
      Hint = 'Регистр PQ'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '........'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      ParentShowHint = False
      ShowHint = True
      TabOrder = 25
    end
    object pBusD1: TPanel
      Left = 67
      Top = 193
      Width = 75
      Height = 20
      Hint = 'Входная шина АЛУ'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '........'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      ParentShowHint = False
      ShowHint = True
      TabOrder = 26
    end
    object pBusD2: TPanel
      Left = 387
      Top = 193
      Width = 75
      Height = 20
      Hint = 'Входная шина АЛУ'
      BevelOuter = bvNone
      BorderStyle = bsSingle
      Caption = '........'
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'Fixedsys'
      Font.Style = []
      ParentFont = False
      ParentShowHint = False
      ShowHint = True
      TabOrder = 27
    end
    object Panel2: TPanel
      Left = 0
      Top = 0
      Width = 630
      Height = 17
      Hint = 'Выполненная микрокоманда'
      ParentShowHint = False
      ShowHint = True
      TabOrder = 28
      object Label8: TLabel
        Left = 51
        Top = 2
        Width = 91
        Height = 13
        Caption = 'Выполненная МК:'
        Transparent = True
      end
      object lMKExec: TLabel
        Left = 150
        Top = 1
        Width = 56
        Height = 16
        Caption = 'lMKExec'
        Color = clBtnFace
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clBlack
        Font.Height = -11
        Font.Name = 'Fixedsys'
        Font.Style = []
        ParentColor = False
        ParentFont = False
        Transparent = True
      end
    end
    object Rgd20: TEdit
      Left = 1
      Top = 76
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 30
      Text = '                  1'
      OnChange = Rgd20Change
      OnDblClick = Rgd20DblClick
    end
    object Rgd21: TEdit
      Left = 1
      Top = 92
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 31
      Text = '                  2'
      OnChange = Rgd21Change
      OnDblClick = Rgd21DblClick
    end
    object Rgd22: TEdit
      Left = 1
      Top = 108
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 32
      Text = '                  3'
      OnChange = Rgd22Change
      OnDblClick = Rgd22DblClick
    end
    object Rgd23: TEdit
      Left = 1
      Top = 124
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 33
      Text = '                  4'
      OnChange = Rgd23Change
      OnDblClick = Rgd23DblClick
    end
    object Rgd24: TEdit
      Left = 1
      Top = 140
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 34
      Text = '                  5'
      OnChange = Rgd24Change
      OnDblClick = Rgd24DblClick
    end
    object Rgd25: TEdit
      Left = 1
      Top = 156
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 35
      Text = '                  6'
      OnChange = Rgd25Change
      OnDblClick = Rgd25DblClick
    end
    object Rgd26: TEdit
      Left = 1
      Top = 172
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 36
      Text = '                  7'
      OnChange = Rgd26Change
      OnDblClick = Rgd26DblClick
    end
    object RGd44: TEdit
      Left = 146
      Top = 156
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 37
      Text = '                14'
      OnChange = RGd44Change
      OnDblClick = RGd44DblClick
    end
    object RGd38: TEdit
      Left = 146
      Top = 60
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 38
      Text = '                  8'
      OnChange = RGd38Change
      OnDblClick = RGd38DblClick
    end
    object RGd42: TEdit
      Left = 146
      Top = 124
      Width = 60
      Height = 21
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 42
      Text = '                12'
      OnChange = RGd42Change
      OnDblClick = RGd42DblClick
    end
    object RGd43: TEdit
      Left = 146
      Top = 140
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 43
      Text = '                13'
      OnChange = RGd43Change
      OnDblClick = RGd43DblClick
    end
    object RGd45: TEdit
      Left = 146
      Top = 172
      Width = 60
      Height = 17
      BorderStyle = bsNone
      Color = clBtnFace
      Enabled = False
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clBlack
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
      ParentFont = False
      TabOrder = 44
      Text = '                15'
      OnChange = RGd45Change
      OnDblClick = RGd45DblClick
    end
  end
  object pHelp: TPanel
    Left = 147
    Top = 86
    Width = 480
    Height = 35
    BevelOuter = bvLowered
    TabOrder = 5
    object lDecHelp1: TLabel
      Left = 4
      Top = 2
      Width = 50
      Height = 13
      Hint = 'Расшифровка смысла микрокоманды'
      Caption = 'lDecHelp1'
      ParentShowHint = False
      ShowHint = True
      Transparent = True
    end
    object Bevel4: TBevel
      Left = 0
      Top = 17
      Width = 480
      Height = 9
      Shape = bsTopLine
    end
    object lDecHelp2: TLabel
      Left = 4
      Top = 19
      Width = 50
      Height = 13
      Hint = 'Расшифровка смысла микрокоманды'
      Caption = 'lDecHelp2'
      ParentShowHint = False
      ShowHint = True
      Transparent = True
    end
  end
  object Edit1: TEdit
    Left = 147
    Top = 65
    Width = 480
    Height = 21
    Hint = 'Комментарии к микрокоманде'
    ParentShowHint = False
    ShowHint = True
    TabOrder = 6
    OnEnter = Edit1Enter
    OnExit = Edit1Exit
    OnKeyDown = Edit1KeyDown
    OnKeyUp = Edit1KeyUp
    OnMouseDown = Edit1MouseDown
    OnMouseUp = Edit1MouseUp
  end
  object Panel7: TPanel
    Left = 334
    Top = 37
    Width = 131
    Height = 164
    BorderWidth = 2
    TabOrder = 7
    Visible = False
    OnDblClick = Panel7DblClick
    OnExit = Panel7Exit
    object L1: TLabel
      Left = 8
      Top = 1
      Width = 177
      Height = 13
      Caption = '  Микрокод                     Вид сдвига'
      OnDblClick = L1DblClick
    end
    object L11: TLabel
      Left = 8
      Top = 13
      Width = 76
      Height = 13
      Caption = 'I8 I7 SC1 SC0   '
      OnDblClick = L11DblClick
    end
    object ListBox1: TListBox
      Left = 3
      Top = 64
      Width = 125
      Height = 97
      Align = alBottom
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
    object MaskEdit1: TMaskEdit
      Left = 8
      Top = 32
      Width = 78
      Height = 21
      TabOrder = 1
      Text = '0'
      OnDblClick = MaskEdit1DblClick
      OnKeyPress = MaskEdit1KeyPress
    end
    object UpDown1: TUpDown
      Left = 86
      Top = 32
      Width = 15
      Height = 21
      Associate = MaskEdit1
      Max = 255
      TabOrder = 2
    end
    object ListBox2: TListBox
      Left = 96
      Top = 8
      Width = 25
      Height = 17
      ItemHeight = 13
      TabOrder = 3
      Visible = False
    end
  end
  object MainMenu1: TMainMenu
    Top = 64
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
        Hint = 'создать отчет по лабораторной работе'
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
      object N11: TMenuItem
        Caption = '-'
        GroupIndex = 1
      end
      object N13: TMenuItem
        Caption = '&Окно трассировки'
        GroupIndex = 1
        ShortCut = 122
        OnClick = N13Click
      end
    end
    object N12: TMenuItem
      Caption = '&Выполнить'
      Hint = 'Выполнение микрокоманд, задание точек останова и сброс АЛУ'
      object MenuExecMKAndStep: TMenuItem
        Caption = '&Микрокоманду'
        Hint = 'Выполнить микрокоманду с автоматическим переходом к следующей'
        ShortCut = 119
        OnClick = MenuExecMKAndStepClick
      end
      object MenuExecMkAndStop: TMenuItem
        Caption = 'Микрокоманду &без перехода к след.'
        Hint = 'Выполнить микрокоманду без автоматического перехода к следующей'
        ShortCut = 118
        OnClick = Model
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
        Hint = 'Выполнить сброс АЛУ'
        ShortCut = 16466
        OnClick = MenuResetClick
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
      object N18: TMenuItem
        Caption = 'Вариант задания'
        OnClick = N18Click
      end
      object N10: TMenuItem
        Caption = 'Вопросы'
        OnClick = N10Click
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
    DefaultExt = '*.mou'
    Filter = 'Файлы микропрограмм (*.mou)|*.mou|Все файлы (*.*) |*.*'
    Left = 16
    Top = 64
  end
  object SaveDialog1: TSaveDialog
    DefaultExt = '*.mou'
    Filter = 'Файл микропрограммы (*.mou)|*.mou|Любой тип файла (*.*)|*.*'
    Left = 32
    Top = 64
  end
  object Timer1: TTimer
    Enabled = False
    Interval = 500
    OnTimer = Timer1Timer
    Left = 48
    Top = 64
  end
  object PopupMenu1: TPopupMenu
    Left = 60
    Top = 47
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
    Left = 96
    Top = 88
    object Action1: TAction
      Caption = 'Action1'
      OnExecute = Action1Execute
    end
    object Action2: TAction
      Caption = 'Action2'
      OnExecute = Action2Execute
    end
  end
end
