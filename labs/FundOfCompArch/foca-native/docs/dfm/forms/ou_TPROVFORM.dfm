object provform: Tprovform
  Left = 244
  Top = 393
  BorderIcons = ['biSystemMenu', 'biMinimize']
  BorderStyle = bsSingle
  Caption = 'Проверка'
  ClientHeight = 227
  ClientWidth = 276
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'MS Sans Serif'
  Font.Style = []
  FormStyle = fsStayOnTop
  OldCreateOrder = False
  Position = poScreenCenter
  Scaled = False
  OnCreate = FormCreate
  PixelsPerInch = 96
  TextHeight = 13
  object LabelC: TLabel
    Left = 16
    Top = 16
    Width = 42
    Height = 13
    Caption = 'Вариант'
  end
  object Comments: TLabel
    Left = 16
    Top = 40
    Width = 241
    Height = 73
    AutoSize = False
    Caption = 'Определить остаток от деления числа X на число Y (X и Y - целые числа от 0 до 255'
    WordWrap = True
    IsControl = True
  end
  object Label1: TLabel
    Left = 10
    Top = 128
    Width = 25
    Height = 24
    Caption = 'X='
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -19
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    ParentFont = False
  end
  object Label2: TLabel
    Left = 143
    Top = 128
    Width = 23
    Height = 24
    Caption = 'Y='
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -19
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    ParentFont = False
  end
  object Label3: TLabel
    Left = 122
    Top = 184
    Width = 23
    Height = 24
    Caption = 'Z='
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -19
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    ParentFont = False
  end
  object Label4: TLabel
    Left = 121
    Top = 161
    Width = 73
    Height = 16
    Caption = 'Результат:'
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -13
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    ParentFont = False
  end
  object SpeedButton1: TSpeedButton
    Left = 184
    Top = 8
    Width = 49
    Height = 22
    Glyph.Data = {26020000424d2602000000000000760000002800000029000000120000000100040000000000b0010000ce0e0000c40e0000100000000000000000000000000080000080000000808000800000008000800080800000c0c0c000808080000000ff0000ff000000ffff00ff000000ff00ff00ffff0000ffffff003333333333333333333333333333333333333333300000003bbbbbbbbbbbbbbbbddddddddddddddddddddddd300000003bbbbbbbbbbbbbbbbddddddddddddddddddddddd300000003bbbbbbbbbbbbbbbbddddddddddddddddddddddd300000003b000000b00bbbbbbd00dd0000ddd000ddd000dd300000003b000000bb0bbbbbbd00d000000d00000d00000d300000003b000bbbbb00bbbbbd00d00dd00d00d00d00d00d300000003bb000bbbbb0bbbbbd00d00dd00d00dddd00dddd300000003bbb000bbbb00bbbbd00d00dd00d00d00d00d00d300000003bbbb000bbbb0bbbbd00d00dd00d00000d00000d300000003bbbbb00bbbb00bbbd00d00dd00dd000ddd000dd300000003b00bb00bbbbb0bbbd00d00dd00ddddddddddddd300000003b00bb00bbbbb00bbd00d00dd00ddddddddddddd300000003b000000bbbbbb0bbd00d000000ddddddddddddd300000003bb0000bbbbbbb0bbd00dd0000dddddddddddddd300000003bbbbbbbbbbbbbbbbddddddddddddddddddddddd300000003bbbbbbbbbbbbbbbbddddddddddddddddddddddd30000000333333333333333333333333333333333333333330000000}
    OnClick = SpeedButton1Click
  end
  object ComboBox1: TComboBox
    Left = 72
    Top = 8
    Width = 41
    Height = 21
    Style = csDropDownList
    ItemHeight = 13
    ItemIndex = 0
    TabOrder = 0
    Text = '1'
    OnChange = ComboBox1Change
    Items.Strings = ['1', '2', '3', '4', '5', '6', '7', '8', '9', '10', '11', '12', '13', '14', '15']
  end
  object Edit1: TEdit
    Left = 40
    Top = 128
    Width = 89
    Height = 21
    MaxLength = 8
    TabOrder = 1
    Text = '0'
  end
  object Edit2: TEdit
    Left = 172
    Top = 128
    Width = 89
    Height = 21
    MaxLength = 8
    TabOrder = 2
    Text = '0'
  end
  object Button1: TButton
    Left = 40
    Top = 184
    Width = 75
    Height = 25
    Caption = 'Вычислить'
    TabOrder = 3
    OnClick = Button1Click
  end
  object Edit3: TEdit
    Left = 152
    Top = 184
    Width = 110
    Height = 21
    ReadOnly = True
    TabOrder = 4
    Text = '0'
  end
end
