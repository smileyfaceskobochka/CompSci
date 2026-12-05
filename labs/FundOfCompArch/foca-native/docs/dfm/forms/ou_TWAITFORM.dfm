object WaitForm: TWaitForm
  Left = 305
  Top = 241
  BorderIcons = []
  BorderStyle = bsDialog
  Caption = 'Подождите...'
  ClientHeight = 65
  ClientWidth = 279
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'MS Sans Serif'
  Font.Style = []
  OldCreateOrder = False
  Position = poDesktopCenter
  Scaled = False
  PixelsPerInch = 96
  TextHeight = 13
  object Label1: TLabel
    Left = 24
    Top = 8
    Width = 210
    Height = 13
    Caption = 'Подождите идёт формирование отчёта ...'
  end
  object ProgressBar1: TProgressBar
    Left = 24
    Top = 32
    Width = 234
    Height = 16
    Max = 20
    Step = 1
    TabOrder = 0
  end
end
