object frmStart: TfrmStart
  Left = 2
  Top = -1
  BorderIcons = [biSystemMenu]
  Caption = 'Start'
  ClientHeight = 43
  ClientWidth = 269
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  OldCreateOrder = False
  Position = poScreenCenter
  PixelsPerInch = 96
  TextHeight = 15
  object btnCancel: TButton
    Left = 184
    Top = 8
    Width = 75
    Height = 25
    Cancel = True
    Caption = 'Cancel'
    ModalResult = 2
    TabOrder = 2
  end
  object cmdCreate: TButton
    Left = 8
    Top = 8
    Width = 75
    Height = 25
    Action = dmMain.actCreateDB
    TabOrder = 0
  end
  object cmdOpen: TButton
    Left = 100
    Top = 8
    Width = 75
    Height = 25
    Action = dmMain.BoldActivateSystemAction1
    Default = True
    ModalResult = 1
    TabOrder = 1
  end
end
