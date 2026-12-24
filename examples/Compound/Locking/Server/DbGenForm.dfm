object frmDBGen: TfrmDBGen
  OnCreate = FormCreate
  Left = 376
  Top = 285
  Width = 337
  Height = 103
  Caption = 'Database Schema Gen for Locking Demo - VCL'
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  OldCreateOrder = False
  PixelsPerInch = 96
  TextHeight = 15
  object Button1: TButton
    Left = 16
    Top = 24
    Width = 113
    Height = 25
    Caption = 'Create DB'
    TabOrder = 0
    OnClick = Button1Click
  end
  object BoldPersistenceHandleDB1: TBoldPersistenceHandleDB
    BoldModel = dmModel.BoldModel1
    ClockLogGranularity = '0:0:0.0'
    DatabaseAdapter = BoldDatabaseAdapterFireDAC1
    Left = 136
    Top = 8
  end
  object BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC
    Connection = FDConnection1
    Left = 176
    Top = 8
  end
  object FDConnection1: TFDConnection
    Params.Strings = (
      'DriverID=SQLite')
    LoginPrompt = False
    Left = 216
    Top = 8
  end
end
