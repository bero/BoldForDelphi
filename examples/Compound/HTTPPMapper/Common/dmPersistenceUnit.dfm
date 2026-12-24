object dmPersistence: TdmPersistence
  OnCreate = DataModuleCreate
  OldCreateOrder = False
  Left = 192
  Top = 107
  Height = 290
  Width = 513
  object BoldPersistenceHandleDB1: TBoldPersistenceHandleDB
    BoldModel = dmCore.BoldModel1
    ClockLogGranularity = '0:0:0.0'
    DatabaseAdapter = BoldDatabaseAdapterFireDAC1
    Left = 48
    Top = 24
  end
  object BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC
    Connection = FDConnection1
    Left = 160
    Top = 48
  end
  object FDConnection1: TFDConnection
    Params.Strings = (
      'DriverID=SQLite')
    LoginPrompt = False
    Left = 232
    Top = 104
  end
end
