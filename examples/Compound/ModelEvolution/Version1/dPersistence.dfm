object dmPersistence: TdmPersistence
  OnCreate = DataModuleCreate
  OldCreateOrder = False
  Left = 258
  Top = 301
  Height = 279
  Width = 638
  object ObjectUpgrader: TBoldObjectUpgraderHandle
    Config = <>
    PersistenceHandle = BoldPersistenceHandleDB1
    SystemTypeInfoHandle = dmSystemTypeInfo.SystemTypeInfo
    Left = 48
    Top = 56
  end
  object BoldPersistenceHandleDB1: TBoldPersistenceHandleDB
    BoldModel = dmModel.Model
    ClockLogGranularity = '0:0:0.0'
    UpgraderHandle = ObjectUpgrader
    DatabaseAdapter = BoldDatabaseAdapterFireDAC1
    Left = 224
    Top = 16
  end
  object BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC
    Connection = FDConnection1
    Left = 224
    Top = 72
  end
  object FDConnection1: TFDConnection
    Params.Strings = (
      'DriverID=SQLite')
    LoginPrompt = False
    Left = 224
    Top = 120
  end
end
