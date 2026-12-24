object dmPersistence: TdmPersistence
  OnCreate = DataModuleCreate
  OldCreateOrder = False
  Left = 265
  Top = 349
  Height = 200
  Width = 400
  object ObjectUpgrader: TBoldObjectUpgraderHandle
    Config = <
      item
        ExpressionName = 'Person'
        UpgradeOlderThanVersion = 2
        OnUpgradeObject = ObjectUpgrader_Person_UpgradeObject
      end
      item
        ExpressionName = 'Order'
        UpgradeOlderThanVersion = 2
        OnUpgradeObject = ObjectUpgrader_Order_UpgradeObject
      end
      item
        ExpressionName = 'Product'
        UpgradeOlderThanVersion = 2
        OnUpgradeObject = ObjectUpgrader_Product_UpgradeObject
      end>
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
    Left = 128
    Top = 8
  end
  object BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC
    Connection = FDConnection1
    Left = 128
    Top = 64
  end
  object FDConnection1: TFDConnection
    Params.Strings = (
      'DriverID=SQLite')
    LoginPrompt = False
    Left = 128
    Top = 112
  end
end
