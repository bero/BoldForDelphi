object dmPServer: TdmPServer
  OldCreateOrder = False
  Left = 422
  Top = 275
  Height = 479
  Width = 741
  object BoldSOAPServerPersistenceHandle1: TBoldSOAPServerPersistenceHandle
    ObjectName = 'SOAPPersistenceHandle'
    ServerClass = 'LockingDemoPSrv'
    ServerHandle = BoldComServerHandle1
    BoldHandle = BoldSnooperHandle1
    BoldModel = dmModel.BoldModel1
    Left = 128
    Top = 40
  end
  object BoldComServerHandle1: TBoldComServerHandle
    Classes = <
      item
        CLSID = '{8BC8A32E-260A-41EE-A05A-9DB9F62F4B2E}'
        Description = 'Bold Locking Demo Persistence Server'
        Name = 'LockingDemoPSrv'
      end>
    Left = 288
    Top = 40
  end
  object BoldSnooperHandle1: TBoldSnooperHandle
    NextPersistenceHandle = BoldPersistenceHandleDB1
    BoldModel = dmModel.BoldModel1
    LockManagerHandle = BoldLockManagerHandleCom1
    CheckDatabaseLock = True
    PropagatorHandle = BoldPropagatorHandleCOM1
    Left = 128
    Top = 96
  end
  object BoldPropagatorHandleCOM1: TBoldPropagatorHandleCOM
    Active = True
    ConnectionHandle = BoldComConnectionHandle1
    Left = 272
    Top = 104
  end
  object BoldLockManagerHandleCom1: TBoldLockManagerHandleCom
    ConnectionHandle = BoldComConnectionHandle1
    Active = True
    Left = 288
    Top = 176
  end
  object BoldComConnectionHandle1: TBoldComConnectionHandle
    AutoConnect = True
    ServerCLSID = '{11C6E940-CEC6-45BA-873D-27854A82A023}'
    ServerName = 'BoldPropagator.BoldEnterprisePropagator'
    Left = 136
    Top = 248
  end
  object BoldPersistenceHandleDB1: TBoldPersistenceHandleDB
    BoldModel = dmModel.BoldModel1
    ClockLogGranularity = '0:0:0.0'
    DatabaseAdapter = BoldDatabaseAdapterFireDAC1
    Left = 256
    Top = 224
  end
  object BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC
    Connection = FDConnection1
    Left = 368
    Top = 248
  end
  object FDConnection1: TFDConnection
    Params.Strings = (
      'DriverID=SQLite')
    LoginPrompt = False
    Left = 440
    Top = 304
  end
end
