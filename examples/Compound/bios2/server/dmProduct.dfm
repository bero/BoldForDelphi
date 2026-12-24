object DataModule2: TDataModule2
  OnCreate = DataModuleCreate
  OldCreateOrder = False
  Left = 299
  Top = 222
  Height = 479
  Width = 741
  object BoldSystemHandle1: TBoldSystemHandle
    IsDefault = True
    SystemTypeInfoHandle = BoldSystemTypeInfoHandle1
    Active = False
    PersistenceHandle = BoldPersistenceHandleDB1
    Left = 272
    Top = 152
  end
  object BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle
    BoldModel = BoldModel1
    Left = 136
    Top = 240
  end
  object BoldComServerHandle1: TBoldComServerHandle
    Classes = <
      item
        CLSID = '{5BC282A9-970A-4DE1-8644-2EB4465000FC}'
        Description = 'COM Account Server'
        Name = 'BoldServer'
      end>
    Left = 152
    Top = 32
  end
  object BoldComServerElementHandle1: TBoldComServerElementHandle
    ObjectName = 'System'
    ServerClass = 'BoldServer'
    ServerHandle = BoldComServerHandle1
    BoldHandle = BoldSystemHandle1
    ExportMode = emHandle
    Left = 88
    Top = 96
  end
  object ServiceObject: TBoldComServerObjectHandle
    ObjectName = 'AccountValidator'
    ServerClass = 'BoldServer'
    ServerHandle = BoldComServerHandle1
    OnGetComObject = ServiceObjectGetComObject
    Left = 240
    Top = 96
  end
  object BoldModel1: TBoldModel
    UMLModelMode = ummNone
    Boldify.EnforceDefaultUMLCase = False
    Boldify.DefaultNavigableMultiplicity = '0..1'
    Boldify.DefaultNonNavigableMultiplicity = '0..*'
    Left = 264
    Top = 232
    Model = (
      'VERSION 19'
      '(Model'
      #9'"AccountClasses"'
      #9'"AccountClassesRoot"'
      #9'""'
      #9'""'
      
        #9'"_Boldify.RootClass=BusinessClassesRoot,_BoldInternal.flattened' +
        '=True,_Boldify.boldified=True,_BoldInternal.ModelErrors=,Bold.De' +
        'lphiName=<Name>,Bold.UnitName=AccountClasses,Bold.RootClass=Acco' +
        'untClassesRoot,Bold.GUID=6B076BBC-EAFF-4C11-B024-B542EF8CFCB3"'
      #9'(Classes'
      #9#9'(Class'
      #9#9#9'"AccountClassesRoot"'
      #9#9#9'"<NONE>"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.TableName=<Prefix>_OBJECT,Bold.V' +
        'ersioned=<Default>,Bold.GUID=34342E85-B63D-4851-BCB8-001BF1EC75D' +
        '4"'
      #9#9#9'(Attributes'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9')'
      #9#9')'
      #9#9'(Class'
      #9#9#9'"Account"'
      #9#9#9'"AccountClassesRoot"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.GUID=F360E44E-4436-4721-98B3-3C0' +
        '01AA12073"'
      #9#9#9'(Attributes'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"Total"'
      #9#9#9#9#9'"Integer"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"Number"'
      #9#9#9#9#9'"string"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'"<new account>"'
      #9#9#9#9#9'"persistence=Persistent"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"Credit"'
      #9#9#9#9#9'"integer"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent"'
      #9#9#9#9')'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9#9'(Method'
      #9#9#9#9#9'"ReceiveQueryFromOwned"'
      
        #9#9#9#9#9'"Originator: TObject; OriginalEvent: TBoldEvent; const Args' +
        ': array of const; Subscriber: TBoldSubscriber"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'"Boolean"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"Bold.OperationKind=Override"'
      #9#9#9#9')'
      #9#9#9#9'(Method'
      #9#9#9#9#9'"MayDelete"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'"Boolean"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"Bold.OperationKind=Override"'
      #9#9#9#9')'
      #9#9#9#9'(Method'
      #9#9#9#9#9'"CompleteCreate"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'1'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"Bold.OperationKind=Override"'
      #9#9#9#9')'
      #9#9#9')'
      #9#9')'
      #9')'
      #9'(Associations'
      #9')'
      ')')
  end
  object blhAccounts: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'Account.allInstances'
    Left = 248
    Top = 320
  end
  object BoldPersistenceHandleDB1: TBoldPersistenceHandleDB
    BoldModel = BoldModel1
    ClockLogGranularity = '0:0:0.0'
    DatabaseAdapter = BoldDatabaseAdapterFireDAC1
    Left = 392
    Top = 32
  end
  object BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC
    Connection = FDConnection1
    Left = 504
    Top = 56
  end
  object FDConnection1: TFDConnection
    Params.Strings = (
      'DriverID=SQLite')
    LoginPrompt = False
    Left = 576
    Top = 112
  end
end
