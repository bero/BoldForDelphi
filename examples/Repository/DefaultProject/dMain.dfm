object dmMain: TdmMain
  OnCreate = DataModuleCreate
  OldCreateOrder = False
  Left = 398
  Top = 247
  Height = 773
  Width = 946
  object bshMain: TBoldSystemHandle
    IsDefault = True
    SystemTypeInfoHandle = stiMain
    Active = False
    PersistenceHandle = BoldPersistenceHandleDB1
    Left = 128
    Top = 152
  end
  object stiMain: TBoldSystemTypeInfoHandle
    BoldModel = bmoMain
    UseGeneratedCode = False
    Left = 236
    Top = 76
  end
  object bmoMain: TBoldModel
    UMLModelMode = ummNone
    Boldify.EnforceDefaultUMLCase = False
    Boldify.DefaultNavigableMultiplicity = '0..1'
    Boldify.DefaultNonNavigableMultiplicity = '0..*'
    Left = 124
    Top = 16
    Model = (
      'VERSION 19'
      '(Model'
      #9'"EmptyModel"'
      #9'"RootClass"'
      #9'""'
      #9'""'
      
        #9'"_BoldInternal.flattened=True,_Boldify.boldified=True,_BoldInte' +
        'rnal.ModelErrors=,Bold.DelphiName=<Name>,Bold.RootClass=RootClas' +
        's"'
      #9'(Classes'
      #9#9'(Class'
      #9#9#9'"RootClass"'
      #9#9#9'"<NONE>"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      #9#9#9'"persistence=persistent"'
      #9#9#9'(Attributes'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9')'
      #9#9')'
      #9')'
      #9'(Associations'
      #9')'
      ')')
  end
  object BoldUMLRoseLink1: TBoldUMLRoseLink
    BoldModel = bmoMain
    Left = 128
    Top = 80
  end
  object ActionList1: TActionList
    Left = 128
    Top = 240
    object BoldUpdateDBAction1: TBoldUpdateDBAction
      Category = 'Bold Actions'
      Caption = 'Update DB'
      BoldSystemHandle = bshMain
    end
    object BoldActivateSystemAction1: TBoldActivateSystemAction
      Category = 'Bold Actions'
      Caption = 'Open system'
      BoldSystemHandle = bshMain
      OpenCaption = 'Open system'
      CloseCaption = 'Close system'
      SaveQuestion = 'There are dirty objects. Save them before closing system?'
      SaveOnClose = saAsk
    end
    object actCreateDB: TAction
      Category = 'Bold Actions'
      Caption = 'Create DB'
      OnExecute = actCreateDBExecute
      OnUpdate = actCreateDBUpdate
    end
  end
  object BoldPersistenceHandleDB1: TBoldPersistenceHandleDB
    BoldModel = bmoMain
    ClockLogGranularity = '0:0:0.0'
    DatabaseAdapter = BoldDatabaseAdapterFireDAC1
    Left = 48
    Top = 104
  end
  object BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC
    Connection = FDConnection1
    Left = 48
    Top = 160
  end
  object FDConnection1: TFDConnection
    Params.Strings = (
      'DriverID=SQLite')
    LoginPrompt = False
    Left = 48
    Top = 208
  end
end
