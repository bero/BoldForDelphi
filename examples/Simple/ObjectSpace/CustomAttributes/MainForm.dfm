object Form1: TForm1
  Left = 1
  Top = 2
  Width = 502
  Height = 340
  Action = Action1
  Caption = 'Custom Attribute Types - VCL'
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'MS Sans Serif'
  Font.Style = []
  OldCreateOrder = False
  Position = poScreenCenter
  OnCloseQuery = FormCloseQuery
  OnCreate = FormCreate
  PixelsPerInch = 96
  TextHeight = 13
  object Label1: TLabel
    Left = 168
    Top = 8
    Width = 28
    Height = 13
    Caption = 'Name'
  end
  object Label2: TLabel
    Left = 168
    Top = 48
    Width = 52
    Height = 13
    Caption = 'ShortString'
  end
  object Label3: TLabel
    Left = 168
    Top = 88
    Width = 144
    Height = 13
    Caption = 'SwedishSocialSecurityNumber'
  end
  object Label4: TLabel
    Left = 168
    Top = 128
    Width = 64
    Height = 13
    Caption = 'BudgetStatus'
  end
  object Label5: TLabel
    Left = 168
    Top = 168
    Width = 51
    Height = 13
    Caption = 'Coordinate'
  end
  object Label6: TLabel
    Left = 168
    Top = 208
    Width = 5
    Height = 13
    Caption = 'x'
  end
  object Label7: TLabel
    Left = 212
    Top = 208
    Width = 5
    Height = 13
    Caption = 'y'
  end
  object Label8: TLabel
    Left = 256
    Top = 208
    Width = 5
    Height = 13
    Caption = 'z'
  end
  object Label9: TLabel
    Left = 168
    Top = 248
    Width = 99
    Height = 13
    Caption = 'Length of Coordinate'
  end
  object BoldListBox1: TBoldListBox
    Left = 16
    Top = 24
    Width = 121
    Height = 121
    Alignment = taLeftJustify
    BoldHandle = BoldListHandle1
    BoldProperties.InternalDrag = False
    BoldProperties.NilElementMode = neNone
    DragMode = dmAutomatic
    ItemHeight = 16
    TabOrder = 0
  end
  object BoldEdit1: TBoldEdit
    Left = 168
    Top = 24
    Width = 121
    Height = 21
    BoldHandle = BoldListHandle1
    BoldProperties.Expression = 'name'
    ReadOnly = False
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    Alignment = taLeftJustify
    ButtonStyle = bbsNone
    MaxLength = 0
    TabOrder = 1
  end
  object BoldEdit2: TBoldEdit
    Left = 168
    Top = 64
    Width = 121
    Height = 21
    BoldHandle = BoldListHandle1
    BoldProperties.Expression = 'shortString'
    ReadOnly = False
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    Alignment = taLeftJustify
    ButtonStyle = bbsNone
    MaxLength = 0
    TabOrder = 2
  end
  object BoldEdit3: TBoldEdit
    Left = 168
    Top = 104
    Width = 121
    Height = 21
    BoldHandle = BoldListHandle1
    BoldProperties.Expression = 'swedishSocSec'
    ReadOnly = False
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    Alignment = taLeftJustify
    ButtonStyle = bbsNone
    MaxLength = 0
    TabOrder = 3
  end
  object BoldComboBox1: TBoldComboBox
    Left = 168
    Top = 144
    Width = 121
    Height = 21
    Alignment = taLeftJustify
    BoldHandle = BoldListHandle1
    BoldListHandle = blhAllBudgetStatus
    BoldListProperties.DragMode = bdgSelection
    BoldListProperties.DropMode = bdpAppend
    BoldListProperties.NilElementMode = neNone
    BoldProperties.Expression = 'budgetStatus'
    BoldProperties.ApplyPolicy = bapChange
    BoldSetValueExpression = 'budgetStatus'
    BoldSelectChangeAction = bdscSetText
    ItemHeight = 13
    TabOrder = 4
  end
  object BoldEdit4: TBoldEdit
    Left = 168
    Top = 224
    Width = 33
    Height = 21
    BoldHandle = BoldListHandle1
    BoldProperties.Representation = 2
    BoldProperties.Expression = 'coordinate'
    ReadOnly = False
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    Alignment = taLeftJustify
    ButtonStyle = bbsNone
    MaxLength = 0
    TabOrder = 5
  end
  object BoldEdit5: TBoldEdit
    Left = 212
    Top = 224
    Width = 33
    Height = 21
    BoldHandle = BoldListHandle1
    BoldProperties.Representation = 3
    BoldProperties.Expression = 'coordinate'
    ReadOnly = False
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    Alignment = taLeftJustify
    ButtonStyle = bbsNone
    MaxLength = 0
    TabOrder = 6
  end
  object BoldEdit6: TBoldEdit
    Left = 256
    Top = 224
    Width = 33
    Height = 21
    BoldHandle = BoldListHandle1
    BoldProperties.Representation = 4
    BoldProperties.Expression = 'coordinate'
    ReadOnly = False
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    Alignment = taLeftJustify
    ButtonStyle = bbsNone
    MaxLength = 0
    TabOrder = 7
  end
  object BoldEdit7: TBoldEdit
    Left = 168
    Top = 184
    Width = 121
    Height = 21
    BoldHandle = BoldListHandle1
    BoldProperties.Expression = 'coordinate'
    ReadOnly = False
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    Alignment = taLeftJustify
    ButtonStyle = bbsNone
    MaxLength = 0
    TabOrder = 8
  end
  object BoldNavigator1: TBoldNavigator
    Left = 96
    Top = 152
    Width = 40
    Height = 25
    BoldHandle = BoldListHandle1
    TabOrder = 9
    VisibleButtons = [nbInsert, nbDelete]
    ImageIndices.nbFirst = -1
    ImageIndices.nbPrior = -1
    ImageIndices.nbNext = -1
    ImageIndices.nbLast = -1
    ImageIndices.nbInsert = -1
    ImageIndices.nbDelete = -1
    ImageIndices.nbMoveUp = -1
    ImageIndices.nbMoveDown = -1
    DeleteQuestion = 'Delete object?'
    UnlinkQuestion = 'Unlink "%1:s" from "%2:s"?'
    RemoveQuestion = 'Remove "%1:s" from the list?'
  end
  object StatusBar1: TStatusBar
    Left = 0
    Top = 294
    Width = 494
    Height = 19
    Panels = <>
    SimplePanel = True
  end
  object Button1: TButton
    Left = 16
    Top = 152
    Width = 75
    Height = 25
    Caption = 'Save'
    TabOrder = 11
    OnClick = Button1Click
  end
  object BoldEdit8: TBoldEdit
    Left = 168
    Top = 264
    Width = 121
    Height = 21
    BoldHandle = BoldListHandle1
    BoldProperties.Representation = 5
    BoldProperties.Expression = 'coordinate'
    ReadOnly = False
    Font.Charset = DEFAULT_CHARSET
    Font.Color = clWindowText
    Font.Height = -11
    Font.Name = 'MS Sans Serif'
    Font.Style = []
    Alignment = taLeftJustify
    ButtonStyle = bbsNone
    MaxLength = 0
    TabOrder = 12
  end
  object Button2: TButton
    Left = 16
    Top = 184
    Width = 75
    Height = 25
    Action = BoldActivateSystemAction1
    TabOrder = 13
  end
  object Button3: TButton
    Left = 16
    Top = 216
    Width = 75
    Height = 25
    Action = actCreateDB
    TabOrder = 14
  end
  object BoldSystemHandle1: TBoldSystemHandle
    IsDefault = True
    SystemTypeInfoHandle = BoldSystemTypeInfoHandle1
    Active = False
    PersistenceHandle = BoldPersistenceHandleDB1
    Left = 328
    Top = 88
  end
  object BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle
    BoldModel = BoldModel1
    Left = 368
    Top = 32
  end
  object BoldModel1: TBoldModel
    TypeNameHandle = BoldTypeNameHandle1
    UMLModelMode = ummNone
    Boldify.EnforceDefaultUMLCase = False
    Boldify.DefaultNavigableMultiplicity = '0..1'
    Boldify.DefaultNonNavigableMultiplicity = '0..*'
    Left = 312
    Top = 24
    Model = (
      'VERSION 19'
      '(Model'
      #9'"CustAttrExampleClasses"'
      #9'"BusinessClassesRoot"'
      #9'""'
      #9'""'
      
        #9'"_Boldify.boldified=True,_Boldify.RootClass=BusinessClassesRoot' +
        ',_BoldInternal.flattened=True,_BoldInternal.ModelErrors=,Bold.De' +
        'lphiName=<Name>,\"Bold.InterfaceUses=BoldPMString25, BACoordinat' +
        'ePMapper\",Bold.UnitName=<Name>,Bold.RootClass=BusinessClassesRo' +
        'ot"'
      #9'(Classes'
      #9#9'(Class'
      #9#9#9'"BusinessClassesRoot"'
      #9#9#9'"<NONE>"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.TableName=<Prefix>_OBJECT,Bold.V' +
        'ersioned=<Default>"'
      #9#9#9'(Attributes'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9')'
      #9#9')'
      #9#9'(Class'
      #9#9#9'"TestClass"'
      #9#9#9'"BusinessClassesRoot"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.DefaultStringRepresentation=name' +
        ',Bold.Versioned=<Default>"'
      #9#9#9'(Attributes'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"shortString"'
      #9#9#9#9#9'"ShortString"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"coordinate"'
      #9#9#9#9#9'"coordinate"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"swedishSocSec"'
      #9#9#9#9#9'"SwedishSocSec"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"budgetStatus"'
      #9#9#9#9#9'"BudgetStatus"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"name"'
      #9#9#9#9#9'"Name"'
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
      #9#9#9#9#9'"CompleteCreate"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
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
  object BoldListHandle1: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'TestClass.allInstances'
    Left = 64
    Top = 72
  end
  object blhAllBudgetStatus: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'BudgetStatus.allInstances'
    Left = 400
    Top = 112
  end
  object BoldTypeNameHandle1: TBoldTypeNameHandle
    Dictionary = <
      item
        ModelName = '<Default>'
        ExpressionName = 'String'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = '<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'String'
        ExpressionName = 'String'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = '<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ExpressionName = 'Numeric'
        DelphiName = 'TBA<Name>'
      end
      item
        ModelName = 'Integer'
        ExpressionName = 'Integer'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = '<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'Word'
        ExpressionName = 'Word'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Integer'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = '<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'SmallInt'
        ExpressionName = 'SmallInt'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Integer'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = '<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'Byte'
        ExpressionName = 'Byte'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Integer'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = '<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'ShortInt'
        ExpressionName = 'ShortInt'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Integer'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = '<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'Float'
        ExpressionName = 'Float'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = 'double'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'Currency'
        ExpressionName = 'Currency'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = '<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ExpressionName = 'Moment'
        DelphiName = 'TBA<Name>'
      end
      item
        ModelName = 'DateTime'
        ExpressionName = 'DateTime'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = 'T<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'TimeStamp'
        ExpressionName = 'DateTime'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = 'T<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'Date'
        ExpressionName = 'Date'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = 'T<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'Time'
        ExpressionName = 'Time'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'As<Name>'
        NativeType = 'T<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ExpressionName = 'ValueSet'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Integer'
        MapperName = 'TBoldPMInteger'
      end
      item
        ModelName = 'Boolean'
        ExpressionName = 'Boolean'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Integer'
        MapperName = 'TBoldPMInteger'
        Accessor = 'As<Name>'
        NativeType = '<Name>'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'Constraint'
        ExpressionName = 'Constraint'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Integer'
        MapperName = 'TBoldPMInteger'
        Accessor = 'AsBoolean'
        NativeType = 'Boolean'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'Blob'
        ExpressionName = 'Blob'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'AsString'
        NativeType = 'String'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'TypedBlob'
        ExpressionName = 'TypedBlob'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBoldPM<Name>'
        Accessor = 'AsString'
        NativeType = 'String'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'BlobImageBMP'
        ExpressionName = 'BlobImageBMP'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Blob'
        MapperName = 'TBoldPMBlob'
        Accessor = 'AsString'
        NativeType = 'String'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'BlobImageJPEG'
        ExpressionName = 'BlobImageJPEG'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Blob'
        MapperName = 'TBoldPMBlob'
        Accessor = 'AsString'
        NativeType = 'String'
        UnitName = 'BoldAttributes'
      end
      item
        ModelName = 'MLString'
        ExpressionName = 'MLString'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Blob'
        MapperName = 'TBoldPMBlob'
        Accessor = 'AsString'
        NativeType = 'String'
        UnitName = 'BoldMLAttributes'
      end
      item
        ModelName = 'MLValueSet'
        ExpressionName = 'MLValueSet'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Integer'
        MapperName = 'TBoldPMInteger'
        Accessor = 'AsInteger'
        NativeType = 'integer'
        UnitName = 'BoldMLAttributes'
      end
      item
        ModelName = 'Language'
        ExpressionName = 'Language'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Integer'
        MapperName = 'TBoldPMInteger'
        Accessor = 'AsInteger'
        NativeType = 'integer'
        UnitName = 'BoldMLAttributes'
      end
      item
        ModelName = 'ShortString'
        ExpressionName = 'ShortString'
        DelphiName = 'TBA<Name>'
        ContentsName = 'String'
        MapperName = 'TBoldPMString25'
        Accessor = 'asString'
        NativeType = 'String'
        UnitName = 'BAShortString'
      end
      item
        ModelName = 'Coordinate'
        ExpressionName = 'Coordinate'
        DelphiName = 'TBA<Name>'
        ContentsName = '<Name>'
        MapperName = 'TBACoordinatePMapper'
        UnitName = 'BACoordinate'
      end
      item
        ModelName = 'SwedishSocSec'
        ExpressionName = 'SwedishSocSec'
        DelphiName = 'TBA<Name>'
        ContentsName = 'String'
        MapperName = 'TBoldPMString'
        Accessor = 'asString'
        NativeType = 'String'
        UnitName = 'BASwedishSocSec'
      end
      item
        ModelName = 'BudgetStatus'
        ExpressionName = 'BudgetStatus'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Integer'
        MapperName = 'TBoldPMInteger'
        Accessor = 'as<Name>'
        NativeType = 'T<Name>Enum'
        UnitName = 'BABudgetStatus'
      end
      item
        ModelName = 'Name'
        ExpressionName = 'Name'
        DelphiName = 'TBA<Name>'
        ContentsName = 'String'
        MapperName = 'TBoldPMString'
        Accessor = 'asString'
        NativeType = 'String'
        UnitName = 'BAName'
      end>
    Left = 344
    Top = 184
  end
  object ActionList1: TActionList
    Left = 344
    Top = 232
    object Action1: TAction
      Caption = 'Action1'
      OnUpdate = Action1Update
    end
    object BoldActivateSystemAction1: TBoldActivateSystemAction
      Category = 'Bold Actions'
      Caption = 'Open system'
      BoldSystemHandle = BoldSystemHandle1
      OpenCaption = 'Open system'
      CloseCaption = 'Close system'
      SaveQuestion = 'There are dirty objects. Save them before exit?'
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
    BoldModel = BoldModel1
    ClockLogGranularity = '0:0:0.0'
    DatabaseAdapter = BoldDatabaseAdapterFireDAC1
    Left = 440
    Top = 112
  end
  object BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC
    Connection = FDConnection1
    Left = 440
    Top = 168
  end
  object FDConnection1: TFDConnection
    Params.Strings = (
      'DriverID=SQLite')
    LoginPrompt = False
    Left = 440
    Top = 216
  end
end
