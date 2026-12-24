object Form1: TForm1
  OnCreate = FormCreate
  Left = 1
  Top = -2
  Caption = 'SQL Handle - VCL'
  ClientHeight = 455
  ClientWidth = 591
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'MS Sans Serif'
  Font.Style = []
  OldCreateOrder = False
  Position = poScreenCenter
  OnCloseQuery = FormCloseQuery
  PixelsPerInch = 96
  TextHeight = 13
  object Label1: TLabel
    Left = 8
    Top = 76
    Width = 51
    Height = 13
    Caption = 'All persons'
  end
  object Label6: TLabel
    Left = 4
    Top = 228
    Width = 40
    Height = 13
    Caption = 'SQL List'
  end
  object Label7: TLabel
    Left = 340
    Top = 176
    Width = 129
    Height = 39
    Caption = 'Do not forget to update database before executing SQL.'
    WordWrap = True
  end
  object grdAllPersons: TBoldGrid
    Left = 4
    Top = 96
    Width = 320
    Height = 125
    AddNewAtEnd = False
    BoldAutoColumns = True
    BoldShowConstraints = False
    BoldHandle = blhAllPersons
    BoldProperties.InternalDrag = False
    BoldProperties.NilElementMode = neNone
    Columns = <
      item
        Color = clBtnFace
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -11
        Font.Name = 'MS Sans Serif'
        Font.Style = []
      end
      item
        BoldProperties.Expression = 'assets'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -11
        Font.Name = 'MS Sans Serif'
        Font.Style = []
        Title.Caption = 'Assets'
      end
      item
        BoldProperties.Expression = 'firstName'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -11
        Font.Name = 'MS Sans Serif'
        Font.Style = []
        Title.Caption = 'FirstName'
      end
      item
        BoldProperties.Expression = 'lastName'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -11
        Font.Name = 'MS Sans Serif'
        Font.Style = []
        Title.Caption = 'LastName'
      end>
    DefaultRowHeight = 17
    EnableColAdjust = False
    TabOrder = 0
    TitleFont.Charset = DEFAULT_CHARSET
    TitleFont.Color = clWindowText
    TitleFont.Height = -11
    TitleFont.Name = 'MS Sans Serif'
    TitleFont.Style = []
    ColWidths = (
      17
      64
      64
      64)
  end
  object bnAllPersons: TBoldNavigator
    Left = 180
    Top = 64
    Width = 144
    Height = 25
    BoldHandle = blhAllPersons
    TabOrder = 1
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
  object GroupBox1: TGroupBox
    Left = 4
    Top = 8
    Width = 321
    Height = 53
    Caption = ' System '
    TabOrder = 2
    object btnUpdateDB: TButton
      Left = 240
      Top = 16
      Width = 75
      Height = 25
      Action = BoldUpdateDBAction1
      TabOrder = 0
    end
    object Button2: TButton
      Left = 12
      Top = 16
      Width = 97
      Height = 25
      Action = BoldActivateSystemAction1
      TabOrder = 1
    end
    object Button3: TButton
      Left = 124
      Top = 16
      Width = 97
      Height = 25
      Action = actCreateDB
      TabOrder = 2
    end
  end
  object gbSelection: TGroupBox
    Left = 340
    Top = 8
    Width = 241
    Height = 93
    Caption = ' Only persons where '
    TabOrder = 3
    object Label2: TLabel
      Left = 30
      Top = 20
      Width = 31
      Height = 13
      Caption = 'Assets'
    end
    object Label3: TLabel
      Left = 16
      Top = 44
      Width = 45
      Height = 13
      Caption = 'Firstname'
    end
    object Label4: TLabel
      Left = 15
      Top = 68
      Width = 46
      Height = 13
      Caption = 'Lastname'
    end
    object cmbAssetsOperator: TComboBox
      Left = 64
      Top = 16
      Width = 37
      Height = 21
      ItemHeight = 13
      TabOrder = 0
      Text = '>'
      Items.Strings = (
        ''
        '='
        '<>'
        '>'
        '<'
        '>='
        '<=')
    end
    object cmbFirstnameOperator: TComboBox
      Left = 64
      Top = 40
      Width = 37
      Height = 21
      ItemHeight = 13
      TabOrder = 1
      Text = '>'
      Items.Strings = (
        ''
        '='
        '<>'
        '>'
        '<'
        '>='
        '<=')
    end
    object cmbLastnameOperator: TComboBox
      Left = 64
      Top = 64
      Width = 37
      Height = 21
      ItemHeight = 13
      TabOrder = 2
      Text = '>'
      Items.Strings = (
        ''
        '='
        '<>'
        '>'
        '<'
        '>='
        '<=')
    end
    object edAssetsExpr: TEdit
      Left = 104
      Top = 16
      Width = 129
      Height = 21
      TabOrder = 3
      Text = '3'
    end
    object edFirstnameExpr: TEdit
      Left = 104
      Top = 40
      Width = 129
      Height = 21
      TabOrder = 4
      Text = '1'
    end
    object edLastnameExpr: TEdit
      Left = 104
      Top = 64
      Width = 129
      Height = 21
      TabOrder = 5
      Text = '1'
    end
  end
  object gbSorting: TGroupBox
    Left = 340
    Top = 108
    Width = 241
    Height = 65
    Caption = ' Sorting '
    TabOrder = 4
    object Label5: TLabel
      Left = 8
      Top = 20
      Width = 33
      Height = 13
      Caption = 'Sort by'
    end
    object cmbOrderBy1: TComboBox
      Left = 8
      Top = 36
      Width = 73
      Height = 21
      ItemHeight = 13
      TabOrder = 0
      Text = 'Assets'
      Items.Strings = (
        'Assets'
        'Firstname'
        'Lastname')
    end
    object cmbOrderBy3: TComboBox
      Left = 160
      Top = 36
      Width = 73
      Height = 21
      ItemHeight = 13
      TabOrder = 1
      Text = 'Lastname'
      Items.Strings = (
        'Assets'
        'Firstname'
        'Lastname')
    end
    object cmbOrderBy2: TComboBox
      Left = 84
      Top = 36
      Width = 73
      Height = 21
      ItemHeight = 13
      TabOrder = 2
      Text = 'Firstname'
      Items.Strings = (
        'Assets'
        'Firstname'
        'Lastname')
    end
  end
  object grdSQLResult: TBoldGrid
    Left = 4
    Top = 244
    Width = 320
    Height = 201
    AddNewAtEnd = False
    BoldAutoColumns = True
    BoldShowConstraints = False
    BoldHandle = blhSelectedPersons
    BoldProperties.InternalDrag = False
    BoldProperties.NilElementMode = neNone
    Columns = <
      item
        Color = clBtnFace
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -11
        Font.Name = 'MS Sans Serif'
        Font.Style = []
      end
      item
        BoldProperties.Expression = 'assets'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -11
        Font.Name = 'MS Sans Serif'
        Font.Style = []
        Title.Caption = 'Assets'
      end
      item
        BoldProperties.Expression = 'firstName'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -11
        Font.Name = 'MS Sans Serif'
        Font.Style = []
        Title.Caption = 'FirstName'
      end
      item
        BoldProperties.Expression = 'lastName'
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -11
        Font.Name = 'MS Sans Serif'
        Font.Style = []
        Title.Caption = 'LastName'
      end>
    DefaultRowHeight = 17
    EnableColAdjust = False
    TabOrder = 5
    TitleFont.Charset = DEFAULT_CHARSET
    TitleFont.Color = clWindowText
    TitleFont.Height = -11
    TitleFont.Name = 'MS Sans Serif'
    TitleFont.Style = []
    ColWidths = (
      17
      64
      64
      64)
  end
  object btExecSQL: TButton
    Left = 490
    Top = 176
    Width = 91
    Height = 25
    Caption = 'Execute SQL'
    Enabled = False
    TabOrder = 6
    OnClick = btExecSQLClick
  end
  object BoldModel1: TBoldModel
    UMLModelMode = ummNone
    Boldify.EnforceDefaultUMLCase = False
    Boldify.DefaultNavigableMultiplicity = '0..1'
    Boldify.DefaultNonNavigableMultiplicity = '0..*'
    Left = 496
    Top = 388
    Model = (
      'VERSION 19'
      '(Model'
      #9'"SQLHandleClasses"'
      #9'"SQLHandleClassesRoot"'
      #9'""'
      #9'""'
      
        #9'"_Boldify.boldified=True,_Boldify.RootClass=BusinessClassesRoot' +
        ',_BoldInternal.flattened=True,_BoldInternal.ModelErrors=,Bold.De' +
        'lphiName=<Name>,Bold.UnitName=<Name>,Bold.RootClass=SQLHandleCla' +
        'ssesRoot,Bold.PMapper=<default>"'
      #9'(Classes'
      #9#9'(Class'
      #9#9#9'"SQLHandleClassesRoot"'
      #9#9#9'"<NONE>"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.TableName=BOLD_OBJECT,Bold.PMapp' +
        'er=<default>,Bold.Versioned=<Default>"'
      #9#9#9'(Attributes'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9')'
      #9#9')'
      #9#9'(Class'
      #9#9#9'"Building"'
      #9#9#9'"SQLHandleClassesRoot"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.FileName=SQLHandleClasses.inc,Bo' +
        'ld.PMapper=<default>,Bold.Versioned=<Default>"'
      #9#9#9'(Attributes'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"Address"'
      #9#9#9#9#9'"String"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'0'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"TotalRent"'
      #9#9#9#9#9'"Currency"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'0'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9')'
      #9#9')'
      #9#9'(Class'
      #9#9#9'"Ownership"'
      #9#9#9'"SQLHandleClassesRoot"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.PMapper=<default>,Bold.Versioned' +
        '=<Default>"'
      #9#9#9'(Attributes'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9')'
      #9#9')'
      #9#9'(Class'
      #9#9#9'"Person"'
      #9#9#9'"SQLHandleClassesRoot"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.FileName=SQLHandleClasses.inc,Bo' +
        'ld.PMapper=<default>,Bold.Versioned=<Default>"'
      #9#9#9'(Attributes'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"Assets"'
      #9#9#9#9#9'"Currency"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"FirstName"'
      #9#9#9#9#9'"String"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"LastName"'
      #9#9#9#9#9'"String"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      
        #9#9#9#9#9'"persistence=Persistent,Bold.Length=25,Bold.PMapper=<defaul' +
        't>"'
      #9#9#9#9')'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9')'
      #9#9')'
      #9')'
      #9'(Associations'
      #9#9'(Association'
      #9#9#9'"Ownership"'
      #9#9#9'"Ownership"'
      #9#9#9'""'
      #9#9#9'""'
      #9#9#9'"persistence=Persistent,Bold.DelphiName=<Name>"'
      #9#9#9'FALSE'
      #9#9#9'(Roles'
      #9#9#9#9'(Role'
      #9#9#9#9#9'"OwnedBuildings"'
      #9#9#9#9#9'TRUE'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'"Person"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"*"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'0'
      #9#9#9#9#9'0'
      #9#9#9#9#9'0'
      #9#9#9#9#9'""'
      #9#9#9#9#9'(Qualifiers'
      #9#9#9#9#9')'
      #9#9#9#9')'
      #9#9#9#9'(Role'
      #9#9#9#9#9'"Owners"'
      #9#9#9#9#9'TRUE'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'"Building"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"*"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'0'
      #9#9#9#9#9'0'
      #9#9#9#9#9'0'
      #9#9#9#9#9'""'
      #9#9#9#9#9'(Qualifiers'
      #9#9#9#9#9')'
      #9#9#9#9')'
      #9#9#9')'
      #9#9')'
      #9#9'(Association'
      #9#9#9'"Residence"'
      #9#9#9'"<NONE>"'
      #9#9#9'""'
      #9#9#9'""'
      #9#9#9'"persistence=Persistent,Bold.DelphiName=<Name>"'
      #9#9#9'FALSE'
      #9#9#9'(Roles'
      #9#9#9#9'(Role'
      #9#9#9#9#9'"Home"'
      #9#9#9#9#9'TRUE'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'"Person"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"1"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'0'
      #9#9#9#9#9'0'
      #9#9#9#9#9'0'
      #9#9#9#9#9'""'
      #9#9#9#9#9'(Qualifiers'
      #9#9#9#9#9')'
      #9#9#9#9')'
      #9#9#9#9'(Role'
      #9#9#9#9#9'"Residents"'
      #9#9#9#9#9'TRUE'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'"Building"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"*"'
      #9#9#9#9#9'""'
      #9#9#9#9#9'0'
      #9#9#9#9#9'0'
      #9#9#9#9#9'0'
      #9#9#9#9#9'""'
      #9#9#9#9#9'(Qualifiers'
      #9#9#9#9#9')'
      #9#9#9#9')'
      #9#9#9')'
      #9#9')'
      #9')'
      ')')
  end
  object BoldSystemHandle1: TBoldSystemHandle
    IsDefault = True
    SystemTypeInfoHandle = BoldSystemTypeInfoHandle1
    Active = False
    PersistenceHandle = BoldPersistenceHandleDB1
    Left = 496
    Top = 344
  end
  object BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle
    BoldModel = BoldModel1
    Left = 496
    Top = 292
  end
  object blhAllPersons: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'Person.allInstances'
    Left = 76
    Top = 160
  end
  object bsqlhPersons: TBoldSQLHandle
    StaticSystemHandle = BoldSystemHandle1
    ClassExpressionName = 'Person'
    Params = <>
    Left = 332
    Top = 276
  end
  object blhSelectedPersons: TBoldListHandle
    RootHandle = bsqlhPersons
    Left = 332
    Top = 324
  end
  object ActionList1: TActionList
    Left = 416
    Top = 276
    object BoldActivateSystemAction1: TBoldActivateSystemAction
      Category = 'Bold Actions'
      Caption = 'Open system'
      BoldSystemHandle = BoldSystemHandle1
      OnSystemOpened = BoldActivateSystemAction1SystemOpened
      OnSystemClosed = BoldActivateSystemAction1SystemClosed
      OpenCaption = 'Open system'
      CloseCaption = 'Close system'
      SaveQuestion = 'There are dirty objects. Save them before exit?'
      SaveOnClose = saYes
    end
    object BoldUpdateDBAction1: TBoldUpdateDBAction
      Category = 'Bold Actions'
      Caption = 'Update DB'
      BoldSystemHandle = BoldSystemHandle1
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
    Left = 544
    Top = 288
  end
  object BoldDatabaseAdapterFireDAC1: TBoldDatabaseAdapterFireDAC
    Connection = FDConnection1
    Left = 544
    Top = 344
  end
  object FDConnection1: TFDConnection
    Params.Strings = (
      'DriverID=SQLite')
    LoginPrompt = False
    Left = 544
    Top = 392
  end
end
