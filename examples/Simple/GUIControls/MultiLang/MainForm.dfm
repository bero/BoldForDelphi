object Form1: TForm1
  Left = -1
  Top = 2
  Width = 732
  Height = 466
  Caption = 'Multi-Language Attributes - VCL'
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -11
  Font.Name = 'MS Sans Serif'
  Font.Style = []
  OldCreateOrder = True
  Position = poScreenCenter
  OnClose = FormClose
  OnCreate = FormCreate
  PixelsPerInch = 96
  TextHeight = 13
  object PageControl1: TPageControl
    Left = 0
    Top = 0
    Width = 724
    Height = 398
    ActivePage = tsValueSets
    Align = alClient
    TabOrder = 0
    object tsMain: TTabSheet
      Caption = 'Person/Building'
      object lblPersonCategory: TLabel
        Left = 504
        Top = 8
        Width = 78
        Height = 13
        Caption = 'Person Category'
      end
      object Label4: TLabel
        Left = 504
        Top = 56
        Width = 69
        Height = 13
        Caption = 'Mother tounge'
      end
      object Label5: TLabel
        Left = 504
        Top = 136
        Width = 55
        Height = 13
        Caption = 'HouseType'
      end
      object grdPersons: TBoldGrid
        Left = 8
        Top = 8
        Width = 489
        Height = 89
        AddNewAtEnd = False
        BoldAutoColumns = False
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
          end
          item
            BoldProperties.Expression = 'firstName'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Expression = 'lastName'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Expression = 'motherTounge'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Expression = 'personCategoryAttr'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Expression = 'personCategoryAttr'
            BoldProperties.Renderer = EnglishRenderer
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
            Title.Caption = 'Eng catecory'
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
          41
          52
          50
          79
          110
          106)
      end
      object grdBuildings: TBoldGrid
        Left = 8
        Top = 136
        Width = 489
        Height = 105
        AddNewAtEnd = False
        BoldAutoColumns = False
        BoldShowConstraints = False
        BoldHandle = blhAllBuildings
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
            BoldProperties.Expression = 'address'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Expression = 'totalRent'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Expression = 'description'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Expression = 'houseTypeAttr'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Representation = 2
            BoldProperties.Expression = 'houseTypeAttr'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
            Title.Caption = 'Short'
          end>
        DefaultRowHeight = 17
        EnableColAdjust = False
        TabOrder = 1
        TitleFont.Charset = DEFAULT_CHARSET
        TitleFont.Color = clWindowText
        TitleFont.Height = -11
        TitleFont.Name = 'MS Sans Serif'
        TitleFont.Style = []
        ColWidths = (
          17
          81
          50
          95
          151
          40)
      end
      object BoldNavigator4: TBoldNavigator
        Left = 8
        Top = 104
        Width = 144
        Height = 25
        BoldHandle = blhAllPersons
        TabOrder = 2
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
      object BoldNavigator5: TBoldNavigator
        Left = 8
        Top = 248
        Width = 144
        Height = 25
        BoldHandle = blhAllBuildings
        TabOrder = 3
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
      object MotherToungeAsPrimaryLang: TButton
        Left = 160
        Top = 104
        Width = 161
        Height = 25
        Caption = 'MotherToungeAsPrimaryLang'
        TabOrder = 4
        OnClick = MotherToungeAsPrimaryLangClick
      end
      object bcbPersonCategory: TBoldComboBox
        Left = 504
        Top = 24
        Width = 129
        Height = 21
        Alignment = taLeftJustify
        BoldHandle = blhAllPersons
        BoldListHandle = blhAllPCategories
        BoldListProperties.DragMode = bdgSelection
        BoldListProperties.DropMode = bdpAppend
        BoldListProperties.NilElementMode = neNone
        BoldProperties.Expression = 'personCategoryAttr'
        BoldProperties.ApplyPolicy = bapChange
        BoldSetValueExpression = 'personCategoryAttr'
        BoldSelectChangeAction = bdcsSetValue
        ItemHeight = 0
        TabOrder = 5
      end
      object bcbMotherTounge: TBoldComboBox
        Left = 504
        Top = 72
        Width = 129
        Height = 21
        Alignment = taLeftJustify
        BoldHandle = blhAllPersons
        BoldListHandle = blhAllLanguageAttr
        BoldListProperties.DragMode = bdgSelection
        BoldListProperties.DropMode = bdpAppend
        BoldListProperties.NilElementMode = neNone
        BoldProperties.Expression = 'mothertounge'
        BoldProperties.ApplyPolicy = bapChange
        BoldSetValueExpression = 'mothertounge'
        BoldSelectChangeAction = bdcsSetValue
        ItemHeight = 0
        TabOrder = 6
      end
      object bcbHouseType: TBoldComboBox
        Left = 504
        Top = 152
        Width = 129
        Height = 21
        Alignment = taLeftJustify
        BoldHandle = blhAllBuildings
        BoldListHandle = blhAllHouseKinds
        BoldListProperties.DragMode = bdgSelection
        BoldListProperties.DropMode = bdpAppend
        BoldListProperties.NilElementMode = neNone
        BoldProperties.Expression = 'houseTypeAttr'
        BoldProperties.ApplyPolicy = bapChange
        BoldSetValueExpression = 'houseTypeAttr'
        BoldSelectChangeAction = bdcsSetValue
        ItemHeight = 0
        TabOrder = 7
      end
    end
    object tsLanguage: TTabSheet
      Caption = 'Language'
      object Label1: TLabel
        Left = 8
        Top = 8
        Width = 48
        Height = 13
        Caption = 'Language'
      end
      object grdLanguages: TBoldGrid
        Left = 8
        Top = 32
        Width = 313
        Height = 113
        AddNewAtEnd = False
        BoldAutoColumns = False
        BoldShowConstraints = False
        BoldHandle = blhAllLanguageObjects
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
            BoldProperties.Expression = 'languageNumber'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
            Title.Caption = 'LanguageNumber'
          end
          item
            BoldProperties.Expression = 'languageName'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
            Title.Caption = 'LanguageName'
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
          110
          141)
      end
      object BoldNavigator1: TBoldNavigator
        Left = 8
        Top = 152
        Width = 144
        Height = 25
        BoldHandle = blhAllLanguageObjects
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
      object btnSetPrimaryLang: TButton
        Left = 8
        Top = 184
        Width = 145
        Height = 25
        Caption = 'SetAsPrimaryLanguage'
        TabOrder = 2
        OnClick = btnSetPrimaryLangClick
      end
      object btnSetSecondaryLang: TButton
        Left = 160
        Top = 184
        Width = 161
        Height = 25
        Caption = 'SetAsSecondaryLanguage'
        TabOrder = 3
        OnClick = btnSetSecondaryLangClick
      end
    end
    object tsValueSets: TTabSheet
      Caption = 'ValueSets'
      object Label2: TLabel
        Left = 8
        Top = 0
        Width = 52
        Height = 13
        Caption = 'HouseKind'
      end
      object Label3: TLabel
        Left = 8
        Top = 128
        Width = 75
        Height = 13
        Caption = 'PersonCategory'
      end
      object grdHouseKind: TBoldGrid
        Left = 8
        Top = 16
        Width = 425
        Height = 89
        AddNewAtEnd = False
        BoldAutoColumns = False
        BoldShowConstraints = False
        BoldHandle = blhAllHouseKindObjects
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
            BoldProperties.Expression = 'intValue'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Expression = 'description'
            BoldProperties.Renderer = EnglishRenderer
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
            Title.Caption = 'English'
          end
          item
            BoldProperties.Expression = 'description'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Expression = 'shortDescription'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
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
          140
          129)
      end
      object grdPersonCategory: TBoldGrid
        Left = 8
        Top = 144
        Width = 425
        Height = 81
        AddNewAtEnd = False
        BoldAutoColumns = False
        BoldShowConstraints = False
        BoldHandle = blhAllPCategoryObjects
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
            BoldProperties.Expression = 'intValue'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Expression = 'description'
            BoldProperties.Renderer = EnglishRenderer
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
            Title.Caption = 'English'
          end
          item
            BoldProperties.Expression = 'description'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end
          item
            BoldProperties.Expression = 'shortDescription'
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -11
            Font.Name = 'MS Sans Serif'
            Font.Style = []
          end>
        DefaultRowHeight = 17
        EnableColAdjust = False
        TabOrder = 1
        TitleFont.Charset = DEFAULT_CHARSET
        TitleFont.Color = clWindowText
        TitleFont.Height = -11
        TitleFont.Name = 'MS Sans Serif'
        TitleFont.Style = []
        ColWidths = (
          17
          64
          64
          140
          129)
      end
      object BoldNavigator2: TBoldNavigator
        Left = 288
        Top = 112
        Width = 144
        Height = 25
        BoldHandle = blhAllHouseKindObjects
        TabOrder = 2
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
      object BoldNavigator3: TBoldNavigator
        Left = 288
        Top = 232
        Width = 144
        Height = 25
        BoldHandle = blhAllPCategoryObjects
        TabOrder = 3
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
    end
  end
  object Panel1: TPanel
    Left = 0
    Top = 398
    Width = 724
    Height = 41
    Align = alBottom
    TabOrder = 1
    object BoldLabel1: TBoldLabel
      Left = 16
      Top = 8
      Width = 156
      Height = 13
      BoldHandle = brhPrimaryLanguage
      BoldProperties.Expression = #39'Primary Language: '#39'+self.asstring'
      Color = clBtnFace
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
    end
    object BoldLabel2: TBoldLabel
      Left = 16
      Top = 24
      Width = 179
      Height = 13
      BoldHandle = brhSecondaryLanguage
      BoldProperties.Expression = #39'Secondary Language: '#39' + self.asstring'
      Color = clBtnFace
      Font.Charset = DEFAULT_CHARSET
      Font.Color = clWindowText
      Font.Height = -11
      Font.Name = 'MS Sans Serif'
      Font.Style = []
    end
    object UpdateDatabase: TButton
      Left = 176
      Top = 8
      Width = 91
      Height = 25
      Caption = 'Save to DB'
      Enabled = False
      TabOrder = 0
      OnClick = UpdateDatabaseClick
    end
    object Button1: TButton
      Left = 276
      Top = 8
      Width = 75
      Height = 25
      Action = BoldActivateSystemAction1
      TabOrder = 1
    end
    object Button2: TButton
      Left = 360
      Top = 8
      Width = 75
      Height = 25
      Action = BoldIBDatabaseAction1
      TabOrder = 2
    end
  end
  object BoldSystemHandle1: TBoldSystemHandle
    IsDefault = False
    SystemTypeInfoHandle = BoldSystemTypeInfoHandle1
    Active = False
    PersistenceHandle = BoldPersistenceHandleDB1
    Left = 676
    Top = 257
  end
  object BoldModel1: TBoldModel
    TypeNameHandle = BoldTypeNameHandle1
    UMLModelMode = ummNone
    Boldify.EnforceDefaultUMLCase = False
    Boldify.DefaultNavigableMultiplicity = '0..1'
    Boldify.DefaultNonNavigableMultiplicity = '0..*'
    Left = 668
    Top = 201
    Model = (
      'VERSION 19'
      '(Model'
      #9'"MultilangClasses"'
      #9'"BusinessClassesRoot"'
      #9'""'
      #9'""'
      
        #9'"_Boldify.boldified=True,_Boldify.RootClass=BusinessClassesRoot' +
        ',_BoldInternal.flattened=True,_BoldInternal.ModelErrors=,Bold.De' +
        'lphiName=<Name>,\"Bold.CopyrightNotice=(c) Boldsoft\",Bold.UnitN' +
        'ame=<Name>,Bold.RootClass=BusinessClassesRoot,Bold.PMapper=<defa' +
        'ult>"'
      #9'(Classes'
      #9#9'(Class'
      #9#9#9'"BusinessClassesRoot"'
      #9#9#9'"<NONE>"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.TableName=<Prefix>_Object,Bold.P' +
        'Mapper=<default>,Bold.Versioned=<Default>"'
      #9#9#9'(Attributes'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9')'
      #9#9')'
      #9#9'(Class'
      #9#9#9'"Building"'
      #9#9#9'"BusinessClassesRoot"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.FileName=Building.inc,Bold.Table' +
        'Name=<Prefix><Name>,Bold.PMapper=<default>,Bold.Versioned=<Defau' +
        'lt>"'
      #9#9#9'(Attributes'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"Address"'
      #9#9#9#9#9'"String"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"TotalRent"'
      #9#9#9#9#9'"Currency"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"Description"'
      #9#9#9#9#9'"MLString"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"HouseTypeAttr"'
      #9#9#9#9#9'"HouseKind"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9')'
      #9#9#9'(Methods'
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
      #9#9'(Class'
      #9#9#9'"Person"'
      #9#9#9'"BusinessClassesRoot"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.FileName=Person.inc,Bold.TableNa' +
        'me=<Prefix><Name>,Bold.PMapper=<default>,Bold.Versioned=<Default' +
        '>"'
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
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"MotherTounge"'
      #9#9#9#9#9'"Language"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"PersonCategoryAttr"'
      #9#9#9#9#9'"PersonCategory"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9')'
      #9#9#9'(Methods'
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
      #9#9'(Class'
      #9#9#9'"Ownership"'
      #9#9#9'"BusinessClassesRoot"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.TableName=<Prefix><Name>,Bold.PM' +
        'apper=<default>,Bold.Versioned=<Default>"'
      #9#9#9'(Attributes'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9')'
      #9#9')'
      #9#9'(Class'
      #9#9#9'"LanguageClass"'
      #9#9#9'"BusinessClassesRoot"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.PMapper=<default>,Bold.Versioned' +
        '=<Default>"'
      #9#9#9'(Attributes'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"LanguageNumber"'
      #9#9#9#9#9'"Integer"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"LanguageName"'
      #9#9#9#9#9'"String"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9')'
      #9#9')'
      #9#9'(Class'
      #9#9#9'"MLValueSetHolder"'
      #9#9#9'"BusinessClassesRoot"'
      #9#9#9'TRUE'
      #9#9#9'FALSE'
      #9#9#9'""'
      #9#9#9'""'
      
        #9#9#9'"persistence=Persistent,Bold.PMapper=<default>,Bold.Versioned' +
        '=<Default>"'
      #9#9#9'(Attributes'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"IntValue"'
      #9#9#9#9#9'"Integer"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"Description"'
      #9#9#9#9#9'"MLString"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9#9'(Attribute'
      #9#9#9#9#9'"ShortDescription"'
      #9#9#9#9#9'"MLString"'
      #9#9#9#9#9'FALSE'
      #9#9#9#9#9'""'
      #9#9#9#9#9'""'
      #9#9#9#9#9'2'
      #9#9#9#9#9'""'
      #9#9#9#9#9'"persistence=Persistent,Bold.PMapper=<default>"'
      #9#9#9#9')'
      #9#9#9')'
      #9#9#9'(Methods'
      #9#9#9')'
      #9#9')'
      #9#9'(Class'
      #9#9#9'"PersonCategoryClass"'
      #9#9#9'"MLValueSetHolder"'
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
      #9#9#9'"HouseKindClass"'
      #9#9#9'"MLValueSetHolder"'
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
      #9#9#9#9#9'2'
      #9#9#9#9#9'0'
      #9#9#9#9#9'"Bold.Embed=False"'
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
      #9#9#9#9#9'2'
      #9#9#9#9#9'0'
      #9#9#9#9#9'"Bold.Embed=False"'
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
      #9#9#9#9#9'2'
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
      #9#9#9#9#9'2'
      #9#9#9#9#9'0'
      #9#9#9#9#9'"Bold.Embed=False"'
      #9#9#9#9#9'(Qualifiers'
      #9#9#9#9#9')'
      #9#9#9#9')'
      #9#9#9')'
      #9#9')'
      #9')'
      ')')
  end
  object blhAllLanguageObjects: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'LanguageClass.allInstances->orderby(languageNumber)'
    MutableListExpression = 'LanguageClass.allInstances'
    Left = 172
    Top = 272
  end
  object blhAllHouseKindObjects: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'HouseKindClass.allInstances->orderby(intvalue)'
    MutableListExpression = 'HouseKindClass.allInstances'
    Left = 132
    Top = 346
  end
  object blhAllPCategoryObjects: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'PersonCategoryClass.allInstances->orderby(intvalue)'
    MutableListExpression = 'PersonCategoryClass.allInstances'
    Left = 276
    Top = 351
  end
  object blhAllPersons: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'Person.allInstances'
    Left = 76
    Top = 311
  end
  object blhAllBuildings: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'Building.allInstances'
    Left = 28
    Top = 344
  end
  object EnglishRenderer: TBoldAsMLStringRenderer
    Language = 'English'
    Left = 524
    Top = 333
  end
  object brhPrimaryLanguage: TBoldReferenceHandle
    Left = 436
    Top = 292
  end
  object BoldTypeNameHandle1: TBoldTypeNameHandle
    Dictionary = <
      item
        ModelName = 'HouseKind'
        ExpressionName = 'HouseKind'
        DelphiName = 'TBAHousekind'
        ContentsName = 'Integer'
        MapperName = 'TBoldPMInteger'
        Accessor = 'asInteger'
        NativeType = 'integer'
        UnitName = 'MLTestVSAttributes'
      end
      item
        ModelName = 'PersonCategory'
        ExpressionName = 'PersonCategory'
        DelphiName = 'TBAPersonCategory'
        ContentsName = 'Integer'
        MapperName = 'TBoldPMInteger'
        Accessor = 'AsInteger'
        NativeType = 'integer'
        UnitName = 'MLTestVSAttributes'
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
        ExpressionName = 'ValueSet'
        DelphiName = 'TBA<Name>'
        ContentsName = 'Integer'
        MapperName = 'TBoldPMInteger'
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
        ExpressionName = 'Numeric'
        DelphiName = 'TBA<Name>'
      end
      item
        ExpressionName = 'Moment'
        DelphiName = 'TBA<Name>'
      end>
    Left = 660
    Top = 320
  end
  object blhAllPCategories: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'PersonCategory.allInstances'
    Left = 196
    Top = 312
  end
  object blhAllLanguageAttr: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'Language.allinstances'
    Left = 356
    Top = 304
  end
  object blhAllHouseKinds: TBoldListHandle
    RootHandle = BoldSystemHandle1
    Expression = 'HouseKind.allInstances'
    Left = 268
    Top = 288
  end
  object BoldSystemTypeInfoHandle1: TBoldSystemTypeInfoHandle
    BoldModel = BoldModel1
    Left = 564
    Top = 208
  end
  object brhSecondaryLanguage: TBoldReferenceHandle
    Left = 424
    Top = 344
  end
  object ActionList1: TActionList
    Left = 484
    Top = 388
    object BoldActivateSystemAction1: TBoldActivateSystemAction
      Category = 'Bold Actions'
      Caption = 'Open system'
      BoldSystemHandle = BoldSystemHandle1
      OnSystemOpened = BoldActivateSystemAction1SystemOpened
      OnSystemClosed = BoldActivateSystemAction1SystemClosed
      OpenCaption = 'Open system'
      CloseCaption = 'Close system'
      SaveQuestion = 'There are dirty objects. Save them before exit?'
      SaveOnClose = saAsk
    end
    object BoldIBDatabaseAction1: TBoldIBDatabaseAction
      Category = 'Bold Actions'
      Caption = 'Create DB'
      BoldSystemHandle = BoldSystemHandle1
      Username = 'SYSDBA'
      Password = 'masterkey'
    end
  end
  object BoldPersistenceHandleDB1: TBoldPersistenceHandleDB
    BoldModel = BoldModel1
    ClockLogGranularity = '0:0:0.0'
    DatabaseAdapter = BoldDatabaseAdapterIB1
    Left = 512
    Top = 104
  end
  object BoldDatabaseAdapterIB1: TBoldDatabaseAdapterIB
    SQLDatabaseConfig.ColumnTypeForDate = 'TIMESTAMP'
    SQLDatabaseConfig.ColumnTypeForTime = 'TIMESTAMP'
    SQLDatabaseConfig.ColumnTypeForDateTime = 'TIMESTAMP'
    SQLDatabaseConfig.ColumnTypeForBlob = 'BLOB'
    SQLDatabaseConfig.ColumnTypeForFloat = 'DOUBLE PRECISION'
    SQLDatabaseConfig.ColumnTypeForCurrency = 'DOUBLE PRECISION'
    SQLDatabaseConfig.ColumnTypeForString = 'VARCHAR(%d)'
    SQLDatabaseConfig.ColumnTypeForInteger = 'INTEGER'
    SQLDatabaseConfig.ColumnTypeForSmallInt = 'SMALLINT'
    SQLDatabaseConfig.DropColumnTemplate = 'ALTER TABLE <TableName> DROP <ColumnName>'
    SQLDatabaseConfig.DropTableTemplate = 'DROP TABLE <TableName>'
    SQLDatabaseConfig.DropIndexTemplate = 'DROP INDEX <IndexName>'
    SQLDatabaseConfig.MaxDbIdentifierLength = 31
    SQLDatabaseConfig.MaxIndexNameLength = 31
    SQLDatabaseConfig.SQLforNotNull = 'NOT NULL'
    SQLDatabaseConfig.QuoteNonStringDefaultValues = False
    SQLDatabaseConfig.SupportsConstraintsInCreateTable = True
    SQLDatabaseConfig.SupportsStringDefaultValues = True
    SQLDatabaseConfig.DBGenerationMode = dbgQuery
    SQLDatabaseConfig.ReservedWords.Strings = (
      'ACTIVE, ADD, ALL, AFTER, ALTER'
      'AND, ANY, AS, ASC, ASCENDING,'
      'AT, AUTO, AUTOINC, AVG, BASE_NAME'
      'BEFORE, BEGIN, BETWEEN, BLOB, BOOLEAN,'
      'BOTH, BY, BYTES, CACHE, CAST, CHAR'
      'CHARACTER, CHECK, CHECK_POINT_LENGTH, COLLATE,'
      'COLUMN, COMMIT, COMMITTED, COMPUTED'
      'CONDITIONAL, CONSTRAINT, CONTAINING, COUNT, CREATE, CSTRING,'
      'CURRENT, CURSOR, DATABASE, DATE, DAY'
      'DEBUG, DEC, DECIMAL, DECLARE, DEFAULT,'
      'DELETE, DESC, DESCENDING, DISTINCT, DO'
      'DOMAIN, DOUBLE, DROP, ELSE, END,'
      'ENTRY_POINT, ESCAPE, EXCEPTION, EXECUTE'
      'EXISTS, EXIT, EXTERNAL, EXTRACT, FILE, FILTER,'
      'FLOAT, FOR, FOREIGN, FROM, FULL, FUNCTION'
      'GDSCODE, GENERATOR, GEN_ID, GRANT,'
      'GROUP, GROUP_COMMIT_WAIT_TIME, HAVING'
      'HOUR, IF, IN, INT, INACTIVE, INDEX, INNER,'
      'INPUT_TYPE, INSERT, INTEGER, INTO'
      'IS, ISOLATION, JOIN, KEY, LONG, LENGTH,'
      'LOGFILE, LOWER, LEADING, LEFT, LEVEL'
      'LIKE, LOG_BUFFER_SIZE, MANUAL, MAX, MAXIMUM_SEGMENT,'
      'MERGE, MESSAGE, MIN, MINUTE, MODULE_NAME'
      'MONEY, MONTH, NAMES, NATIONAL, NATURAL,'
      'NCHAR, NO, NOT, NULL, NUM_LOG_BUFFERS'
      'NUMERIC, OF, ON, ONLY, OPTION,'
      'OR, ORDER, OUTER, OUTPUT_TYPE, OVERFLOW'
      'PAGE_SIZE, PAGE, PAGES, PARAMETER, PASSWORD,'
      'PLAN, POSITION, POST_EVENT, PRECISION'
      
        'PROCEDURE, PROTECTED, PRIMARY, PRIVILEGES, RAW_PARTITIONS, RDB$D' +
        'B_KEY,'
      'READ, REAL, RECORD_VERSION, REFERENCES'
      'RESERV, RESERVING, RETAIN, RETURNING_VALUES, RETURNS, REVOKE,'
      'RIGHT, ROLE, ROLLBACK, SECOND, SEGMENT'
      'SELECT, SET, SHARED, SHADOW, SCHEMA, SINGULAR,'
      'SIZE, SMALLINT, SNAPSHOT, SOME, SORT'
      'SQLCODE, STABILITY, STARTING, STARTS, STATISTICS,'
      'SUB_TYPE, SUBSTRING, SUM, SUSPEND, TABLE'
      'THEN, TIME, TIMESTAMP, TIMEZONE_HOUR, TIMEZONE_MINUTE,'
      'TO, TRAILING, TRANSACTION, TRIGGER, TRIM'
      'UNCOMMITTED, UNION, UNIQUE, UPDATE, UPPER,'
      'USER, VALUE, VALUES, VARCHAR, VARIABLE'
      'VARYING, VIEW, WAIT, WHEN, WHERE,'
      'WHILE, WITH, WORK, WRITE, YEAR')
    SQLDatabaseConfig.StoreEmptyStringsAsNULL = False
    SQLDatabaseConfig.SystemTablePrefix = 'BOLD'
    DataBase = IBDatabase1
    DatabaseEngine = dbeInterbaseSQLDialect3
    Left = 512
    Top = 160
  end
  object IBDatabase1: TIBDatabase
    Params.Strings = (
      'user_name=sysdba'
      'password=masterkey')
    LoginPrompt = False
    IdleTimer = 0
    SQLDialect = 3
    TraceFlags = []
    Left = 512
    Top = 208
  end
end
