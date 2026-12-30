object Form1: TForm1
  Left = 0
  Top = 0
  Caption = 'First Application'
  ClientHeight = 487
  ClientWidth = 624
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  OnCloseQuery = FormCloseQuery
  TextHeight = 15
  object BoldGrid1: TBoldGrid
    Left = 32
    Top = 72
    Width = 569
    Height = 169
    AddNewAtEnd = False
    BoldAutoColumns = True
    BoldShowConstraints = False
    BoldHandle = blhAllPersons
    Columns = <
      item
        BoldProperties.Expression = ''
        Color = clBtnFace
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Segoe UI'
        Font.Style = []
        LookUpProperties.Expression = ''
      end
      item
        BoldProperties.Expression = ''
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Segoe UI'
        Font.Style = []
        LookUpProperties.Expression = ''
      end>
    DefaultRowHeight = 17
    EnableColAdjust = False
    TabOrder = 0
    TitleFont.Charset = DEFAULT_CHARSET
    TitleFont.Color = clWindowText
    TitleFont.Height = -12
    TitleFont.Name = 'Segoe UI'
    TitleFont.Style = []
    ColWidths = (
      17
      64)
  end
  object BoldGrid2: TBoldGrid
    Left = 32
    Top = 272
    Width = 569
    Height = 161
    AddNewAtEnd = False
    BoldAutoColumns = True
    BoldShowConstraints = False
    BoldHandle = blhOwnedBuildings
    Columns = <
      item
        BoldProperties.Expression = ''
        Color = clBtnFace
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Segoe UI'
        Font.Style = []
        LookUpProperties.Expression = ''
      end
      item
        BoldProperties.Expression = ''
        Font.Charset = DEFAULT_CHARSET
        Font.Color = clWindowText
        Font.Height = -12
        Font.Name = 'Segoe UI'
        Font.Style = []
        LookUpProperties.Expression = ''
      end>
    DefaultRowHeight = 17
    EnableColAdjust = False
    TabOrder = 1
    TitleFont.Charset = DEFAULT_CHARSET
    TitleFont.Color = clWindowText
    TitleFont.Height = -12
    TitleFont.Name = 'Segoe UI'
    TitleFont.Style = []
    ColWidths = (
      17
      64)
  end
  object BoldNavigator1: TBoldNavigator
    Left = 32
    Top = 245
    Width = 564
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
    DeleteQuestion = 'Delete "%1:s"?'
    UnlinkQuestion = 'Unlink "%1:s" from "%2:s"?'
    RemoveQuestion = 'Remove "%1:s" from the list?'
  end
  object Button1: TButton
    Left = 32
    Top = 8
    Width = 75
    Height = 25
    Action = BoldActivateSystemAction1
    TabOrder = 3
  end
  object Button2: TButton
    Left = 136
    Top = 8
    Width = 75
    Height = 25
    Action = BoldUpdateDBAction1
    TabOrder = 4
  end
  object Button3: TButton
    Left = 240
    Top = 8
    Width = 75
    Height = 25
    Action = BoldCreateDatabaseAction1
    TabOrder = 5
  end
  object BoldNavigator2: TBoldNavigator
    Left = 32
    Top = 439
    Width = 564
    Height = 25
    BoldHandle = blhOwnedBuildings
    TabOrder = 6
    ImageIndices.nbFirst = -1
    ImageIndices.nbPrior = -1
    ImageIndices.nbNext = -1
    ImageIndices.nbLast = -1
    ImageIndices.nbInsert = -1
    ImageIndices.nbDelete = -1
    ImageIndices.nbMoveUp = -1
    ImageIndices.nbMoveDown = -1
    DeleteQuestion = 'Delete "%1:s"?'
    UnlinkQuestion = 'Unlink "%1:s" from "%2:s"?'
    RemoveQuestion = 'Remove "%1:s" from the list?'
  end
  object blhAllPersons: TBoldListHandle
    StaticSystemHandle = DataModule1.BoldSystemHandle1
    RootHandle = DataModule1.BoldSystemHandle1
    Expression = 'Person.allInstances'
    Left = 208
    Top = 96
  end
  object blhOwnedBuildings: TBoldListHandle
    StaticSystemHandle = DataModule1.BoldSystemHandle1
    RootHandle = blhAllPersons
    Expression = 'ownedBuildings'
    Left = 384
    Top = 280
  end
  object ActionList1: TActionList
    Left = 384
    Top = 96
    object BoldActivateSystemAction1: TBoldActivateSystemAction
      Category = 'Bold Actions'
      Caption = 'Open system'
      BoldSystemHandle = DataModule1.BoldSystemHandle1
      OpenCaption = 'Open system'
      CloseCaption = 'Close system'
      SaveQuestion = 
        'There are dirty objects. Do you want to save them before shuttin' +
        'g down'
      SaveOnClose = saAsk
    end
    object BoldUpdateDBAction1: TBoldUpdateDBAction
      Category = 'Bold Actions'
      Caption = 'Update DB'
      ShortCut = 16467
      BoldSystemHandle = DataModule1.BoldSystemHandle1
    end
    object BoldCreateDatabaseAction1: TBoldCreateDatabaseAction
      Category = 'Bold Actions'
      Caption = 'Create DB'
      BoldSystemHandle = DataModule1.BoldSystemHandle1
    end
  end
end
