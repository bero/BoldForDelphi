object MainForm: TMainForm
  Left = -4
  Top = 2
  Caption = 'Budget over XML - VCL'
  ClientHeight = 420
  ClientWidth = 681
  Color = clBtnFace
  Constraints.MinHeight = 400
  Constraints.MinWidth = 680
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  PopupMenu = PopupMenu1
  Position = poScreenCenter
  TextHeight = 15
  object gplMain: TGridPanel
    Left = 0
    Top = 0
    Width = 681
    Height = 375
    Align = alClient
    BevelOuter = bvNone
    ColumnCollection = <
      item
        Value = 100.000000000000000000
      end>
    ControlCollection = <
      item
        Column = 0
        Control = gplTop
        Row = 0
      end
      item
        Column = 0
        Control = pnlActions
        Row = 1
      end
      item
        Column = 0
        Control = gplBottom
        Row = 2
      end>
    RowCollection = <
      item
        Value = 40.000000000000000000
      end
      item
        SizeStyle = ssAbsolute
        Value = 41.000000000000000000
      end
      item
        Value = 60.000000000000000000
      end>
    ShowCaption = False
    TabOrder = 0
    object gplTop: TGridPanel
      Left = 0
      Top = 0
      Width = 681
      Height = 134
      Align = alClient
      BevelOuter = bvNone
      ColumnCollection = <
        item
          Value = 33.333333333333340000
        end
        item
          Value = 33.333333333333340000
        end
        item
          Value = 33.333333333333340000
        end>
      ControlCollection = <
        item
          Column = 0
          Control = pnlBudgets
          Row = 0
        end
        item
          Column = 1
          Control = pnlColumns
          Row = 0
        end
        item
          Column = 2
          Control = pnlRows
          Row = 0
        end>
      Padding.Left = 4
      Padding.Right = 4
      RowCollection = <
        item
          Value = 100.000000000000000000
        end>
      ShowCaption = False
      TabOrder = 0
      object pnlBudgets: TPanel
        AlignWithMargins = True
        Left = 8
        Top = 4
        Width = 216
        Height = 126
        Margins.Left = 0
        Margins.Top = 4
        Margins.Right = 0
        Margins.Bottom = 4
        Align = alClient
        BevelOuter = bvNone
        ShowCaption = False
        TabOrder = 0
        object pnlBudgetsHeader: TPanel
          Left = 0
          Top = 0
          Width = 216
          Height = 27
          Align = alTop
          BevelOuter = bvNone
          ShowCaption = False
          TabOrder = 0
          object Label1: TLabel
            Left = 0
            Top = 4
            Width = 43
            Height = 15
            Caption = 'Budgets'
          end
          object BoldLabel1: TBoldLabel
            Left = 60
            Top = 4
            Width = 134
            Height = 15
            BoldHandle = dmMain.BoldSystemHandle1
            BoldProperties.Expression = 'Budget.allInstances->size'
            Color = clBtnFace
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -12
            Font.Name = 'Segoe UI'
            Font.Style = []
          end
        end
        object bgrBudget: TBoldGrid
          Left = 0
          Top = 27
          Width = 216
          Height = 99
          AddNewAtEnd = False
          Align = alClient
          BoldAutoColumns = True
          BoldShowConstraints = False
          BoldHandle = blhAllBudget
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
              BoldProperties.Expression = 'aName'
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -12
              Font.Name = 'Segoe UI'
              Font.Style = []
              LookUpProperties.Expression = ''
            end
            item
              BoldProperties.Expression = 'aNumber'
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
            64
            64)
        end
      end
      object pnlColumns: TPanel
        AlignWithMargins = True
        Left = 232
        Top = 4
        Width = 217
        Height = 126
        Margins.Left = 0
        Margins.Top = 4
        Margins.Right = 0
        Margins.Bottom = 4
        Align = alClient
        BevelOuter = bvNone
        ShowCaption = False
        TabOrder = 1
        object pnlColumnsHeader: TPanel
          Left = 0
          Top = 0
          Width = 217
          Height = 27
          Align = alTop
          BevelOuter = bvNone
          ShowCaption = False
          TabOrder = 0
          object Label2: TLabel
            Left = 0
            Top = 4
            Width = 48
            Height = 15
            Caption = 'Columns'
          end
          object BoldLabel2: TBoldLabel
            Left = 60
            Top = 4
            Width = 114
            Height = 15
            BoldHandle = dmMain.BoldSystemHandle1
            BoldProperties.Expression = 'Col.allInstances->size'
            Color = clBtnFace
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -12
            Font.Name = 'Segoe UI'
            Font.Style = []
          end
        end
        object bgrCol: TBoldGrid
          Left = 0
          Top = 27
          Width = 217
          Height = 99
          AddNewAtEnd = False
          Align = alClient
          BoldAutoColumns = True
          BoldShowConstraints = False
          BoldHandle = blhAllColumn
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
              BoldProperties.Expression = 'aNumber'
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -12
              Font.Name = 'Segoe UI'
              Font.Style = []
              LookUpProperties.Expression = ''
            end
            item
              BoldProperties.Expression = 'aName'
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
            64
            64)
        end
      end
      object pnlRows: TPanel
        AlignWithMargins = True
        Left = 457
        Top = 4
        Width = 216
        Height = 126
        Margins.Left = 0
        Margins.Top = 4
        Margins.Right = 0
        Margins.Bottom = 4
        Align = alClient
        BevelOuter = bvNone
        ShowCaption = False
        TabOrder = 2
        object pnlRowsHeader: TPanel
          Left = 0
          Top = 0
          Width = 216
          Height = 27
          Align = alTop
          BevelOuter = bvNone
          ShowCaption = False
          TabOrder = 0
          object Label3: TLabel
            Left = 0
            Top = 4
            Width = 28
            Height = 15
            Caption = 'Rows'
          end
          object BoldLabel3: TBoldLabel
            Left = 60
            Top = 4
            Width = 119
            Height = 15
            BoldHandle = dmMain.BoldSystemHandle1
            BoldProperties.Expression = 'Row.allInstances->size'
            Color = clBtnFace
            Font.Charset = DEFAULT_CHARSET
            Font.Color = clWindowText
            Font.Height = -12
            Font.Name = 'Segoe UI'
            Font.Style = []
          end
        end
        object bgrRow: TBoldGrid
          Left = 0
          Top = 27
          Width = 216
          Height = 99
          AddNewAtEnd = False
          Align = alClient
          BoldAutoColumns = True
          BoldShowConstraints = False
          BoldHandle = blhAllRow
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
              BoldProperties.Expression = 'aNumber'
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -12
              Font.Name = 'Segoe UI'
              Font.Style = []
              LookUpProperties.Expression = ''
            end
            item
              BoldProperties.Expression = 'aName'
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
            64
            64)
        end
      end
    end
    object pnlActions: TPanel
      Left = 0
      Top = 134
      Width = 681
      Height = 41
      Align = alClient
      BevelOuter = bvNone
      ShowCaption = False
      TabOrder = 1
      object btnCreateCells: TButton
        Left = 8
        Top = 8
        Width = 97
        Height = 25
        Caption = 'Create Ce&lls '
        Enabled = False
        TabOrder = 0
        OnClick = btnCreateCellsClick
      end
      object btnClearCells: TButton
        Left = 113
        Top = 8
        Width = 89
        Height = 25
        Caption = '&Clear Cells'
        TabOrder = 1
        OnClick = btnClearCellsClick
      end
    end
    object gplBottom: TGridPanel
      Left = 0
      Top = 175
      Width = 681
      Height = 200
      Align = alClient
      BevelOuter = bvNone
      ColumnCollection = <
        item
          Value = 50.000000000000000000
        end
        item
          Value = 50.000000000000000000
        end>
      ControlCollection = <
        item
          Column = 0
          Control = pnlCells
          Row = 0
        end
        item
          Column = 1
          Control = pnlXML
          Row = 0
        end>
      Padding.Left = 4
      Padding.Right = 4
      RowCollection = <
        item
          Value = 100.000000000000000000
        end>
      ShowCaption = False
      TabOrder = 2
      object pnlCells: TPanel
        AlignWithMargins = True
        Left = 8
        Top = 4
        Width = 328
        Height = 192
        Margins.Left = 0
        Margins.Top = 4
        Margins.Right = 0
        Margins.Bottom = 4
        Align = alClient
        BevelOuter = bvNone
        ShowCaption = False
        TabOrder = 0
        object pnlCellsHeader: TPanel
          Left = 0
          Top = 0
          Width = 328
          Height = 31
          Align = alTop
          BevelOuter = bvNone
          ShowCaption = False
          TabOrder = 0
          object Label5: TLabel
            Left = 0
            Top = 9
            Width = 63
            Height = 15
            Caption = 'BudgetCells'
          end
        end
        object BoldGrid1: TBoldGrid
          Left = 0
          Top = 31
          Width = 328
          Height = 161
          AddNewAtEnd = False
          Align = alClient
          BoldAutoColumns = True
          BoldShowConstraints = False
          BoldHandle = blhBudgetCells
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
              BoldProperties.Expression = 'aName'
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -12
              Font.Name = 'Segoe UI'
              Font.Style = []
              LookUpProperties.Expression = ''
            end
            item
              BoldProperties.Expression = 'aValue'
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -12
              Font.Name = 'Segoe UI'
              Font.Style = []
              LookUpProperties.Expression = ''
            end
            item
              BoldProperties.Expression = 'rownum'
              Font.Charset = DEFAULT_CHARSET
              Font.Color = clWindowText
              Font.Height = -12
              Font.Name = 'Segoe UI'
              Font.Style = []
              LookUpProperties.Expression = ''
            end
            item
              BoldProperties.Expression = 'colnum'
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
            64
            64
            64
            64)
        end
      end
      object pnlXML: TPanel
        AlignWithMargins = True
        Left = 344
        Top = 4
        Width = 329
        Height = 192
        Margins.Left = 0
        Margins.Top = 4
        Margins.Right = 0
        Margins.Bottom = 4
        Align = alClient
        BevelOuter = bvNone
        ShowCaption = False
        TabOrder = 1
        object pnlXMLHeader: TPanel
          Left = 0
          Top = 0
          Width = 329
          Height = 31
          Align = alTop
          BevelOuter = bvNone
          ShowCaption = False
          TabOrder = 0
          object Label4: TLabel
            Left = 0
            Top = 7
            Width = 38
            Height = 15
            Caption = 'Budget'
          end
          object Edit1: TEdit
            Left = 48
            Top = 3
            Width = 126
            Height = 23
            TabOrder = 0
          end
          object Button1: TButton
            Left = 182
            Top = 2
            Width = 75
            Height = 25
            Caption = ' Get XML'
            TabOrder = 1
            OnClick = Button1Click
          end
        end
        object Memo1: TMemo
          Left = 0
          Top = 31
          Width = 329
          Height = 161
          Align = alClient
          TabOrder = 1
        end
      end
    end
  end
  object pnlButtons: TPanel
    Left = 0
    Top = 375
    Width = 681
    Height = 45
    Align = alBottom
    BevelOuter = bvNone
    ShowCaption = False
    TabOrder = 1
    object cmdCreateDB: TButton
      Left = 8
      Top = 8
      Width = 75
      Height = 25
      Caption = 'Create DB'
      TabOrder = 0
      OnClick = cmdCreateDBClick
    end
    object cmdUpdate: TButton
      Left = 100
      Top = 8
      Width = 75
      Height = 25
      Action = BoldUpdateDBAction1
      TabOrder = 1
    end
    object cmdOpen: TButton
      Left = 184
      Top = 8
      Width = 75
      Height = 25
      Action = BoldActivateSystemAction1
      TabOrder = 2
    end
  end
  object ActionList1: TActionList
    OnExecute = ActionList1Execute
    Left = 288
    Top = 320
    object BoldActivateSystemAction1: TBoldActivateSystemAction
      Category = 'Bold Actions'
      Caption = 'Open system'
      BoldSystemHandle = dmMain.BoldSystemHandle1
      OnSystemOpened = BoldActivateSystemAction1SystemOpened
      OnSystemClosed = BoldActivateSystemAction1SystemClosed
      OpenCaption = 'Open system'
      CloseCaption = 'Close system'
      SaveQuestion = 'There are dirty objects. Save them before closing system?'
      SaveOnClose = saAsk
    end
    object BoldUpdateDBAction1: TBoldUpdateDBAction
      Category = 'Bold Actions'
      Caption = 'Update DB'
      ShortCut = 16467
      BoldSystemHandle = dmMain.BoldSystemHandle1
    end
  end
  object blhAllBudget: TBoldListHandle
    StaticSystemHandle = dmMain.BoldSystemHandle1
    RootHandle = dmMain.BoldSystemHandle1
    Expression = 'Budget.allInstances'
    Left = 56
    Top = 56
  end
  object blhAllRow: TBoldListHandle
    StaticSystemHandle = dmMain.BoldSystemHandle1
    RootHandle = dmMain.BoldSystemHandle1
    BoldComparer = bcRow
    Expression = 'Row.allInstances'
    Left = 496
    Top = 56
  end
  object blhAllColumn: TBoldListHandle
    StaticSystemHandle = dmMain.BoldSystemHandle1
    RootHandle = dmMain.BoldSystemHandle1
    BoldComparer = bcColumn
    Expression = 'Col.allInstances'
    Left = 232
    Top = 56
  end
  object blhAllCell: TBoldListHandle
    StaticSystemHandle = dmMain.BoldSystemHandle1
    RootHandle = dmMain.BoldSystemHandle1
    Expression = 'ACell.allInstances'
    Left = 544
    Top = 16
  end
  object PopupMenu1: TPopupMenu
    Left = 232
    Top = 316
    object New1: TMenuItem
      Caption = '&New'
      OnClick = New1Click
    end
    object Delete1: TMenuItem
      Caption = '&Delete'
      OnClick = Delete1Click
    end
  end
  object blhBudgetCells: TBoldListHandle
    StaticSystemHandle = dmMain.BoldSystemHandle1
    RootHandle = blhAllBudget
    BoldComparer = bcCells
    Expression = 'aCell->orderby(col)'
    Left = 96
    Top = 208
  end
  object bcCells: TBoldComparer
    OnCompare = bcCellsCompare
    Left = 144
    Top = 192
  end
  object bcColumn: TBoldComparer
    OnCompare = bcColumnCompare
    Left = 312
    Top = 64
  end
  object bcRow: TBoldComparer
    OnCompare = bcRowCompare
    Left = 576
    Top = 64
  end
  object BoldReferenceHandle1: TBoldReferenceHandle
    StaticSystemHandle = dmMain.BoldSystemHandle1
    StaticValueTypeName = 'Collection(String)'
    Left = 400
    Top = 56
  end
end
