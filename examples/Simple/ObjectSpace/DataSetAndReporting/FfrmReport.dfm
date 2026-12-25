object frmReport: TfrmReport
  Left = 0
  Top = 0
  Caption = 'Buildings and residents as data sets'
  ClientHeight = 400
  ClientWidth = 520
  Color = clBtnFace
  Font.Charset = DEFAULT_CHARSET
  Font.Color = clWindowText
  Font.Height = -12
  Font.Name = 'Segoe UI'
  Font.Style = []
  Position = poScreenCenter
  OnClose = FormClose
  TextHeight = 15
  object lblBuildings: TLabel
    Left = 10
    Top = 10
    Width = 185
    Height = 15
    Caption = 'Buildings (TBoldDataSet bdsBuilding)'
  end
  object lblResidents: TLabel
    Left = 10
    Top = 202
    Width = 280
    Height = 15
    Caption = 'Residents of the selected building (bdsResident)'
  end
  object grdBuildings: TDBGrid
    Left = 10
    Top = 30
    Width = 500
    Height = 160
    DataSource = dsBuilding
    Options = [dgTitles, dgIndicator, dgColumnResize, dgColLines, dgRowLines, dgRowSelect, dgAlwaysShowSelection]
    ReadOnly = True
    TabOrder = 0
  end
  object grdResidents: TDBGrid
    Left = 10
    Top = 222
    Width = 500
    Height = 168
    DataSource = dsResident
    Options = [dgTitles, dgIndicator, dgColumnResize, dgColLines, dgRowLines, dgRowSelect, dgAlwaysShowSelection]
    ReadOnly = True
    TabOrder = 1
  end
  object dsBuilding: TDataSource
    DataSet = bdsBuilding
    Left = 456
    Top = 40
  end
  object dsResident: TDataSource
    DataSet = bdsResident
    Left = 456
    Top = 232
  end
  object blhBuildings: TBoldListHandle
    RootHandle = dmMain.bshMain
    Expression = 'Building.allInstances'
    Left = 320
    Top = 40
  end
  object blhResidents: TBoldListHandle
    RootHandle = blhBuildings
    Expression = 'residents'
    Left = 320
    Top = 232
  end
  object bdsResident: TBoldDataSet
    FieldDescriptions = <
      item
        BoldProperties.Expression = 'firstName'
        FieldName = 'First Name'
      end
      item
        BoldProperties.Expression = 'lastName'
        FieldName = 'Last Name'
      end>
    AutoOpen = False
    BoldHandle = blhResidents
    Left = 392
    Top = 232
  end
  object bdsBuilding: TBoldDataSet
    FieldDescriptions = <
      item
        BoldProperties.Expression = 'zipCode'
        FieldName = 'Zip Code'
      end
      item
        BoldProperties.Expression = 'address'
        FieldName = 'Address'
      end>
    AutoOpen = False
    BoldHandle = blhBuildings
    Left = 392
    Top = 40
  end
end
