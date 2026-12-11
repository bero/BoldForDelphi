object dmModelEditor: TdmModelEditor
  Height = 304
  Width = 400
  object rhModel: TBoldReferenceHandle
    StaticValueTypeName = 'UMLModel'
    Left = 40
    Top = 24
  end
  object lhClasses: TBoldListHandle
    RootHandle = rhModel
    Expression = 'classes'
    Left = 40
    Top = 88
  end
  object lhAttributes: TBoldListHandle
    RootHandle = lhClasses
    Expression = 'feature->filterOnType(UMLAttribute)'
    Left = 40
    Top = 152
  end
  object bdsClasses: TBoldDataSet
    FieldDescriptions = <
      item
        BoldProperties.Expression = 'name'
        FieldName = 'Name'
      end
      item
        BoldProperties.Expression = 'superclass.name'
        FieldName = 'Superclass'
      end
      item
        BoldProperties.Expression = 'isAbstract'
        FieldName = 'Abstract'
      end
      item
        BoldProperties.Expression = 'persistent'
        FieldName = 'Persistent'
      end>
    AutoOpen = False
    BoldHandle = lhClasses
    Left = 160
    Top = 88
  end
  object bdsAttributes: TBoldDataSet
    FieldDescriptions = <
      item
        BoldProperties.Expression = 'name'
        FieldName = 'Name'
      end
      item
        BoldProperties.Expression = 'typeName'
        FieldName = 'Type'
      end
      item
        BoldProperties.Expression = 'persistent'
        FieldName = 'Persistent'
      end
      item
        BoldProperties.Expression = 'derived'
        FieldName = 'Derived'
      end
      item
        BoldProperties.Expression = 
          'taggedValue['#39'Bold.ReverseDerive'#39'].value = '#39'True'#39
        FieldName = 'ReverseDerived'
      end
      item
        BoldProperties.Expression = 'owner.name'
        FieldName = 'Owner'
      end>
    AutoOpen = False
    BoldHandle = lhAttributes
    Left = 160
    Top = 152
  end
  object lhViolations: TBoldListHandle
    RootHandle = rhModel
    Expression = 'validator.violation->orderdescending(severity)'
    Left = 40
    Top = 216
  end
  object bdsViolations: TBoldDataSet
    FieldDescriptions = <
      item
        BoldProperties.Expression = 'severity.asString'
        FieldName = 'Severity'
      end
      item
        BoldProperties.Expression = 'description'
        FieldName = 'Description'
      end
      item
        BoldProperties.Expression = 'modelElement.name'
        FieldName = 'Element'
      end>
    AutoOpen = False
    BoldHandle = lhViolations
    Left = 160
    Top = 216
  end
  object lhRoles: TBoldListHandle
    RootHandle = lhClasses
    Expression = 'associationEnd.otherEnd->orderby(name)'
    Left = 280
    Top = 88
  end
  object bdsRoles: TBoldDataSet
    FieldDescriptions = <
      item
        BoldProperties.Expression = 'name'
        FieldName = 'Role'
      end
      item
        BoldProperties.Expression = 'type.name'
        FieldName = 'Class'
      end
      item
        BoldProperties.Expression = 'multiplicity'
        FieldName = 'Multiplicity'
      end
      item
        BoldProperties.Expression = 'isNavigable'
        FieldName = 'Navigable'
      end
      item
        BoldProperties.Expression = 'aggregation.asString'
        FieldName = 'Aggregation'
      end
      item
        BoldProperties.Expression = 'association.name'
        FieldName = 'Association'
      end
      item
        BoldProperties.Expression = 'association.derived'
        FieldName = 'Derived'
      end
      item
        BoldProperties.Expression = 'otherEnd.type.name'
        FieldName = 'Owner'
      end>
    AutoOpen = False
    BoldHandle = lhRoles
    Left = 280
    Top = 152
  end
  object lhOperations: TBoldListHandle
    RootHandle = lhClasses
    Expression = 'feature->filterOnType(UMLOperation)'
    Left = 360
    Top = 88
  end
  object bdsOperations: TBoldDataSet
    FieldDescriptions = <
      item
        BoldProperties.Expression = 'name'
        FieldName = 'Name'
      end
      item
        BoldProperties.Expression = 
          'parameter->select(kind <> #return)->collect((if kind = #inout ' +
          'then '#39'var '#39' else if kind = #out then '#39'out '#39' ' +
          'else if taggedValue['#39'Bold.IsConst'#39'].value = '#39'True'#39' ' +
          'then '#39'const '#39' else '#39#39' endif endif endif) + name + '#39': '#39' + ' +
          'typeName)->separate('#39'; '#39')'
        FieldName = 'Parameters'
      end
      item
        BoldProperties.Expression = 'parameter->select(kind = #return)->first.typeName'
        FieldName = 'ReturnType'
      end
      item
        BoldProperties.Expression = 'ownerScope = #classifier'
        FieldName = 'ClassMethod'
      end
      item
        BoldProperties.Expression = 'taggedValue['#39'Bold.OperationKind'#39'].value'
        FieldName = 'Kind'
      end
      item
        BoldProperties.Expression = 'owner.name'
        FieldName = 'Owner'
      end>
    AutoOpen = False
    BoldHandle = lhOperations
    Left = 360
    Top = 152
  end
end
