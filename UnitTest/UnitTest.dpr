program UnitTest;

{╔════════════════════════════════════════════════════════════════════════════╗
 ║ DUnitX Command Line Options                                                ║
 ╠════════════════════════════════════════════════════════════════════════════╣
 ║   --options:value      -opt:value    Options File                          ║
 ║   --hidebanner         -b            Hide the License Banner               ║
 ║   --xmlfile:value      -xml:value    XML output file path                  ║
 ║   --runlist:value      -rl:value     File listing tests to run             ║
 ║   --run:value          -r:value      Tests to run (comma-separated)        ║
 ║   --include:value      -i:value      Categories to include                 ║
 ║   --exclude:value      -e:value      Categories to exclude                 ║
 ║   --dontshowignored    -dsi          Don't show ignored tests              ║
 ║   --loglevel:value     -l:value      Logging: Information, Warning, Error  ║
 ║   --exitbehavior:value -exit:value   Exit: Continue (default), Pause       ║
 ║   --consolemode:value  -cm:value     Console: Off, Quiet, Verbose (default)║
 ║   -h  -?                             Show Usage                            ║
 ╠════════════════════════════════════════════════════════════════════════════╣
 ║ Examples:                                                                  ║
 ║   UnitTest.exe --run:TTFoo.TestBar   Run specific test                     ║
 ║   UnitTest.exe --exit:Pause          Pause before exit                     ║
 ╚════════════════════════════════════════════════════════════════════════════╝}

{$IFNDEF TESTINSIGHT}
{$APPTYPE CONSOLE}
{$ENDIF}

{$STRONGLINKTYPES ON}

uses
  {$IFDEF BOLD_FASTMM4}FastMM4,{$ENDIF} // first unit; only check_memory.ps1 builds with BOLD_FASTMM4 (configuration DebugFastMM4)
  TestRunner in 'Code\Main\TestRunner.pas',
  BoldTestCasePersistence in 'Code\Persistence\BoldTestCasePersistence.pas',
  BoldTestDatabaseConfig in 'Code\Persistence\BoldTestDatabaseConfig.pas',
  BoldTestCaseFireDAC in 'Code\Persistence\BoldTestCaseFireDAC.pas',
  BoldTestCaseDB in 'Code\Persistence\BoldTestCaseDB.pas',
  BoldTestCaseDBFireDAC in 'Code\Persistence\BoldTestCaseDBFireDAC.pas',
  BoldTestCaseUniDAC,
  Test.BoldExceptionTrace in 'Code\Common\Test.BoldExceptionTrace.pas',
  Test.BoldExceptionLog in 'Code\Common\Test.BoldExceptionLog.pas',
  Test.BoldTemplateExpander in 'Code\Common\Test.BoldTemplateExpander.pas',
  Test.BoldUMLTypes in 'Code\Common\Test.BoldUMLTypes.pas',
  jehoBCBoldTest in 'Code\ObjectSpace\jehoBCBoldTest.pas',
  Test.FetchInvalidAttribute in 'Code\ObjectSpace\Test.FetchInvalidAttribute.pas',
  TestModel1 in 'Code\Main\TestModel1.pas',
  BoldTestModel in 'Code\ObjectSpace\BoldTestModel.pas',
  maan_UndoRedoTestCaseUtils in 'Code\ObjectSpace\maan_UndoRedoTestCaseUtils.pas',
  maan_UndoRedoBase in 'Code\ObjectSpace\maan_UndoRedoBase.pas',
  maan_UndoRedoFireDAC in 'Code\ObjectSpace\maan_UndoRedoFireDAC.pas' {dmUndoRedoFireDAC: TDataModule},
  maan_FetchRefetch in 'Code\ObjectSpace\maan_FetchRefetch.pas',
  dmBoldTest in 'Code\ObjectSpace\dmBoldTest.pas' {BoldTestDM: TDataModule},
  BoldTestDMFireDAC in 'Code\ObjectSpace\BoldTestDMFireDAC.pas' {BoldTestDMFireDAC: TDataModule},
  Test.BoldUndoHandler in 'Code\ObjectSpace\Test.BoldUndoHandler.pas',
  Test.BoldOclError in 'Code\ObjectSpace\Test.BoldOclError.pas',
  Test.BoldOclClasses in 'Code\ObjectSpace\Test.BoldOclClasses.pas',
  Test.BoldOclLightWeightNodes in 'Code\ObjectSpace\Test.BoldOclLightWeightNodes.pas',
  Test.BoldOclEvaluation in 'Code\ObjectSpace\Test.BoldOclEvaluation.pas',
  Test.BoldOclExpressionCheck in 'Code\ObjectSpace\Test.BoldOclExpressionCheck.pas',
  Test.BoldOclPropEditor in 'Code\ObjectSpace\Test.BoldOclPropEditor.pas',
  Test.BoldOclObjectTimeStamp in 'Code\ObjectSpace\Test.BoldOclObjectTimeStamp.pas',
  Test.BoldSystem in 'Code\ObjectSpace\Test.BoldSystem.pas',
  Test.BoldSystemPersistent in 'Code\ObjectSpace\Test.BoldSystemPersistent.pas',
  Test.BoldLinks in 'Code\ObjectSpace\Test.BoldLinks.pas',
  Test.BoldExternalObjectSpaceEventHandler in 'Code\ObjectSpace\Test.BoldExternalObjectSpaceEventHandler.pas',
  Test.BoldFreeStandingValueFactories in 'Code\FreestandingValueSpace\Test.BoldFreeStandingValueFactories.pas',
  Test.BoldFreeStandingValues in 'Code\FreestandingValueSpace\Test.BoldFreeStandingValues.pas',
  Test.BoldDefaultTaggedValues in 'Code\Common\Test.BoldDefaultTaggedValues.pas',
  Test.BoldMemberTypeDictionary in 'Code\RTModel\Test.BoldMemberTypeDictionary.pas',
  Test.BoldGeneratedCodeDictionary in 'Code\RTModel\Test.BoldGeneratedCodeDictionary.pas',
  Test.BoldPersistenceHandle in 'Code\Persistence\Test.BoldPersistenceHandle.pas',
  Test.BoldPersistenceHandleDB in 'Code\Persistence\Test.BoldPersistenceHandleDB.pas',
  Test.BoldPersistenceNotifier in 'Code\Persistence\Test.BoldPersistenceNotifier.pas',
  Test.BoldDbParameter in 'Code\Persistence\Test.BoldDbParameter.pas',
  Test.BoldUpdatePrecondition in 'Code\Persistence\Test.BoldUpdatePrecondition.pas',
  Test.BoldPersistenceController in 'Code\Persistence\Test.BoldPersistenceController.pas',
  Test.BoldPersistenceOperationXMLStreaming in 'Code\Persistence\Test.BoldPersistenceOperationXMLStreaming.pas',
  Test.BoldDbValidator in 'Code\Persistence\Test.BoldDbValidator.pas',
  Test.BoldDbCopy in 'Code\Persistence\Test.BoldDbCopy.pas',
  Test.BoldDbCopyFireDAC in 'Code\Persistence\Test.BoldDbCopyFireDAC.pas',
  Test.BoldClientLibrary in 'Code\Persistence\Test.BoldClientLibrary.pas',
  Test.BoldFireDACInterfaces in 'Code\Persistence\Test.BoldFireDACInterfaces.pas',
  Test.BoldAbstractSnooper in 'Code\Persistence\Test.BoldAbstractSnooper.pas',
  Test.BoldAbstractObjectUpgraderHandle in 'Code\Persistence\Test.BoldAbstractObjectUpgraderHandle.pas',
  Test.BoldPMapperLists in 'Code\PMapper\Test.BoldPMapperLists.pas',
  Test.BoldSQLMappingInfo in 'Code\PMapper\Test.BoldSQLMappingInfo.pas',
  Test.BoldSqlParameterization in 'Code\PMapper\Test.BoldSqlParameterization.pas',
  Test.BoldSqlNodes in 'Code\PMapper\Test.BoldSqlNodes.pas',
  Test.BoldPMappersDefault in 'Code\PMapper\Test.BoldPMappersDefault.pas',
  Test.BoldPMappersDefaultMocks in 'Code\PMapper\Test.BoldPMappersDefaultMocks.pas',
  Test.BoldPMTransactionGuards in 'Code\PMapper\Test.BoldPMTransactionGuards.pas',
  BoldDbEvolutorScenarios in 'Code\PMapper\BoldDbEvolutorScenarios.pas',
  Test.BoldDbEvolutor in 'Code\PMapper\Test.BoldDbEvolutor.pas',
  Test.BoldOldValueHandler in 'Code\ObjectSpace\Test.BoldOldValueHandler.pas',
  Test.BoldAbstractObjectUpgrader in 'Code\PMapper\Test.BoldAbstractObjectUpgrader.pas',
  Test.BoldSQLDatabaseConfig in 'Code\PMapper\Test.BoldSQLDatabaseConfig.pas',
  BoldTestFramework in 'Code\Common\BoldTestFramework.pas',
  Test.BoldUtils in 'Code\Common\Test.BoldUtils.pas',
  Test.BoldComponentPlatforms in 'Code\Common\Test.BoldComponentPlatforms.pas',
  Test.PersistenceFireDAC in 'Code\Persistence\Test.PersistenceFireDAC.pas',
  BoldPersistenceScenarios in 'Code\Persistence\BoldPersistenceScenarios.pas',
  Test.PersistenceScenariosFireDAC in 'Code\Persistence\Test.PersistenceScenariosFireDAC.pas',
  Test.PersistenceScenariosUniDAC,
  Test.PersistenceUniDAC,
  Test.BoldDbEvolutorUniDAC,
  Test.BoldBatchQueries in 'Code\Persistence\Test.BoldBatchQueries.pas',
  Test.BoldDatabaseTableExists in 'Code\Persistence\Test.BoldDatabaseTableExists.pas',
  Benchmark.BoldFetch in 'Code\Persistence\Benchmark.BoldFetch.pas',
  Benchmark.BoldIdListSql in 'Code\Persistence\Benchmark.BoldIdListSql.pas',
  Test.BoldSqlParameterizationBlocks in 'Code\Persistence\Test.BoldSqlParameterizationBlocks.pas',
  Test.BoldDBInterfacesLogging in 'Code\Persistence\Test.BoldDBInterfacesLogging.pas',
  Test.BoldGUIDUtils in 'Code\Common\Test.BoldGUIDUtils.pas',
  Test.BoldIsoDateTime in 'Code\Common\Test.BoldIsoDateTime.pas',
  Test.BoldMD5 in 'Code\ProductControl\Test.BoldMD5.pas',
  Test.BoldThreadSafeQueue in 'Code\Propagator\Test.BoldThreadSafeQueue.pas',
  Test.BoldThread in 'Code\Common\Test.BoldThread.pas',
  Test.BoldThreadSafeLog in 'Code\Common\Test.BoldThreadSafeLog.pas',
  Test.BoldLogInterfaces in 'Code\Common\Test.BoldLogInterfaces.pas',
  Test.BoldLogHandler in 'Code\Common\Test.BoldLogHandler.pas',
  Test.BoldDebugActions in 'Code\Common\Test.BoldDebugActions.pas',
  Test.BoldGuard in 'Code\Common\Test.BoldGuard.pas',
  Test.BoldQueue in 'Code\Common\Test.BoldQueue.pas',
  Test.BoldRegEx in 'Code\Common\Test.BoldRegEx.pas',
  Test.BoldEnvironment in 'Code\Common\Test.BoldEnvironment.pas',
  Test.BoldContainers in 'Code\Common\Test.BoldContainers.pas',
  Test.BoldControlPack in 'Code\Common\Test.BoldControlPack.pas',
  Test.BoldExternalizedReferences in 'Code\Common\Test.BoldExternalizedReferences.pas',
  Test.BoldStubs in 'Code\Common\Test.BoldStubs.pas',
  Test.BoldTestFramework in 'Code\Common\Test.BoldTestFramework.pas',
  Test.BoldUMLTaggedValues in 'Code\Common\Test.BoldUMLTaggedValues.pas',
  Test.BoldIndexCollection in 'Code\Common\Test.BoldIndexCollection.pas',
  Test.BoldEventQueue in 'Code\Common\Test.BoldEventQueue.pas',
  Test.BoldTaggedValueList in 'Code\Common\Test.BoldTaggedValueList.pas',
  Test.BoldSharedStrings in 'Code\Common\Test.BoldSharedStrings.pas',
  Test.BoldBase in 'Code\Common\Test.BoldBase.pas',
  Test.BoldNamedValueList in 'Code\Common\Test.BoldNamedValueList.pas',
  Test.BoldHashIndexes in 'Code\Common\Test.BoldHashIndexes.pas',
  Test.BoldDeriver in 'Code\Common\Test.BoldDeriver.pas',
  Test.BoldSubscription in 'Code\Common\Test.BoldSubscription.pas',
  Test.BoldSubscribableCollection in 'Code\Common\Test.BoldSubscribableCollection.pas',
  Test.BoldBase64 in 'Code\Common\Test.BoldBase64.pas',
  Test.BoldSorter in 'Code\Common\Test.BoldSorter.pas',
  Test.BoldTaggedValueSupport in 'Code\Common\Test.BoldTaggedValueSupport.pas',
  Test.BoldNameExpander in 'Code\Common\Test.BoldNameExpander.pas',
  Test.BoldTypeNameDictionary in 'Code\Common\Test.BoldTypeNameDictionary.pas',
  Test.BoldGlobalId in 'Code\ValueSpace\Test.BoldGlobalId.pas',
  Test.BoldCondition in 'Code\ValueSpace\Test.BoldCondition.pas',
  Test.BoldDefaultXMLStreaming in 'Code\ValueSpace\Test.BoldDefaultXMLStreaming.pas',
  Test.BoldDefaultId in 'Code\ValueSpace\Test.BoldDefaultId.pas',
  Test.BoldId in 'Code\ValueSpace\Test.BoldId.pas',
  jehoBoldTestDataModule in 'Code\ObjectSpace\jehoBoldTestDataModule.pas',
  Test.BoldAttributes in 'Code\ObjectSpace\Test.BoldAttributes.pas',
  Test.BoldElements in 'Code\ObjectSpace\Test.BoldElements.pas',
  Test.BoldUMLModelValidator in 'Code\UMLModel\Test.BoldUMLModelValidator.pas',
  Test.BoldModel in 'Code\UMLModel\Test.BoldModel.pas',
  Test.BoldUMLModelEditForm in 'Code\UMLModel\Test.BoldUMLModelEditForm.pas',
  Test.BoldListHandle in 'Code\Handles\Test.BoldListHandle.pas',
  Test.BoldActions in 'Code\Handles\Test.BoldActions.pas',
  Test.BoldDataSet in 'Code\Handles\Test.BoldDataSet.pas',
  Test.BoldCaptionController in 'Code\Handles\Test.BoldCaptionController.pas',
  Test.BoldCheckBox in 'Code\Handles\Test.BoldCheckBox.pas',
  Test.BoldComboBox in 'Code\Handles\Test.BoldComboBox.pas',
  Test.BoldEdit in 'Code\Handles\Test.BoldEdit.pas',
  Test.BoldGrid in 'Code\Handles\Test.BoldGrid.pas',
  Test.BoldGridCore in 'Code\Handles\Test.BoldGridCore.pas',
  Test.BoldImage in 'Code\Handles\Test.BoldImage.pas',
  Test.BoldLabel in 'Code\Handles\Test.BoldLabel.pas',
  Test.BoldListBox in 'Code\Handles\Test.BoldListBox.pas',
  Test.BoldMemo in 'Code\Handles\Test.BoldMemo.pas',
  Test.BoldTrackBar in 'Code\Handles\Test.BoldTrackBar.pas',
  Test.BoldTreeView in 'Code\Handles\Test.BoldTreeView.pas',
  Test.BoldXCVTreeView in 'Code\Handles\Test.BoldXCVTreeView.pas',
  Test.BoldNavigator in 'Code\Handles\Test.BoldNavigator.pas',
  Test.BoldNavigatorCore in 'Code\Handles\Test.BoldNavigatorCore.pas',
  Test.BoldPageControl in 'Code\Handles\Test.BoldPageControl.pas',
  Test.BoldProgressBar in 'Code\Handles\Test.BoldProgressBar.pas',
  Test.BoldPropertiesController in 'Code\Handles\Test.BoldPropertiesController.pas',
  Test.BoldRichEdit in 'Code\Handles\Test.BoldRichEdit.pas',
  Test.BoldStringsPropertyController in 'Code\Handles\Test.BoldStringsPropertyController.pas',
  Test.BoldSortedHandle in 'Code\Handles\Test.BoldSortedHandle.pas',
  Test.BoldFilteredHandle in 'Code\Handles\Test.BoldFilteredHandle.pas',
  Test.BoldDerivedHandle in 'Code\Handles\Test.BoldDerivedHandle.pas',
  Test.BoldOclVariables in 'Code\Handles\Test.BoldOclVariables.pas',
  Test.BoldOclRepository in 'Code\Handles\Test.BoldOclRepository.pas',
  Test.BoldSystemHandle in 'Code\Handles\Test.BoldSystemHandle.pas',
  Test.BoldUnloaderHandle in 'Code\Handles\Test.BoldUnloaderHandle.pas',
  Test.BoldCollections in 'Code\Common\Test.BoldCollections.pas',
  Test.BoldSSExcept in 'Code\ObjectSpace\Test.BoldSSExcept.pas',
  Test.BoldDefs in 'Code\Common\Test.BoldDefs.pas',
  Test.BoldURI in 'Code\Common\Test.BoldURI.pas',
  Test.BoldDirectoryTraverser in 'Code\Common\Test.BoldDirectoryTraverser.pas',
  Test.BoldFileHandler in 'Code\Common\Test.BoldFileHandler.pas',
  Test.BoldPlatform in 'Code\Common\Test.BoldPlatform.pas',
  Test.BoldXMLStreaming in 'Code\Common\Test.BoldXMLStreaming.pas',
  Test.BoldLogReceiverInterface in 'Code\Common\Test.BoldLogReceiverInterface.pas',
  { Mock tests using Delphi-Mocks framework }
  Test.BoldDBInterfacesMock in 'Code\Mocks\Test.BoldDBInterfacesMock.pas',
  { Integration tests with transaction rollback }
  BoldTestPersistence in 'Code\Integration\BoldTestPersistence.pas',
  BoldDatabaseOperationsTestCase in 'Code\Integration\BoldDatabaseOperationsTestCase.pas',
  Test.BoldPersistence in 'Code\Integration\Test.BoldPersistence.pas',
  Test.BoldMeta in 'Code\MoldModel\Test.BoldMeta.pas',
  Test.BoldHTTPPersistenceControllerClient in 'Code\Persistence\Test.BoldHTTPPersistenceControllerClient.pas',
  TestVclExceptionReporter in 'Code\Main\TestVclExceptionReporter.pas';

{$R *.res}

begin
  // Started by the out-of-process tests of the exception log: raises here
  BoldExceptionLogRunChildWhenAsked;
  RunTests;
end.
