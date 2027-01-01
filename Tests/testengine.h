#ifndef TESTENGINE_H
#define TESTENGINE_H


#include <QTest>

class EngineRepresentation;
class DataSetPackage;
class EngineSync;
class Importer;
class DataSet;
class Filter;
class VariableInfo;

class TestEngine: public QObject
{
    Q_OBJECT
private slots:
    void    init();
	void	cleanup();
    void    testFilters();
    void    testFilterThroughUIChain();
    void    testReloadNeverReportsEmptyColumnNames();
    void    initTestCase();
    void    testComputedColumns();
    void    testComputedAfterOpeningAnotherFile();
	void    testComputedColumnCascade();
	void    testComputedDataSet();
    void    testComputedDataSetRecipes();
    void    testVariableInfoPerFilter();
	void    testEngineRegistryPropagatesColumnMutations();
	void	testScriptConstructorFuzz();
	void	testQualifiedSliceReferencesEndToEnd();
	void	testQualifiedConstructorReferencesEndToEnd();
	void	testFilterVectorReferencesEndToEnd();
	void	testFilterVectorReadSideBehavior();
	void	testAnalysisRunEncodesOptionsAgainstTheShownFilter();
	void    testBatchAnalysis();
	void    testBatchCreationGate();
	void	testDateDatetimeNativeDelivery();
	void	testDescriptivesSingleVariableCompletes();

private:
	EngineSync				*	_engines	= nullptr;
	EngineRepresentation	*	_engineRep	= nullptr;
	DataSetPackage			*	_pkg		= nullptr;
	DataSet					*	_data		= nullptr;
	Importer				*	_importer	= nullptr;
	const char				*	_debugCsv	= "";
};

#endif // TESTENGINE_H
