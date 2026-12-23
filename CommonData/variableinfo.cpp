#include "variableinfo.h"
#include "QQmlContext"
#include "dataset.h"
#include "column.h"
#include "QTimer"
#include <QPointer>
#include <QThread>

VariableInfo::VariableInfo(VariableInfoProvider* providerInfo, QObject * parent) :
	QObject(nullptr)
{
	QObject * targetParent = parent ? parent : (providerInfo && providerInfo->providerModel() ? providerInfo->providerModel() : nullptr);
	if(targetParent)
	{
		QThread * target = targetParent->thread();
		if(thread() != target)
			moveToThread(target);
		if(QThread::currentThread() == target)
			setParent(targetParent);
		else
		{
			QPointer<VariableInfo> self(this);
			QPointer<QObject> p(targetParent);
			QMetaObject::invokeMethod(p, [self, p]() { if(self && p) self->setParent(p); }, Qt::QueuedConnection);
		}
	}

	if(providerInfo)
		setProvider(providerInfo);
}

VariableInfo::~VariableInfo()
{
}

void VariableInfo::setProvider(VariableInfoProvider *provider)
{
	bool emitSome = _provider != provider;	//also on the first (null -> provider) assignment: consumers
											//connected to this VariableInfo must learn it now has data
	
	//Stop tracking the previous provider's death before overwriting the pointer (no-op if the
	//connection already fired because the provider died).
	disconnect(_providerDestroyedConnection);
	_provider = provider;
	
	if (!provider)
		return;
	
	//The provider is owned elsewhere (a Filter dies with its DataSet, a ColumnsModel with the
	//dataset teardown) and consumers can outlive it: track its QObject death and drop the raw
	//pointer, otherwise requestInfo() would call into freed memory.
	if(QObject * providerObj = dynamic_cast<QObject*>(provider))
		_providerDestroyedConnection = connect(providerObj, &QObject::destroyed, this, [this]()
		{
			_provider			= nullptr;
			_providerDestroyedConnection = QMetaObject::Connection();
			emit dataSetChanged();
			emit refresh();
		});
	
	connect(_provider->infoSignaller(),	&VarInfoSignaller::refresh,						this,	&VariableInfo::refresh				, Qt::UniqueConnection);
	connect(_provider->infoSignaller(),	&VarInfoSignaller::filterChanged,				this,	&VariableInfo::filterChanged		, Qt::UniqueConnection);
	connect(_provider->infoSignaller(),	&VarInfoSignaller::labelsChanged,				this,	&VariableInfo::labelsChanged		, Qt::UniqueConnection);
	connect(_provider->infoSignaller(),	&VarInfoSignaller::dataSetChanged,				this,	&VariableInfo::dataSetChanged		, Qt::UniqueConnection);
	connect(_provider->infoSignaller(),	&VarInfoSignaller::rowCountChanged,				this,	&VariableInfo::rowCountChanged		, Qt::UniqueConnection);
	connect(_provider->infoSignaller(),	&VarInfoSignaller::labelsReordered,				this,	&VariableInfo::labelsReordered		, Qt::UniqueConnection);
	connect(_provider->infoSignaller(),	&VarInfoSignaller::variablesChanged,			this,	&VariableInfo::variablesChanged		, Qt::UniqueConnection);
	connect(_provider->infoSignaller(),	&VarInfoSignaller::variableTypeChanged,			this,	&VariableInfo::variableTypeChanged	, Qt::UniqueConnection);
	connect(_provider->infoSignaller(),	&VarInfoSignaller::variableCountChanged,		this,	&VariableInfo::variableCountChanged	, Qt::UniqueConnection);
	connect(_provider->infoSignaller(),	&VarInfoSignaller::dataAvailableChanged,		this,	&VariableInfo::dataAvailableChanged	, Qt::UniqueConnection);
	connect(_provider->infoSignaller(),	&VarInfoSignaller::variableNamesChanged,		this,	&VariableInfo::variableNamesChanged	, Qt::UniqueConnection);
	
	if(emitSome)
	{
		emit dataSetChanged();
		emit filterChanged();
		emit refresh();
	}
}

int VariableInfo::rowCount()
{
	return _provider ? _provider->provideInfo(varInfoType::DataSetRowCount).toInt() : 0;
}

int VariableInfo::variableCount()
{
	return _provider ? _provider->provideInfo(varInfoType::VariableNames).toStringList().count() : 0;
}

bool VariableInfo::dataAvailable()
{
	return _provider ? _provider->provideInfo(varInfoType::DataAvailable).toBool() : false;
}

DataSet *VariableInfo::dataSet()
{
	return _provider ? reinterpret_cast<DataSet*>(_provider->provideInfo(varInfoType::DataSetPointer).value<void*>()) : nullptr;
}

VariableInfoProvider::VariableInfoProvider(QObject *parent)
{
	//The signaller must live in (and be parented from) the same thread as its owner. Providers such as
	//Filter are constructed on the AsyncLoader thread but their DataSetBaseNode base has already moved
	//them to the GUI thread, so parenting straight from here would either orphan the signaller on the
	//worker thread or trip QCoreApplication::sendEvent's cross-thread assert.
	_infoSignaller = new VarInfoSignaller(nullptr);

	if(parent)
	{
		QThread * target = parent->thread();

		if(_infoSignaller->thread() != target)
			_infoSignaller->moveToThread(target);

		if(QThread::currentThread() == target)
			_infoSignaller->setParent(parent);
	}
	
}

void VarInfoSignaller::labelChanged(const Column * column, QString orgLabel, QString newLabel)
{
	emit labelsChanged(column->nameQ(), QMap{std::make_pair(orgLabel, newLabel)});
}
