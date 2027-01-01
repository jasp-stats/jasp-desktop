#ifndef FILTER_H
#define FILTER_H

#include "datasetbasenode.h"
#include "variableinfo.h"
#include <string>
#include <vector>
#include "utils.h"

#define DEFAULT_FILTER_JSON	"{\"formulas\":[]}"
#define DEFAULT_FILTER_GEN	"generatedFilter <- rep(TRUE, rowcount)"
#define DEFAULT_FILTER_NAME "DEFAULT_FILTER"

class DataSet;
class VariableInfo;
class FilteredData;
class SortedData;
class VarInfoModelProxy;
class DatabaseInterface;
class LabelFilterGenerator;

///Interface to sqlite Filters table
///
/// It both stores the values of the filter, it also stores the R-filter constructor filter and errormsgs.
/// Instead of sending all the data through json we now just tell the desktop when we are finished.
/// "revision" and sqlite then make sure it gets properly synchronized in Desktop
///
/// If a filter has a name it is used by an analysis only, if not it is part of the DataSet and coupled with the GUI
/// This means the user can (when the filter is selected) dis/enable labels and they become part of this filter.
/// The same goes for drag'n'drop filter and or Rfilter
/// Perhaps later this will be done in a different way
/// (maybe the user-gui editable filters also need a name or something later, although I guess a title/description is probably better in that case)
class Filter : public DataSetBaseNode, public VariableInfoProvider
{
	Q_OBJECT
	
	friend DataSet;
	
	Q_PROPERTY( QString			name				READ nameQ											NOTIFY nameChanged				)
	Q_PROPERTY( QString			generatedFilter		READ generatedFilterQ	WRITE setGeneratedFilterQ	NOTIFY generatedFilterChanged	)
	Q_PROPERTY( QString			rFilter				READ rFilterQ			WRITE setRFilterQ			NOTIFY rFilterChanged			)
	Q_PROPERTY( QString			constructorJson		READ constructorJsonQ	WRITE setConstructorJsonQ	NOTIFY constructorJsonChanged	)
	Q_PROPERTY( QString			constructorR		READ constructorRQ		WRITE setConstructorRQ		NOTIFY constructorRChanged		)
	Q_PROPERTY( QString			statusBarText		READ statusBarText									NOTIFY statusBarTextChanged		)
	Q_PROPERTY( QString			filterErrorMsg		READ filterErrorMsgQ								NOTIFY filterErrorMsgChanged	)
	Q_PROPERTY( bool			hasFilter			READ hasFilter										NOTIFY hasFilterChanged			)
	Q_PROPERTY( QString			defaultRFilter		READ defaultRFilter									NOTIFY defaultRFilterChanged	)
	Q_PROPERTY( int				filteredRowCount	READ filteredRowCount								NOTIFY filteredRowCountChanged	)
	Q_PROPERTY( bool			invalidated			READ invalidated									NOTIFY invalidatedChanged		)
	Q_PROPERTY( QString			sortColumnName		READ sortColumnNameQ								NOTIFY sortChanged				) ///< The column the rows of this filter are sorted on ("" = no sort), "a filter is a dataset view"
	Q_PROPERTY( bool			sortAscending		READ sortAscending									NOTIFY sortChanged				)
	Q_PROPERTY( VariableInfo *	varInfo				READ varInfo										CONSTANT						)

public:
			int					rowCount(		const QModelIndex &parent = QModelIndex())										const	override;
			int					columnCount(	const QModelIndex &parent = QModelIndex())										const	override;
			QVariant			data(			const QModelIndex &index, int role = Qt::DisplayRole)							const	override;
	

	DataSet					*	data()				const { return _data;					}
	int							id()				const { return _id;						}
	const std::string		&	name()				const { return _name;					}
	bool						isDataSetFilter()	const { return _name.empty();			} ///< If the Filter has a name it is created by an analysis or something. Otherwise it represents a (possible) combination of a drag'n'drop filter, labels-filter and/or R-filter as manually entered in the GUI
	const std::string		&	rFilter()			const { return _rFilter;				}
	const std::string		&	generatedFilter()	const;
	const std::string		&	constructorJson()	const { return _constructorJson;		}
	const std::string		&	constructorR()		const { return _constructorR;			}
	bool						invalidated()		const { return _invalidated;			}
	///< Sticky "the loaded results differ from the in-memory copy" flag, set by
	///  dbLoadResultAndError whenever the values or error changed - including when a
	///  checkForUpdates pass consumed the change before the reply path could see it. Consumed
	///  (and cleared) by setInvalidated(false), which hands it to the workspace's validation
	///  walk: consumers must re-run when the mask they read actually changed, not just when
	///  their deferred dispatch gate opens.
	bool						resultsChanged()	const { return _resultsChanged;			}
	bool						consumeResultsChanged()							{ const bool changed = _resultsChanged; _resultsChanged = false; return changed; }
	const std::string		&	errorMsg()			const { return _errorMsg;				}
	const std::vector<bool>	&	filtered()			const { return _filtered;				}

	///< The extended-mask row acceptance every consumer of the mask shares: a row beyond the end
	///< of the mask counts as accepted (the mask lags the dataset until its own engine reply or
	///< sync lands, e.g. rows added while a named filter is shown). Kept in ONE place on purpose:
	///< deliveryRows(), rbridge's accepted-rank and FilteredData::filterAcceptsRow must agree.
	bool						acceptsRow(size_t rawRow)	const { return _filtered.size() <= rawRow || _filtered[rawRow]; }
	int							filteredRowCount()	const { return _filteredRowCount;		}
	const std::string		&	sortColumn()		const { return _sortColumn;				}
	bool						sortAscending()		const { return _sortAscending;			}

	QString						nameQ()					const;
	QString						title()					const { return _name == DEFAULT_FILTER_NAME ? QObject::tr("Default filter") : nameQ(); };
	QString						rFilterQ()				const;
	QString						constructorRQ()			const;
	QString						statusBarText()			const	{ return _statusBarText;			}
	QString						filterErrorMsgQ()		const;
	QString						generatedFilterQ()		const;
	QString						constructorJsonQ()		const;
	QString						sortColumnNameQ()		const;

	void						dbCreate();
	void						dbUpdate(bool writeFiltered = false);
	void						dbUpdateErrorMsg();
	bool						dbLoad();
	bool						dbLoadResultAndError();					///< Loads (updated) filtervalues from database and the (possible) error msg, returns true if the values or the error changed (NOT "an error is set"!)
	void						dbDelete();
	void						incRevision() override;
	bool						checkForUpdates();
			
	bool						columnUsed(const QString & name) const;

	static	const QString	&	defaultRFilter();

	bool						hasFilter()				const;

	void						setRFilterQ(		const QString & newRFilter			);
	void						setConstructorRQ(	const QString & newConstructorR		);
	void						setGeneratedFilterQ(const QString & newGeneratedFilter	);
	void						setConstructorJsonQ(const QString & newconstructorJson	);
	void						setFilterErrorMsgQ(	const QString & newFilterErrorMsg	);
	void						setStatusBarText(	const QString & newStatusBarText	);
	
	void						setRFilter(			const std::string	& rFilter);
	void						setGeneratedFilter(	const std::string	& generatedFilter);
	void						setConstructorJson(	const std::string	& constructorJson);
	void						setConstructorR(	const std::string	& constructorR);
	void						setSort(			const std::string	& sortColumn, bool sortAscending);	///< Stores the row sort (empty name = no sort), writes it to the db and invalidates the filter: the delivered row order changed
	void						setSortQ(			const QString		& sortColumn, bool sortAscending);
	void						setInvalidated(		bool			 	  invalidated);
	void						setErrorMsg(		const std::string	& errorMsg);
	void						setName(			const std::string	& name);
	bool						setFilterVector(	const boolvec		& filterResult);
	void						setFilterValueNoDB(	size_t	row, bool val);
	void						setRowCount(		size_t	rows);
	void						setId(				int		id);

	stringset					columnsUsedInConstructor()	const;
	stringset					columnsUsedInRFilter()		const;

	static bool					filterNameIsFree(DataSet * dataSet, const std::string & filterName);

	void						reset();

	DatabaseInterface		&	db();
	const DatabaseInterface	&	db() const;
	
	VariableInfo			*	varInfo();
	SortedData				*	sortedData();							///< This filter's sorted row view (DataSet -> SortedData), created on first use: the order the rows are shown AND delivered in
	FilteredData			*	rowFilteredData();
	VarInfoModelProxy		*	rowFilteredVarInfo();
	VarInfoModelProxy		*	rowFilteredVarInfo()	const;
	SortedData				*	sortedData()			const;			///< Non-creating read: nullptr until sortedData() was called
	FilteredData			*	rowFilteredData()		const;
	VariableInfo			*	varInfo()				const;
	QAbstractItemModel		*	providerModel() override;
	QVariant					provideInfo(varInfoType info, const QString& name = "", int row = 0)			const	override;
	bool						absorbInfo(	varInfoType info, const QString& name,		int row, QVariant value)		override;
	///< This filter's own namespace view: a non-owning {canonical of its DataSet,
	///< prefix "JASPColumn_D<dsId>_F<filterId>_"} handle. Consumers that en-/decode column names
	///< through the provider chain (host selections!) get the namespace of THIS filter, never the
	///< process-global current one. See VariableInfoProvider::columnEncoder.
	ColumnEncoder			*	columnEncoder() override;
signals:
	void						nameChanged();
	void						rFilterChanged();
	void						filteredChanged();
	void						updateStatusBar();
	void						hasFilterChanged();
	void						invalidatedChanged();
	void						refreshAllAnalyses(Filter * f);
	void						refreshAllCompCols(Filter * f);
	void						dataSetShouldRefresh(bool doColumnsToo=true);
	void						constructorRChanged();
	void						statusBarTextChanged();
	void						filterErrorMsgChanged();
	void						defaultRFilterChanged(); //should we cll this on a language change? Or does it automatically go right cause we reset qml?
	void						generatedFilterChanged();
	void						constructorJsonChanged();
	void						filteredRowCountChanged();
	void						sortChanged();
	
protected:
	void						calculateFilteredRowCount();
	void						rescanForColumns();
	void						connectionCreation();

private:
			///< (Re)create the namespace view once _id is final (dbCreate/dbLoad/setId); no-op
			///< while it already matches this filter's (datasetId, filterId). The view registers
			///< its block in the global decode table; destroying it erases the block again, so a
			///< deleted filter's tokens go raw.
			void				ensureColumnView();
			void				dropColumnView();
	
protected slots:
	void						datasetChanged(int dataSetId, QStringList changedColumns, QStringList missingColumns, QMap<QString, QString> changeNameColumns, bool rowCountChanged, bool);
	

private:
	Filter(DataSet * data);
	Filter(DataSet * data, const std::string & name, bool createIfMissing = true);
	~Filter() override;

	DataSet					*	_data				= nullptr;
	ColumnEncoder			*	_columnView			= nullptr;	///< this filter's view on its dataset's canonical mint
	int							_id					= -1,
								_filteredRowCount	= 0;
	std::string					_rFilter			= "",
								_generatedFilter	= "",
								_constructorJson	= "",
								_constructorR		= "",
								_errorMsg			= "",
								_name				= "",
								_sortColumn			= "";
	bool						_invalidated		= false;
	bool						_resultsChanged		= false;	///< sticky, see consumeResultsChanged()
	bool						_resultsMaterialized	= false;///< the in-memory mask was loaded from the db at least once
	bool						_isNew				= false;	///< made by the user now, and not loaded from a file
	bool						_sortAscending		= true;
	boolvec						_filtered;
	stringset					_columnsInConstructorJson,
								_columnsUsedInRFilter;
	QString						_statusBarText;
	LabelFilterGenerator	*	_labelGen			= nullptr;
	SortedData				*	_sortedData			= nullptr;
	FilteredData			*	_rowFilteredData	= nullptr;
	VarInfoModelProxy		*	_rowFilteredVarInfo	= nullptr;
	VariableInfo			*	_varInfo			= nullptr;
};

typedef std::vector<Filter*>	Filters;
typedef std::set<Filter*>		FilterSet;

#endif // FILTER_H
