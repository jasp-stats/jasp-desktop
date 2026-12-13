//
// Copyright (C) 2013-2026 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//
#ifndef RECIPEPARAMSMODEL_H
#define RECIPEPARAMSMODEL_H

#include <QObject>
#include <QQmlListProperty>
#include <QVariantList>
#include <QVariantMap>
#include <json/json.h>

#include "datasetrecipes.h"

/// The editor state of the three dataset recipes (long-to-wide, wide-to-long, merge): proper
/// QObjects instead of `var` JS objects, so QML only binds and displays - every mutation
/// happens here and notifies, which keeps the pane bindings reactive by construction (a field
/// write on a var property's JS object notifies nothing, which is exactly why the params used
/// to go stale).
///
/// The state is the SAME shape that is stored in the dataset's constructorJson
/// ({"recipe": ..., "params": {...}}): the models serialize themselves through the shared
/// ColumnRef json helpers in DataSetRecipes, so stored files and the stamp-aware patchers keep
/// round-tripping unchanged. Foreign merge entries are stamped with their input's provenance
/// only in toJsonObject - the state itself stays stamp-free.

class RecipeColumnEntries : public QObject
{
	Q_OBJECT

	Q_PROPERTY(QVariantList entries READ entries NOTIFY entriesChanged) ///< [{columnName, columnType?, dataSetTitle?, filterName?}]

public:
	explicit RecipeColumnEntries(QObject * parent = nullptr) : QObject(parent) {}

	QVariantList	entries() const;
	QStringList		names() const; ///< plain column names, in selection order

	Q_INVOKABLE void	toggle(const QString & columnName);				///< add/remove the column's entry
	Q_INVOKABLE void	setOverride(const QString & columnName, int requestedType); ///< transform-on-demand override (constructor semantics); creates the entry if needed
	void				setNames(const QStringList & columnNames); ///< replace the selection by these plain (override-free) entries

	void				fromJson(const Json::Value & array);
	Json::Value			toJson() const;
	void				reset() { setEntries({}); }

signals:
	void	entriesChanged();

private:
	void	setEntries(std::vector<DataSetRecipes::ColumnRef> refs);

	std::vector<DataSetRecipes::ColumnRef>	_entries;
};

/// One wide-to-long measure group: the columns that become one value column. The value column's
/// name and the levels are derived from the column names (shared prefix), see WideToLongParams.
class MeasureGroup : public QObject
{
	Q_OBJECT

	Q_PROPERTY(RecipeColumnEntries * measureColumns READ measureColumns CONSTANT)

public:
	explicit MeasureGroup(QObject * parent = nullptr);

	RecipeColumnEntries *	measureColumns() const { return _measureColumns; }

private:
	RecipeColumnEntries *	_measureColumns;
};

class WideToLongParams : public QObject
{
	Q_OBJECT

	Q_PROPERTY(RecipeColumnEntries *	idColumns		READ idColumns		CONSTANT)
	Q_PROPERTY(int						groupCount		READ groupCount		NOTIFY groupsChanged)
	Q_PROPERTY(QString					keyColumnName	READ keyColumnName	WRITE setKeyColumnName	NOTIFY keyColumnNameChanged)
	///< All groups must span the same levels (one column per measurement occasion, derived from
	///< a shared name prefix); the pane blocks the apply when they do not.
	Q_PROPERTY(bool						levelsConsistent READ levelsConsistent NOTIFY levelsChanged)
	Q_PROPERTY(QString					levelsWarning	READ levelsWarning	NOTIFY levelsChanged)

public:
	explicit WideToLongParams(QObject * parent = nullptr);

	RecipeColumnEntries *	idColumns() const { return _idColumns; }
	int						groupCount() const { return int(_groups.size()); }
	QString					keyColumnName() const { return _keyColumnName; }
	void					setKeyColumnName(const QString & keyColumnName);
	bool					levelsConsistent() const;
	QString					levelsWarning() const;

	Q_INVOKABLE MeasureGroup *	group(int index) const { return _groups[size_t(index)]; }
	Q_INVOKABLE void			addGroup();
	Q_INVOKABLE void			removeGroup(int index);
	///< The value column's name + levels derived from a group's entries (the longest common
	///< prefix minus a trailing separator): {valueName, levels}. The single source both the
	///< pane's group titles and the params serialization use. Takes the ENTRIES (not names)
	///< so bindings through the entries property stay tracked.
	Q_INVOKABLE QVariantMap		deriveGroupMeta(const QVariantList & entries) const;

	void	fromJson(const Json::Value & params);
	Json::Value	toJson() const;

signals:
	void	groupsChanged();
	void	keyColumnNameChanged();
	void	levelsChanged();

private:
	RecipeColumnEntries *			_idColumns;
	std::vector<MeasureGroup *>		_groups;
	QString							_keyColumnName = "condition";
};

class LongToWideParams : public QObject
{
	Q_OBJECT

	Q_PROPERTY(RecipeColumnEntries * idColumns		 READ idColumns			CONSTANT)
	Q_PROPERTY(RecipeColumnEntries * conditionColumns READ conditionColumns	CONSTANT)
	Q_PROPERTY(RecipeColumnEntries * measureColumns	 READ measureColumns	CONSTANT)
	Q_PROPERTY(QVariantMap renames READ renames WRITE setRenames NOTIFY renamesChanged) ///< generated wide column name -> custom name

public:
	explicit LongToWideParams(QObject * parent = nullptr);

	RecipeColumnEntries *	idColumns()			const { return _idColumns; }
	RecipeColumnEntries *	conditionColumns()	const { return _conditionColumns; }
	RecipeColumnEntries *	measureColumns()	const { return _measureColumns; }
	QVariantMap				renames()			const { return _renames; }
	void					setRenames(const QVariantMap & renames);

	void	fromJson(const Json::Value & params);
	Json::Value	toJson() const;

signals:
	void	renamesChanged();

private:
	RecipeColumnEntries *	_idColumns;
	RecipeColumnEntries *	_conditionColumns;
	RecipeColumnEntries *	_measureColumns;
	QVariantMap				_renames;
};

class MergeInput : public QObject
{
	Q_OBJECT

	Q_PROPERTY(int						filterId	READ filterId	WRITE setFilterId	NOTIFY filterIdChanged)
	Q_PROPERTY(QString					joinType	READ joinType	WRITE setJoinType	NOTIFY joinTypeChanged)
	Q_PROPERTY(RecipeColumnEntries *	keyColumns	READ keyColumns	CONSTANT)
	Q_PROPERTY(RecipeColumnEntries *	columns		READ columns	CONSTANT)

public:
	explicit MergeInput(QObject * parent = nullptr);

	int						filterId() const { return _filterId; }
	void					setFilterId(int filterId);
	QString					joinType() const { return _joinType; }
	void					setJoinType(const QString & joinType);
	RecipeColumnEntries *	keyColumns() const { return _keyColumns; }
	RecipeColumnEntries *	columns() const { return _columns; }

signals:
	void	filterIdChanged();
	void	joinTypeChanged();

private:
	int						_filterId = -1;
	QString					_joinType = "inner";
	RecipeColumnEntries *	_keyColumns;
	RecipeColumnEntries *	_columns;
};

class MergeParams : public QObject
{
	Q_OBJECT

	Q_PROPERTY(int		inputCount READ inputCount NOTIFY inputsChanged)
	///< The pane's live validation: at least two inputs, every input needs a dataset and key
	///< columns, and all inputs need the same number of key columns (matched positionally
	///< against the first input's).
	Q_PROPERTY(QString	warning READ warning NOTIFY inputsChanged)

public:
	explicit MergeParams(QObject * parent = nullptr);

	int				inputCount() const { return int(_inputs.size()); }
	QString			warning() const;

	Q_INVOKABLE MergeInput *	input(int index) const { return _inputs[size_t(index)]; }
	///< Adds an input, preselecting the first loaded dataset no other input uses yet (never the
	///< shown dataset itself: a merge cannot read its own output).
	Q_INVOKABLE void			addInput();
	Q_INVOKABLE void			removeInput(int index);
	///< Picks the input's dataset; a CHANGED dataset resets the input's keys and columns (they
	///< named the previous dataset's columns) and re-suggests them, see suggestDefaults.
	Q_INVOKABLE void			setInputFilter(int index, int filterId);
	///< A fresh merge pane starts with two prefilled inputs instead of an empty list: input 1 is
	///< the shown dataset's current input (when it has a usable one), input 2 the next dataset.
	Q_INVOKABLE void			ensureDefaultInputs();

	void	fromJson(const Json::Value & params);
	Json::Value	toJson() const;

signals:
	void	inputsChanged();

private:
	void					connectInput(MergeInput * input);
	int						nextUnusedFilterId() const;
	void					suggestDefaults();

	std::vector<MergeInput *>	_inputs;
};

#endif // RECIPEPARAMSMODEL_H
