#ifndef SCRIPTNODE_H
#define SCRIPTNODE_H

#include <json/json.h>
#include <string>
#include <vector>
#include <QObject>
#include "utils.h"
#include "enumutilities.h"
#include "scriptconstructorregistry.h"

class ScriptNodeModel;

DECLARE_ENUM(ScriptNodeType, Operator, OperatorVertical, Function, RowFunction, Column, Number, Boolean, String)

/// Provides the actual column type for a column name (needed for R code generation of Column nodes).
/// The view/integration layer implements this using ColumnsModel or DataSet.
class ScriptColumnTypeProvider
{
public:
	virtual ~ScriptColumnTypeProvider() = default;
	virtual int columnType(const std::string & columnName) const = 0;
};

class ScriptNode : public QObject
{
	Q_OBJECT

public:
	using Type = ScriptNodeType;

	explicit ScriptNode(ScriptNode * parent = nullptr);
	virtual ~ScriptNode() = default;

	virtual Type			type()		const = 0;
	virtual Json::Value		toJson()	const = 0;
	virtual std::string		toR(const ScriptColumnTypeProvider * typeProvider = nullptr) const = 0;
	virtual stringvec		dragKeys(ScriptConstructorMode mode) const = 0;
	virtual bool			isComplete() const = 0;

	virtual ScriptNode	*	leftChild()			const	{ return nullptr; }
	virtual ScriptNode	*	rightChild()		const	{ return nullptr; }
	virtual int				childCount()		const	{ return 0; }
	virtual ScriptNode	*	childAt(int)		const	{ return nullptr; }

	// --- slot API: every child index of a node is also a droppable slot (leaf nodes have none) ---

	/// Number of child slots; for operators slot 0 = left, slot 1 = right.
	virtual int				slotCount()					const	{ return 0; }
	/// Drop keys accepted by the given slot; the mode matters for operators like %|%.
	virtual stringvec		slotDropKeys(int, ScriptConstructorMode)	const	{ return {}; }
	/// Store node in the given slot (implementations must setParent() when node != nullptr).
	virtual void			setSlot(int, ScriptNode *)			{}
	/// Fresh node of the same type without children (row functions with one trailing empty slot).
	/// For a column node "same identity" includes its outward source stamp:
	/// a palette prototype for another dataset's column must spawn nodes that keep carrying it.
	virtual ScriptNode	*	cloneEmpty()				const	= 0;

	ScriptNode	*	parent() const { return _parent; }
	void			setParent(ScriptNode * newParent) { _parent = newParent; }

	std::string		toolTip() const { return _toolTip; }
	void			setToolTip(const std::string & tip) { _toolTip = tip; }

	static ScriptNode * fromJson(const Json::Value & json, ScriptNode * parent = nullptr, int depth = 0);
	static void			deleteTree(ScriptNode * node);

	std::string		nodeTypeString() const;
	static Type		typeFromString(const std::string & str);

protected:
	ScriptNode	* _parent = nullptr;
	std::string	_toolTip;
};

class ScriptNodeOperator : public ScriptNode
{
	Q_OBJECT

public:
	ScriptNodeOperator(const std::string & op, bool vertical, ScriptNode * parent = nullptr);

	Type			type() const override { return _vertical ? Type::OperatorVertical : Type::Operator; }
	Json::Value		toJson() const override;
	std::string		toR(const ScriptColumnTypeProvider * typeProvider = nullptr) const override;
	stringvec		dragKeys(ScriptConstructorMode mode) const override;
	bool			isComplete() const override;

	ScriptNode	*	leftChild()		const override { return _left; }
	ScriptNode	*	rightChild()	const override { return _right; }
	int				childCount()	const override { return 2; }
	ScriptNode	*	childAt(int i)	const override { return i == 0 ? _left : _right; }

	int				slotCount()				const override { return 2; }
	stringvec		slotDropKeys(int slot, ScriptConstructorMode mode)	const override { return slot == 0 ? dropKeysLeft(mode) : dropKeysRight(mode); }
	void			setSlot(int slot, ScriptNode * node) override { slot == 0 ? setLeft(node) : setRight(node); }
	ScriptNode	*	cloneEmpty()			const override { return new ScriptNodeOperator(_op, _vertical); }

	const std::string & op() const { return _op; }
	bool isVertical() const { return _vertical; }

	void setLeft(ScriptNode * node);
	void setRight(ScriptNode * node);

	stringvec dropKeysLeft(ScriptConstructorMode mode) const;
	stringvec dropKeysRight(ScriptConstructorMode mode) const;

private:
	std::string		_op;
	bool			_vertical;
	ScriptNode	*	_left	= nullptr,
				*	_right	= nullptr;
};

class ScriptNodeFunction : public ScriptNode
{
	Q_OBJECT

public:
	struct Argument
	{
		std::string		name;
		stringvec		dropKeys;
		bool			optional = false;
		ScriptNode	*	value = nullptr;
	};

	ScriptNodeFunction(const std::string & functionName, ScriptNode * parent = nullptr);
	ScriptNodeFunction(const std::string & functionName, const std::vector<Argument> & args, ScriptNode * parent = nullptr);

	Type			type() const override { return Type::Function; }
	Json::Value		toJson() const override;
	std::string		toR(const ScriptColumnTypeProvider * typeProvider = nullptr) const override;
	stringvec		dragKeys(ScriptConstructorMode mode) const override;
	bool			isComplete() const override;

	int				childCount()	const override { return static_cast<int>(_arguments.size()); }
	ScriptNode	*	childAt(int i)	const override { return _arguments.at(i).value; }

	int				slotCount()				const override { return static_cast<int>(_arguments.size()); }
	stringvec		slotDropKeys(int slot, ScriptConstructorMode)	const override { return slot >= 0 && slot < static_cast<int>(_arguments.size()) ? _arguments[slot].dropKeys : stringvec{}; }
	void			setSlot(int slot, ScriptNode * node) override { setArgumentValue(slot, node); }
	ScriptNode	*	cloneEmpty()			const override { return new ScriptNodeFunction(_functionName); }

	const std::string & functionName() const { return _functionName; }
	const std::vector<Argument> & arguments() const { return _arguments; }

	void setArgumentValue(int index, ScriptNode * node);

private:
	std::string				_functionName;
	std::vector<Argument>	_arguments;
};

class ScriptNodeRowFunction : public ScriptNode
{
	Q_OBJECT

public:
	ScriptNodeRowFunction(const std::string & functionName, ScriptNode * parent = nullptr);

	Type			type() const override { return Type::RowFunction; }
	Json::Value		toJson() const override;
	std::string		toR(const ScriptColumnTypeProvider * typeProvider = nullptr) const override;
	stringvec		dragKeys(ScriptConstructorMode mode) const override;
	bool			isComplete() const override;

	int				childCount()	const override { return static_cast<int>(_children.size()); }
	ScriptNode	*	childAt(int i)	const override { return _children.at(i); }

	int				slotCount()				const override { return static_cast<int>(_children.size()); }
	stringvec		slotDropKeys(int slot, ScriptConstructorMode mode)	const override;
	void			setSlot(int slot, ScriptNode * node) override { setChild(slot, node); }
	ScriptNode	*	cloneEmpty()			const override;

	const std::string & functionName() const { return _functionName; }
	const std::vector<ScriptNode*> & children() const { return _children; }

	///< The user-entered argument name for slot i ("" = positional). It lives with the SLOT:
	///< replacing the expression keeps the name. Only emitted to R when non-empty.
	std::string			childLabel(int slot)	const	{ return slot >= 0 && slot < static_cast<int>(_childLabels.size()) ? _childLabels[slot] : std::string(); }
	void				setChildLabel(int slot, const std::string & label);
	///< "" for an empty label; otherwise the R code that prefixes the argument expression:
	///< the bare name when it is a valid R identifier, backtick-quoted (and escaped) otherwise.
	static std::string	rNamedArgPrefix(const std::string & label);

	void setChild(int index, ScriptNode * node);
	void addChild(ScriptNode * node);
	void ensureTrailingEmptySlot();

private:
	std::string					_functionName;
	std::vector<ScriptNode*>	_children;
	std::vector<std::string>	_childLabels;	///< parallel to _children
};

class ScriptNodeColumn : public ScriptNode
{
	Q_OBJECT

public:
	ScriptNodeColumn(const std::string & columnName, int columnTypeUser = -1, int columnTypeDrop = -1, ScriptNode * parent = nullptr);

	Type			type() const override { return Type::Column; }
	Json::Value		toJson() const override;
	std::string		toR(const ScriptColumnTypeProvider * typeProvider = nullptr) const override;
	stringvec		dragKeys(ScriptConstructorMode mode) const override;
	bool			isComplete() const override { return true; }
	ScriptNode	*	cloneEmpty() const override
	{
		// the clone must keep the outward source stamp (and the user type that
		//carries the source column's type) - the palette spawns drag nodes through cloneEmpty.
		//The provenance stamps of the redesigned palette ride along the same way.
		ScriptNodeColumn * clone = new ScriptNodeColumn(_columnName, _columnTypeUser);
		clone->setDataSetName(_dataSetName);
		clone->setFilterName(_filterName);
		clone->setIsFilterRef(_isFilterRef);
		clone->setIsRowRef(_isRowRef);
		clone->setDataSetId(_dataSetId);
		clone->setFilterId(_filterId);
		return clone;
	}

	const std::string & columnName() const { return _columnName; }
	int columnTypeUser() const { return _columnTypeUser; }
	int columnTypeDrop() const { return _columnTypeDrop; }
	const std::string & dataSetName() const { return _dataSetName; }
	///< the source slice's filter NAME for an outward node ("" = the dataset's
	///  default filter - the v1 dataset-level reference). Serialized alongside dataSetName.
	const std::string & filterName() const { return _filterName; }

	///< true = the node references a FILTER as data (the filter's logical vector), not a
	///  column. The referenced filter's NAME then lives in _filterName ONLY - _columnName
	///  stays EMPTY, mirroring the emitted surface form "DataSet"."Filter"("logical") which
	///  has no column segment (and keeping a ref built from this node from naming the
	///  filter twice). _dataSetName keeps its meaning (the dataset TITLE); the ids below
	///  are the invariant handles the view displays. Serialized as filterRef/dataSetId/filterId.
	bool isFilterRef() const { return _isFilterRef; }
	void setIsFilterRef(bool filterRef) { _isFilterRef = filterRef; }

	///< true = the node is the "Row" pseudo-column: the referenced slice's 1-based row
	///  numbers as data (properly filtered and sorted - the numbers the frame's row names
	///  carry). _dataSetName/_filterName + the ids carry the slice's provenance, and the
	///  emission composes the "DataSet name.Filter name.Row" chain. Serialized as isRowRef.
	bool isRowRef() const { return _isRowRef; }
	void setIsRowRef(bool rowRef) { _isRowRef = rowRef; }
	///< invariant id of the source dataset for the display (-1 = unstamped, legacy node);
	///  toR resolves the CURRENT title through it, so a renamed dataset still emits rightly.
	int dataSetId() const { return _dataSetId; }
	void setDataSetId(int id) { _dataSetId = id; }
	///< invariant id of the referenced filter for the display (-1 = unstamped, legacy node).
	int filterId() const { return _filterId; }
	void setFilterId(int id) { _filterId = id; }

	void setColumnName(const std::string & name) { _columnName = name; }
	void setColumnTypeUser(int t);
	void setColumnTypeDrop(int t);
	void setDataSetName(const std::string & name) { _dataSetName = name; }
	void setFilterName(const std::string & name) { _filterName = name; }

	int effectiveColumnType(int actualColumnType) const;

private:
	std::string	_columnName;
	int			_columnTypeUser = -1,
				_columnTypeDrop = -1;
	std::string	_dataSetName,
				_filterName;
	bool		_isFilterRef	= false,
				_isRowRef		= false;
	int			_dataSetId		= -1,
				_filterId		= -1;
};

class ScriptNodeLiteral : public ScriptNode
{
	Q_OBJECT

public:
	ScriptNodeLiteral(Type literalType, ScriptNode * parent = nullptr);

	Type			type() const override { return _literalType; }
	Json::Value		toJson() const override;
	std::string		toR(const ScriptColumnTypeProvider * typeProvider = nullptr) const override;
	stringvec		dragKeys(ScriptConstructorMode mode) const override;
	bool			isComplete() const override { return true; }
	ScriptNode	*	cloneEmpty() const override { return new ScriptNodeLiteral(_literalType); }

	double			numberValue() const { return _numberValue; }
	bool			boolValue() const { return _boolValue; }
	const std::string & stringValue() const { return _stringValue; }

	void setNumberValue(double v) { _numberValue = v; }
	void setBoolValue(bool v) { _boolValue = v; }
	void setStringValue(const std::string & v) { _stringValue = v; }

private:
	Type		_literalType;
	double		_numberValue = 0;
	bool		_boolValue = false;
	std::string	_stringValue;
};

#endif // SCRIPTNODE_H
