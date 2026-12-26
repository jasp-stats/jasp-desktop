//
// Copyright (C) 2013-2025 University of Amsterdam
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

#ifndef COMPONENTSLIST_H
#define COMPONENTSLIST_H

#include "jasplistcontrol.h"
#include "boundcontrols/boundcontrolbase.h"
#include "models/listmodeltermsassigned.h"

class ComponentsListBase : public JASPListControl, public BoundControlBase
{
	Q_OBJECT
	QML_ELEMENT

	Q_PROPERTY( bool			addItemManually			READ addItemManually		WRITE setAddItemManually		NOTIFY addItemManuallyChanged		)
	Q_PROPERTY( bool			addItemsAfterSource		READ addItemsAfterSource	WRITE setAddItemsAfterSource	NOTIFY addItemsAfterSourceChanged	)
	Q_PROPERTY( int				minimumItems			READ minimumItems			WRITE setMinimumItems			NOTIFY minimumItemsChanged			)
	Q_PROPERTY( int				maximumItems			READ maximumItems			WRITE setMaximumItems			NOTIFY maximumItemsChanged			)
	Q_PROPERTY( QString			newItemValue			READ newItemValue			WRITE setNewItemValue			NOTIFY newItemValueChanged			)
	Q_PROPERTY( QString			newItemLabel			READ newItemLabel			WRITE setNewItemLabel			NOTIFY newItemLabelChanged			)
	Q_PROPERTY( QList<QVariant>	defaultValues			READ defaultValues			WRITE setDefaultValues			NOTIFY defaultValuesChanged			)
	Q_PROPERTY( bool			duplicateWhenAdding		READ duplicateWhenAdding	WRITE setDuplicateWhenAdding	NOTIFY duplicateWhenAddingChanged	)
	Q_PROPERTY( QList<QVariant>	controlNameXOffsetMap	READ controlNameXOffsetMap									NOTIFY controlNameXOffsetMapChanged	)
	Q_PROPERTY( QList<QVariant>	headerLabels			READ headerLabels			WRITE setHeaderLabels			NOTIFY headerLabelsChanged			)

public:
	ComponentsListBase(QQuickItem* item = nullptr);

	bool			isJsonValid(const Json::Value& optionValue)	const	override;
	Json::Value		createJson()								const	override;
	void			bindTo(const Json::Value& value)					override;
	ListModel*		model()										const	override { return _termsModel; }
	void			setUp()												override;
	void			setUpModel()										override;

	QString			newItemValue()						const			{ return _newItemValue;			}
	QString			newItemLabel()						const			{ return _newItemLabel;			}
	bool			addItemManually()					const			{ return _addItemManually;		}
	bool			addItemsAfterSource()				const			{ return _addItemsAfterSource;	}
	bool			keepsAddedItems()					const			{ return _addItemsAfterSource && hasSource(); }	///< The rows of the source, then those the user added
	bool			isAddedItemKey(const QString& key)	const;			///< Whether addItem makes such a key (newItemValue, whatever its number)
	Q_INVOKABLE bool	formBindsOptions()				const;			///< The form gives its controls the values of its options: the rows get theirs one by one
	int				minimumItems()						const			{ return _minimumItems;			}
	int				maximumItems()						const			{ return _maximumItems;			}
	QList<QVariant>	defaultValues()						const			{ return _defaultValues;		}
	bool			duplicateWhenAdding()				const			{ return _duplicateWhenAdding;	}
	void			bindOffsets();
	QList<QVariant>	controlNameXOffsetMap()				const;
	QList<QVariant>	headerLabels()						const			{ return _headerLabels;			}

	Json::Value		getJsonFromComponentValues(const Terms& terms, const Terms::RelatedValuesPerTerm& termsWithComponentValues, bool storageShape = false) const;
	int				currentIndex()						const;
	void			setCurrentIndex(int index);

signals:
	void			addItem();
	void			removeItem(int index);
	void			keyValueChanged(int index, QString displayValue);
	void			newItemValueChanged();
	void			newItemLabelChanged();
	void			addItemManuallyChanged();
	void			addItemsAfterSourceChanged();
	void			minimumItemsChanged();
	void			maximumItemsChanged();
	void			defaultValuesChanged();
	void			duplicateWhenAddingChanged();
	void			controlNameXOffsetMapChanged();
	void			headerLabelsChanged();

public slots:
	GENERIC_SET_FUNCTION(NewItemValue,			_newItemValue,			newItemValueChanged,			QString			)
	GENERIC_SET_FUNCTION(NewItemLabel,			_newItemLabel,			newItemLabelChanged,			QString			)
	GENERIC_SET_FUNCTION(AddItemManually,		_addItemManually,		addItemManuallyChanged,			bool			)
	GENERIC_SET_FUNCTION(AddItemsAfterSource,	_addItemsAfterSource,	addItemsAfterSourceChanged,		bool			)
	GENERIC_SET_FUNCTION(MinimumItems,			_minimumItems,			minimumItemsChanged,			int				)
	GENERIC_SET_FUNCTION(MaximumItems,			_maximumItems,			maximumItemsChanged,			int				)
	GENERIC_SET_FUNCTION(DefaultValues,			_defaultValues,			defaultValuesChanged,			QList<QVariant>	)
	GENERIC_SET_FUNCTION(HeaderLabels,			_headerLabels,			headerLabelsChanged,			QList<QVariant>	)
	GENERIC_SET_FUNCTION(DuplicateWhenAdding,	_duplicateWhenAdding,	duplicateWhenAddingChanged,		bool			)

protected slots:
	void			termsChangedHandler()								override;
	void			addItemHandler();
	void			removeItemHandler(int index);
	void			keyValueChangedHandler(int index, QString displayValue);
	void			resetDefaultValue();
	void			storeCurrentIndex();
	void			resetCurrentIndex();

protected:
	QString				_makeUnique(const QString& val, int index = -1)	const;
	QString				_makeUnique(const QString& val, const QList<QString>& values, int index = -1)	const;
	QString				_changeLastNumber(const QString& val) const;

	// the ComponentsList mirror value is written from the live terms + row-control
	//values (termsChangedHandler), not from createJson's source-defaults builder - the engine
	//generation reuses the very same builder (getJsonFromComponentValues), optionKey discipline
	//included. Its per-row provenance sidecar is positional over the rows (= the terms): the row
	//key term's Term::filterId(), host filter as fallback, null = unqualified (see
	//BoundControlTerms::createFilterIds for the schema). The row-embedding
	//collision the preview note feared: the file format nests the term object UNDER the row key
	//(`{optionKey: {name, filterId?, types}}`, children stay siblings), so no unknown row member
	//is ever introduced and the engine sidecar stays positional as always.
	Json::Value			createEngineValue()												const	override;
	Json::Value			createStorageValue()												const	override;	///< (see getJsonFromComponentValues)
	Json::Value			createFilterIds()													const	override;

private:
	ListModelTermsAssigned*		_termsModel				= nullptr;
	QString						_newItemValue			= "#",
								_newItemLabel			= "#";
	bool						_addItemManually		= false,
								_addItemsAfterSource	= false,
								_duplicateWhenAdding	= false;
	int							_minimumItems			= 0,
								_maximumItems			= -1,
								_storedCurrentIndex = -1,
								_resetCount				= 0;
	QList<QVariant>				_defaultValues,
								_headerLabels;
};

#endif // COMPONENTSLIST_H
