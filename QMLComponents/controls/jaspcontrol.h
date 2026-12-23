#ifndef JASPCONTROL_H
#define JASPCONTROL_H

#include <QQuickItem>
#include <QPropertyAnimation>
#include <QSet>
#include "qutils.h"
#include "columntype.h"
#include "models/term.h"	// TermRowKey for parentRowKey()

class AnalysisForm;
class JASPListControl;
class BoundControl;
class VariableInfo;
class Filter;

///
/// Basic class for all our qml controls
/// Contains all the properties that *must* be there for the QML components defined under Desktop/components/Controls and their bases in Desktop/widgets to function
/// Also defined here are qml-enums for use in qml and of course a whole lot of functionality.
class JASPControl : public QQuickItem
{
	Q_OBJECT
	QML_ELEMENT

	Q_PROPERTY( ControlType							controlType				READ controlType			WRITE setControlType			NOTIFY controlTypeChanged			)
	Q_PROPERTY( QString								name					READ name					WRITE setName					NOTIFY nameChanged					)
	Q_PROPERTY( QString								title					READ title					WRITE setTitle					NOTIFY titleChanged					) //Basically whatever a human sees on their screen when they look at this specific item.
	Q_PROPERTY( QString								info					READ info					WRITE setInfo					NOTIFY infoChanged					)
	Q_PROPERTY( QString								infoLabel				READ infoLabel				WRITE setInfoLabel				NOTIFY infoLabelChanged				)
	Q_PROPERTY( QString								toolTip					READ toolTip				WRITE setToolTip				NOTIFY toolTipChanged				)
	Q_PROPERTY( bool								isBound					READ isBound				WRITE setIsBound				NOTIFY isBoundChanged				)
	Q_PROPERTY( bool								indent					READ indent					WRITE setIndent					NOTIFY indentChanged				)
	Q_PROPERTY( bool								isDependency			READ isDependency			WRITE setIsDependency			NOTIFY isDependencyChanged			)
	Q_PROPERTY( bool								debug					READ debug					WRITE setDebug					NOTIFY debugChanged					)
	Q_PROPERTY( bool								parentDebug				READ parentDebug											NOTIFY parentDebugChanged			)
	Q_PROPERTY( bool								focusOnTab				READ focusOnTab				WRITE setFocusOnTab				NOTIFY focusOnTabChanged			)
	Q_PROPERTY( bool								hasError				READ hasError				WRITE setHasError				NOTIFY hasErrorChanged				)
	Q_PROPERTY( bool								hasWarning				READ hasWarning				WRITE setHasWarning				NOTIFY hasWarningChanged			)
	Q_PROPERTY( bool								initialized				READ initialized											NOTIFY initializedChanged			)
	Q_PROPERTY( bool								initializedWithValue	READ initializedWithValue									NOTIFY initializedChanged			)
	Q_PROPERTY( bool								shouldStealHover		READ shouldStealHover		WRITE setShouldStealHover		NOTIFY shouldStealHoverChanged		)
	Q_PROPERTY( QQuickItem						*	childControlsArea		READ childControlsArea		WRITE setChildControlsArea											)
	Q_PROPERTY( JASPListControl					*	parentListView			READ parentListView											NOTIFY parentListViewChanged		)
	Q_PROPERTY( QQuickItem						*	innerControl			READ innerControl			WRITE setInnerControl			NOTIFY innerControlChanged			)
	Q_PROPERTY( QQuickItem						*	background				READ background				WRITE setBackground				NOTIFY backgroundChanged			)
	Q_PROPERTY( QQuickItem						*	focusIndicator			READ focusIndicator			WRITE setFocusIndicator			NOTIFY focusIndicatorChanged		)
	Q_PROPERTY( QStringList							dependencyMustContain	READ dependencyMustContain	WRITE setDependencyMustContain	NOTIFY dependencyMustContainChanged	)
	Q_PROPERTY( int									preferredHeight			READ preferredHeight		WRITE setPreferredHeight		NOTIFY preferredHeightChanged		)
	Q_PROPERTY( int									preferredWidth			READ preferredWidth			WRITE setPreferredWidth			NOTIFY preferredWidthChanged		)
	Q_PROPERTY( int									cursorShape				READ cursorShape			WRITE setCursorShape												)
	Q_PROPERTY( bool								hovered					READ hovered												NOTIFY hoveredChanged				)
	Q_PROPERTY( int									alignment				READ alignment				WRITE setAlignment													)
	Q_PROPERTY( Qt::FocusReason						focusReason				READ getFocusReason																				)
	Q_PROPERTY( QVariant							depends					READ explicitDepends		WRITE setExplicitDepends		NOTIFY explicitDependsChanged		)
	Q_PROPERTY( QQuickItem						*	mouseAreaZone			READ mouseAreaZone			WRITE setMouseAreaZone			NOTIFY mouseAreaZoneChanged			)
	Q_PROPERTY( bool								hasUserInteractiveValue	READ hasUserInteractiveValue WRITE setHasUserInteractiveValue NOTIFY hasUserInteractiveValueChanged ) ///< false: the form computes the value itself, so while options are bound such a change is kept, not set back to the loaded value

protected:
	typedef std::set<JASPControl*>			Set;
	typedef std::set<const JASPControl*>	SetConst;
	typedef std::vector<JASPControl*>		JASPControls;
	
public:
	struct ParentKey
	{
		std::string name, key;
		std::vector<std::string> value;
		ParentKey(const std::string & _name, const std::string & _key, const std::vector<std::string>& _value)
			: name(_name), key(_key), value(_value) {}
	};

	// Any addition here should also be added manually to ControlTypeToFriendlyString... I couldnt get this to work with DECLARE_ENUM...
	enum class ControlType {
		  DefaultControl
		, Expander
		, CheckBox
		, Switch
		, TextField
		, RadioButton
		, RadioButtonGroup
		, VariablesListView
		, ComboBox
		, FactorLevelList
		, InputListView
		, TableView
		, Slider
		, TextArea
		, Button
		, FactorsForm
		, ComponentsList
		, GroupBox
		, TabView
		, VariablesForm
		, ColorPicker
	};

	// Be careful not to reuse a name in a enum type: in QML, they are mixed up with a 'JASP' prefix: JASP.DropNone or JASP.None
	enum class Inclusive		{ None				= 0,															MinMax, MinOnly, MaxOnly };
	enum class DropMode			{ DropNone			= static_cast<int>(Inclusive::MaxOnly)					+ 1,	DropInsert, DropReplace };
	enum class ListViewType		{ AssignedVariables = static_cast<int>(DropMode::DropReplace)				+ 1,	Interaction, AvailableVariables, RepeatedMeasures, Layers };
	enum class CombinationType	{ NoCombination		= static_cast<int>(ListViewType::Layers)				+ 1,	CombinationCross, CombinationInteraction, Combination2Way, Combination3Way, Combination4Way, Combination5Way };
	enum class TextType			{ TextTypeDefault	= static_cast<int>(CombinationType::Combination5Way)	+ 1,	TextTypeModel, TextTypeRcode, TextTypeJAGSmodel, TextTypeSource, TextTypeLavaan, TextTypeMetaSem, TextTypeCSem };
	enum class ModelType		{ Simple			= static_cast<int>(TextType::TextTypeCSem)				+ 1,	GridInput, CustomContrasts, MultinomialChi2Model, JAGSDataInputModel, FilteredDataEntryModel };
	enum class ItemType			{ String			= static_cast<int>(ModelType::FilteredDataEntryModel)	+ 1,	Integer, Double	};

	Q_ENUM(ControlType)
	Q_ENUM(Inclusive)
	Q_ENUM(DropMode)
	Q_ENUM(ListViewType)
	Q_ENUM(CombinationType)
	Q_ENUM(TextType)
	Q_ENUM(ModelType)
	Q_ENUM(ItemType)

	JASPControl(QQuickItem *parent = nullptr);
	~JASPControl(); //Disconnecting signals right before destroying the object avoids some crashes with qt >= 6.3 on macos m1

	ControlType			controlType()				const	{ return _controlType;				}
	const QString	&	name()						const	{ return _name;						}
	QString				title()						const	{ return _title;					}
	QString				info()						const	{ return _info;						}
	QString				infoLabel()					const	{ return _infoLabel;				}
	QString				fullLabel()					const	{ return (infoLabel().isEmpty() ? title() : infoLabel()).trimmed(); }
	virtual bool		infoAddControlType()		const	{ return  false;					}
	virtual bool		infoLabelItalic()			const	{ return  false;					}

	QString				toolTip()					const	{ return _toolTip;					}
	virtual QString		generateMDHelp(int depth = 0) const;
	virtual QString		generateDoxygenHelp()		const;
	virtual bool		hasInfoSomewhere()					const;
	bool				isBound()					const	{ return _isBound && form();		} //If there is no form it cannot be bound now can it?
	bool				nameIsOptionValue()			const	{ return _nameIsOptionValue;		}
	bool				indent()					const	{ return _indent;					}
	bool				isDependency()				const	{ return _isDependency;				}
	bool				initialized()				const	{ return _initialized;				}
	bool				initializedWithValue()		const	{ return _initializedWithValue;		}
	bool				shouldStealHover()			const	{ return _shouldStealHover;			}
	bool				debug()						const	{ return _debug;					}
	bool				parentDebug()				const	{ return _parentDebug;				}
	bool				hasError()					const;
	bool				hasWarning()				const;
	bool				childHasError()				const;
	bool				childHasWarning()			const;
	bool				focusOnTab()				const	{ return activeFocusOnTab();		}
	bool				hasUserInteractiveValue()	const	{ return _hasUserInteractiveValue;	}

	AnalysisForm	*	form()						const	{ return _form;						}
	QQuickItem		*	childControlsArea()			const	{ return _childControlsArea;		}
	JASPListControl	*	parentListView()			const	{ return _parentListView;			}
	QString				parentListViewKey()			const	{ return _parentListViewKey;		}
	///< The FULL identity of the row this control was created under: rowValue +
	///  the row's filter id (the TermRowKey the model keys its RowControls by - twin rows share a
	///  name, never a key). For tableview-style rows (context carries only rowIndex) this is the
	///  index string with filterId -1, i.e. unchanged legacy behavior.
	TermRowKey			parentRowKey()				const	{ return TermRowKey(_parentListViewKey, _parentListViewFilterId); }
	QQuickItem		*	innerControl()				const	{ return _innerControl;				}
	QQuickItem		*	background()				const	{ return _background;				}
	QQuickItem		*	focusIndicator()			const	{ return _focusIndicator;			}
	QStringList			dependencyMustContain()		const	{ return _dependencyMustContain;	}
	int					preferredHeight()			const	{ return _preferredHeight;			}
	int					preferredWidth()			const	{ return _preferredWidth;			}
	int					cursorShape()				const	{ return _cursorShape;				}
	bool				hovered()					const;
	int					alignment()					const	{ return _alignment;					}
	Qt::FocusReason		getFocusReason()			const	{ return _focusReason;					}
	bool				dependsOnDynamicComponents() const	{ return _dependsOnDynamicComponents;	}
	const QVariant&		explicitDepends()			const	{ return _explicitDepends;				}
	QQuickItem		*	mouseAreaZone()				const	{ return _mouseAreaZone;				}

	QString				humanFriendlyLabel()		const;

	QVector<JASPControl::ParentKey>	getParentKeys();

	static QString					ControlTypeToFriendlyString(ControlType controlType);
	static QList<JASPControl*>		getChildJASPControls(const QQuickItem* item, bool collapseStructuralControls = false);

	virtual void					setUp()										{}
			void					setVisibleByDebug();	///< A control with debug (or parentDebug) is visible only if its form shows debug controls, see AnalysisForm::showDebugControls
	/// Dataset/filter selection lives on HOSTS (VariablesListBase, TextAreaBase, ...): a host with
	/// an active selection hands out its own VariableInfo (provider = the selected Filter) here.
	/// the old parent-chain resolution walk is DELETED - consumers resolve
	/// LOCALLY: their own selection (ownedSelectionVarInfo below), the analysis-wide
	/// form()->varInfo() (legitimate fallback: analysis filter, else shown filter), or a
	/// term's filterId through Workspace::filterById.
	virtual VariableInfo			* ownedSelectionVarInfo()						{ return nullptr; }
	///< Hosts only: the filter currently picked through this host's own selection
	/// (HostFilterSelection::selectedFilter), nullptr for non-hosts or while nothing is selected.
	/// Registry consumers - above all (AnalysisBase as VariableInfoProvider over the
	/// registered selected filters) - enumerate the form's selection hosts and read their filter
	/// THROUGH THIS. They must never cache a ColumnEncoder*: a Filter's encode handle lazy-attaches
	/// to the filter's final rowid and is dropped when the filter dies, so only the
	/// filterId/Filter* re-resolved at use time is safe to hold.
	virtual Filter					* selectedSelectionFilter() const				{ return nullptr; }
	///< Hosts only: the NAME of the option carrying the selection whose VariableInfo is handed out
	/// by ownedSelectionVarInfo() (VariablesListBase::dataSetSelectionOption, TextArea's of the
	/// same name). The control that reads/writes that option - the FilterSelect dropdown - is registered
	/// in the form under exactly this name, so getControl(ownedSelectionOptionName()) finds it.
	/// Note this is a name, not a control; JASPControl::selectionDependency() gives the control.
	virtual QString					ownedSelectionOptionName() const				{ return QString(); }
	///< The EXPLICIT selection host this control's variables resolve through (
	/// the successor of the walk's explicit-host out-param), or nullptr when the analysis-wide
	/// VariableInfo serves it (no per-component selection - legacy terms stay -1). Base: nullptr
	/// (non-lists have no local host); JASPListControl follows its relation chain.
	virtual JASPControl				* resolvedSelectionHost()						{ return nullptr; }
	///< The VariableInfo serving this control:
	///  the resolved host's own selection, else form()->varInfo() (the analysis-level namespace).
	VariableInfo					* resolvedVarInfo();
	///< The control that must be bound BEFORE this one for that selection to be in effect: the
	/// FilterSelect carrying the host's option (binding it is what writes the host's selected
	/// filter id and so restamps the provider this control resolves to). nullptr when there is no
	/// selection host, or the host names no registered control - which leaves no ordering
	/// constraint, exactly as before the edge existed. AnalysisForm::sortControls records this edge.
	JASPControl						* selectionDependency();
	///< Introspection (QML/tests): the filter id resolvedVarInfo() serves right now, or -1
	///  when the resolved namespace is not backed by a filter. Lets a test prove which host a
	///  control's variable namespace actually came from (relation edge vs analysis-level).
	Q_INVOKABLE int					  resolvedSelectionFilterIdForTest();
	///< Introspection (QML/tests): whether this control carries a bindTo dependency on the control
	///  named by `controlName` - explicit (`depends:`), through a source, or derived from the
	///  dataset selection it resolves through (see AnalysisForm::sortControls).
	Q_INVOKABLE bool				  dependsOnForTest(const QString & controlName) const;
	void							setInitialized(const Json::Value& value = Json::nullValue);
	void							setUnitialized();
	virtual void					cleanUp();
	virtual BoundControl		*	boundControl();
	virtual const BoundControl	*	boundControl() const;
	virtual bool					encodeValue()						const	{ return false; }

	const Set					&	depends()							const	{ return _depends; }
	bool							addDependency(		JASPControl* item);
	void							removeDependency(	JASPControl* item);
	virtual JASPControl			*	getChildControl(	const QString & key, const QString & name)	{ return nullptr; }
	void							runRScript(			const QString & script, bool useDataSetEnv = true);
	void							runFilter(			const QString & name);
	virtual void					rScriptDoneHandler(	const QString & result);
	virtual void					filterDoneHandler(	int dataSetID, const QString & name, const QString & error);

	virtual QString					friendlyName() const;
	void							addExplicitDependency();
	bool							hasLabelOrInfo() const;


	Q_INVOKABLE	QJSValue			boundJson() const;

public slots:
	void	setControlType(			ControlType			controlType)		{ _controlType = controlType; }
	void	setChildControlsArea(	QQuickItem		*	childControlsArea);
	void	setFocusOnTab(			bool focus);
	void	setHasError(			bool hasError);
	void	setHasWarning(			bool hasWarning);
	void	setDebug(				bool debug);
	void	setParentDebug(			bool parentDebug);
	void	setFocusIndicator(		QQuickItem* focusIndicator);
	void	setInnerControl(		QQuickItem* innerControl);
	void	setPreferredHeight(		int preferredHeight, bool isBinding = false);
	void	setPreferredWidth(		int preferredWidth, bool isBinding = false);
	void	setAlignment(			int alignment)		{ _alignment = alignment; }

	void	addControlError(			QString message);
	void	addControlErrorTemporary(	QString message);
	void	addControlErrorPermanent(	QString message);
	void	addControlWarning(			QString message);
	void	addControlWarningTemporary(	QString message);
	void	clearControlError();

	void	reconnectWithYourChildren();
	void	parentListViewKeyChanged(const QString& oldName, const QString& newName);
	void	setName(const QString& name);

	GENERIC_SET_FUNCTION(ToolTip				, _toolTip				, toolTipChanged				, QString		)
	GENERIC_SET_FUNCTION(Title					, _title				, titleChanged					, QString		)
	GENERIC_SET_FUNCTION(IsBound				, _isBound				, isBoundChanged				, bool			)
	GENERIC_SET_FUNCTION(Indent					, _indent				, indentChanged					, bool			)
	GENERIC_SET_FUNCTION(IsDependency			, _isDependency			, isDependencyChanged			, bool			)
	GENERIC_SET_FUNCTION(ShouldStealHover		, _shouldStealHover		, shouldStealHoverChanged		, bool			)
	GENERIC_SET_FUNCTION(Background				, _background			, backgroundChanged				, QQuickItem*	)
	GENERIC_SET_FUNCTION(HasUserInteractiveValue, _hasUserInteractiveValue, hasUserInteractiveValueChanged, bool		)
	GENERIC_SET_FUNCTION(MouseAreaZone			, _mouseAreaZone		, mouseAreaZoneChanged			, QQuickItem*	)
	GENERIC_SET_FUNCTION(DependencyMustContain	, _dependencyMustContain, dependencyMustContainChanged	, QStringList	)
	GENERIC_SET_FUNCTION(ExplicitDepends		, _explicitDepends		, explicitDependsChanged		, QVariant		)
	GENERIC_SET_FUNCTION(Info					, _info					, infoChanged					, QString		)
	GENERIC_SET_FUNCTION(InfoLabel				, _infoLabel			, infoLabelChanged				, QString		)

private slots:
	void	_hightlightBorder();
	void	_setBackgroundColor();
	void	_hoveredChangedSlot() { emit hoveredChanged(); }
	void	_resetBindingValue();
	void	_setFocus();
	void	_notifyFormOfActiveFocus();
	void	_checkControlName();

signals:
	void	nameChanged();
	void	isBoundChanged();
	void	indentChanged();
	void	isDependencyChanged();
	void	initializedChanged();
	void	shouldStealHoverChanged();
	void	debugChanged();
	void	parentDebugChanged();
	void	hasErrorChanged();
	void	hasWarningChanged();
	void	focusOnTabChanged();
	void	parentListViewChanged();
	void	innerControlChanged();
	void	backgroundChanged();
	void	focusIndicatorChanged();
	void	infoChanged();
	void	infoLabelChanged();
	void	toolTipChanged();
	void	titleChanged();
	void	helpMDChanged();
	void	dependencyMustContainChanged();
	void	preferredHeightChanged();
	void	preferredWidthChanged();
	void	hoveredChanged();
	void	controlTypeChanged();			// Not used, defined only to suppress warning in QML
	void	boundValueChanged(JASPControl* control);
	void	usedVariablesChanged();
	void	explicitDependsChanged();
	void	mouseAreaZoneChanged();
	void	hasUserInteractiveValueChanged();
	void	formIsKnown(AnalysisForm * form);

	void					requestColumnCreation(std::string columnName, columnType columnType);
	void					requestComputedColumnCreation(std::string columnName);
	void					requestComputedColumnDestruction(std::string columnName);

protected:
	void					componentComplete()									override;
	void					setCursorShape(int shape);
	void					setParentDebugToChildren(bool debug);
	bool					_isHiddenByDebug()									const;	///< debug (or parentDebug) is set and the form does not show debug controls, see AnalysisForm::showDebugControls
	void					focusInEvent(QFocusEvent* event)					override;
	bool					eventFilter(QObject *watched, QEvent *event)		override;
	bool					checkOptionName(const QString& name);
	void					_addExplicitDependency(const QVariant& depends);
	void					_insertDependency(JASPControl* item);
	bool					dependingControlsAreInitialized();
	bool					_readyForDependents()		const;
	void					_dropDeferredInitialization();
	virtual void			_setInitialized(const Json::Value &value);
	virtual QString			printLabelMD(int depth)												const;
	virtual JASPControls	getMDSubItems(const QQuickItem* parentItem = nullptr)	const;

protected:
	Set						_depends;		// The controls this one depends on. Raw pointers: kept in sync with _dependents, so that a destroyed control removes itself from here.
	Set						_dependents;	// The controls that have this one in their _depends.
	std::vector<QMetaObject::Connection>
							_deferredInitialization;	// setInitialized waiting for the controls this one depends on: dropped as soon as the control is initialized, so a stale value never rebinds it.
	ControlType				_controlType;
	AnalysisForm*			_form						= nullptr;
	QString					_name,
							_toolTip,
							_title,
							_parentListViewKey;
	int						_parentListViewFilterId	= -1;	///< filter id of the row this control was created under (rowFilterId context property; -1 for tableview-index rows and non-row controls)
	bool					_isBound					= true,
							_indent						= false,
							_initialized				= false,
							_initializedWithValue		= false,
							_debug						= false,
							_parentDebug				= false,
							_hasError					= false,
							_hasWarning					= false,
							_isDependency				= false,
							_useControlMouseArea		= true,
							_shouldStealHover			= false,
							_nameIsOptionValue			= false,
							_hasUserInteractiveValue	= true,
							_hasActiveFocus				= false;
	JASPListControl		*	_parentListView				= nullptr;
	QQuickItem			*	_childControlsArea			= nullptr,
						*	_innerControl				= nullptr,
						*	_background					= nullptr,
						*	_focusIndicator				= nullptr,
						*	_mouseAreaZone				= nullptr;


	QColor					_defaultBorderColor;
	float					_defaultBorderWidth			= 0;
	QPropertyAnimation		_borderAnimation;
	int						_preferredHeight			= 0,
							_preferredWidth				= 0;
	bool					_preferredHeightBinding		= true,
							_preferredWidthBinding		= true;
	QStringList				_dependencyMustContain;
	QQuickItem			*	_mouseAreaObj				= nullptr;
	int						_cursorShape				= Qt::PointingHandCursor;
	int						_alignment					= Qt::AlignTop | Qt::AlignLeft;
	Qt::FocusReason			_focusReason				= Qt::FocusReason::NoFocusReason;
	bool					_dependsOnDynamicComponents = false;
	QVariant				_explicitDepends;
	QString					_info,
							_infoLabel;

	static QMap<QQmlEngine*, QQmlComponent*>		_mouseAreaComponentMap;
	static QByteArray								_mouseAreaDef;
	static QQmlComponent*							getMouseAreaComponent(QQmlEngine* engine);
	static const QStringList						_optionReservedNames;
	
};

typedef std::vector<JASPControl*> JASPControls;

#endif // JASPCONTROL_H
