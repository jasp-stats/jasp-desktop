#ifndef PREFERENCESMODELBASE_H
#define PREFERENCESMODELBASE_H

#include <QObject>

class PreferencesModelBase : public QObject
{
	Q_OBJECT

	Q_PROPERTY(bool		animationsOn		READ animationsOn											NOTIFY animationsOnChanged		)
	Q_PROPERTY(bool		showRSyntax			READ showRSyntax			WRITE setShowRSyntax			NOTIFY showRSyntaxChanged		)
	Q_PROPERTY(bool		developerMode		READ developerMode			WRITE setDeveloperMode			NOTIFY developerModeChanged		)
	Q_PROPERTY(int		thresholdScale		READ thresholdScale			WRITE setThresholdScale			NOTIFY thresholdScaleChanged	)
	Q_PROPERTY(bool		reportingMode		READ reportingMode			WRITE setReportingMode			NOTIFY reportingModeChanged		)

public:
	explicit PreferencesModelBase(QObject *parent = nullptr);
	~PreferencesModelBase();

	virtual double	uiScale()						{ return 1;		}
	virtual int		maxFlickVelocity()		const	{ return 808;	}
	virtual bool	showRSyntax()			const	{ return false; }
	virtual bool	showAllROptions()		const	{ return false; }
	virtual int		maxScaleLevels()		const	{ return 100;	}
	virtual float	ribbonBarHeightScale()	const	{ return 1.0;	}
	virtual bool	animationsOn()			const	{ return false; }
	virtual bool	developerMode()			const	{ return false;	}
	virtual QString	developerModeName()		const	{ return "";	}
	virtual int		thresholdScale()		const	{ return _thresholdScale;	} ///< Desktop's default is Settings' ThresholdScale (10); the syntax bridge follows the threshold of its data import
	virtual bool	reportingMode()			const	{ return _reportingMode;	}

	static PreferencesModelBase* preferences();

	///< The preferences singleton when it already exists, nullptr otherwise. Unlike
	///  preferences() this never constructs one: connects from objects that can exist before
	///  the app's PreferencesModel (or in tests) stay optional instead of materialising the
	///  plain base (which would pin uiScale() at 1 for the rest of the process).
	static PreferencesModelBase* existingPreferences()				{ return _singleton; }

public slots:
	void			currentThemeNameHandler();
	virtual void	setCurrentThemeName(QString currentThemeName)	{}
	virtual void	setShowRSyntax(bool showRSyntax)				{}
	virtual void	setShowAllROptions(bool showAllROptions)		{}
	virtual bool	ALTNavModeActive()						const	{ return false; }
	virtual void	setDeveloperMode(bool developerMode)			{};
	virtual void	setThresholdScale(int thresholdScale);
	virtual void	setReportingMode(bool reportingMode);

signals:
	void ribbonBarHeightScaleChanged(float height);
	void uiScaleChanged();
	void maxFlickVelocityChanged();
	void currentJaspThemeChanged();
	void currentThemeReady();
	void interfaceFontChanged();
	void showRSyntaxChanged();
	void showAllROptionsChanged();
	void ALTNavModeActiveChanged(	bool	ALTNavModeActive);
	void animationsOnChanged();
	void languageCodeChanged();
	void developerModeChanged(		bool	developerMode);
	void thresholdScaleChanged(		int		thresholdScale);
	void reportingModeChanged(		bool	reportingMode);



protected:
	static PreferencesModelBase* _singleton;

private:
	//Only used when no derived class (Desktop's PreferencesModel) overrides these, i.e. in the syntax bridge and the QML tests.
	int		_thresholdScale	= 10;
	bool	_reportingMode	= false;

};

#endif // PREFERENCESMODELBASE_H
