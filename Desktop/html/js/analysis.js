JASPWidgets.Analysis = Backbone.Model.extend({
	defaults: {
		id: -1,
		progress: null,
		results: {},
		title: 'Analysis Title',
		dataSpec: '',
		status: 'waiting',
		optionschanged: [],
		saveimage: [],
		editimage: [],
		hasReport: false
	}
});


JASPWidgets.Analyses = Backbone.Collection.extend({
	model: JASPWidgets.Analysis
});


JASPWidgets.DataDetails = function (dataKey, path) {
	this.path = path === undefined ? [] : path;
	this.isRoot = this.path.length === 0;
	this.dataKey = dataKey;
	this.level = this.path.length;

	this.GetFullKey = function () {
		if (this.fullKey === undefined) {
			if (this.path.length === 0)
				this.fullKey = this.dataKey;
			else {
				this.fullKey = this.path.join('-');
				if (this.dataKey !== '')
					this.fullKey = this.fullKey + '-' + this.dataKey;
			}
		}

		return this.fullKey;
	};

	this.GetFullKeyArray = function () {

		if (this.fullKeyArray === undefined) {
			this.fullKeyArray = [];

			for (var i = 0; i < this.path.length; i++) {
				this.fullKeyArray.push(this.path[i]);
			}

			if (this.dataKey !== '')
				this.fullKeyArray.push(this.dataKey);
		}

		return this.fullKeyArray;
	};

	this.GetExtended = function (dataKey) {

		var extendedDetails = new JASPWidgets.DataDetails(dataKey, this.path)

		var fullKey = this.GetFullKey();
		if (fullKey === '')
			fullKey = dataKey;
		else
			fullKey = fullKey + '-' + dataKey;

		extendedDetails.fullKey = fullKey;

		return extendedDetails;
	};
}

JASPWidgets.AnalysisView = JASPWidgets.View.extend({
	views: [],
	volatileViews: [],

	initialize: function () {

		this.viewNotes = { list: [] };

		this.toolbar = new JASPWidgets.Toolbar({ className: "jasp-toolbar  jasp-title-toolbar" })

		var progressbarModel = new JASPWidgets.Progressbar({analysis: this});
		this.progressbar = new JASPWidgets.ProgressbarView({ model: progressbarModel });


		this.userdata = this.model.get('userdata');
		if (this.userdata === undefined || this.userdata === null)
			this.userdata = {};

		var firstNoteDetails	= new JASPWidgets.DataDetails('firstNote');
		var firstNoteBox		= this.getNoteBox(firstNoteDetails);
		var lastNoteDetails		= new JASPWidgets.DataDetails('lastNote');
		var lastNoteBox			= this.getNoteBox(lastNoteDetails);

		this.toolbar.setParent(this);

		this.model.on("CustomOptions:changed",		function (options)			{											this.trigger("optionschanged",		this.model.get("id"), options)	},	this);
		this.model.on("SaveImage:clicked",			function (options)			{											this.trigger("saveimage",			this.model.get("id"), options)	},	this);
		this.model.on("EditImage:clicked",			function (image, options)	{											this.trigger("editimage",			this.model.get("id"), options)	},	this);
		this.model.on("InteractiveImage:clicked",	function (options)			{											this.trigger("interactiveImage",	this.model.get("id"), options)	},	this);
		this.model.on("ShowDependencies:clicked",	function (optName)			{											this.trigger("showDependencies",	this.model.get("id"), optName)	},	this);

		this.$el.on("changed:userData",	this, this.onUserDataChanged);

		var rSyntaxModel = new JASPWidgets.RSyntaxModel({analysis: this});
		this.rSyntaxView = new JASPWidgets.RSyntaxView({ model: rSyntaxModel})
	},

	onUserDataChanged: function (event, details, dataValues) {
		var self = event.data;
		if (self === null)
			return;

		if (dataValues !== undefined) {
			for (var i = 0; i < dataValues.length; i++) {
				var pair = dataValues[i];
				self.setData(details, pair.key, pair.value, self.userdata);
			}
		}

		self.trigger("analysis:userDataChanged");
	},

	_setTitle: function (title, format, dataSpec) {

		//The dataset/filter indication is shown as part of the heading but is not part of the title itself,
		//so the toolbar keeps them apart and only lets the user edit the title.
		dataSpec = (dataSpec === undefined || dataSpec === null) ? "" : dataSpec;

		var shownTitle = dataSpec === "" ? title : title + " (" + dataSpec + ")";

		this.viewNotes.firstNoteNoteBox.ghostText = shownTitle + ` - ${i18n("Introduction:")} ` + this.viewNotes.firstNoteNoteBox.ghostTextDefault;
		this.viewNotes.lastNoteNoteBox.ghostText  = shownTitle + ` - ${i18n("Conclusion:")} `   + this.viewNotes.lastNoteNoteBox.ghostTextDefault;

		//The space between the title and the indication comes from the stylesheet, not from the text itself
		this.toolbar.title			= title;
		this.toolbar.titleSuffix	= dataSpec === "" ? "" : "(" + dataSpec + ")";
		this.toolbar.titleTag		= format;
	},

	events: {
		'mouseenter': '_hoveringStart',
		'mouseleave': '_hoveringEnd',
	},

	// Locate the image by name rather than storing a JS reference
	// (this.imageBeingEdited). Object references go stale after re-renders
	// because views are destroyed and recreated from meta.
	undoImageResize: function(name) {
		var targetImage = this.findImagePrimitive(name);
		if (targetImage !== null)
			targetImage.restoreSize();
	},

	// Applies the engine's image edit response to the corresponding image view.
	// Fields updated:
	//   revision — cache-busting, forces browser to reload the image
	//   interactiveJsonData — plotly JSON for non-static plots
	//   data — base64-encoded image PNG (the visible plot)
	//   width/height — new dimensions from resize
	insertNewImage: function(imageEditResults) {
		var targetImage = null;
		if (imageEditResults && imageEditResults.name) {
			targetImage = this.findImagePrimitive(imageEditResults.name);
		}
		if (targetImage !== null) {
			jasp.jsLog("insertNewImage: '" + imageEditResults.name + "' w=" + imageEditResults.width + " h=" + imageEditResults.height + " hasData=" + (!!imageEditResults.data) + " hasInteractive=" + (!!imageEditResults.interactiveJsonData));
			var model = targetImage.model;
			if ("revision" in imageEditResults)
				targetImage.setRevision(imageEditResults["revision"]);
			if ("interactiveJsonData" in imageEditResults && imageEditResults["interactiveJsonData"] !== null)
				model.set("interactiveJsonData", imageEditResults["interactiveJsonData"]);
			if (imageEditResults.data)
				model.set("data", imageEditResults.data);
			if (imageEditResults.width)
				model.set("width", imageEditResults.width);
			if (imageEditResults.height)
				model.set("height", imageEditResults.height);
			targetImage.reRender();
		} else {
			jasp.jsLog("insertNewImage: SKIPPED — not found for '" + (imageEditResults ? imageEditResults.name : "null") + "'");
		}
	},

	detachNotes: function() {
		for (var i = 0; i < this.viewNotes.list.length; i++)
			this.viewNotes.list[i].widget.detach();
	},

	setData: function (dataDetails, key, value, rootDataNode) {
		if (rootDataNode === null)
			return;

		var dataObject = this.getData(dataDetails, rootDataNode);
		if (dataObject === null) {

			var keyPath = dataDetails.GetFullKeyArray();
			dataObject = rootDataNode;
			for (var i = 0; i < keyPath.length; i++) {
				if (i < dataDetails.level) {

					if (dataObject.children === undefined)
						dataObject.children = {};
					dataObject = dataObject.children;
				}

				var name = keyPath[i];

				var node = dataObject[name];
				if (node === undefined)
					dataObject[name] = {};

				dataObject = dataObject[name];
			}
		}

		dataObject[key] = value;
	},

	getData: function (dataDetails, rootDataNode) {

		var data = null;
		if (rootDataNode !== null) {

			var keyPath = dataDetails.GetFullKeyArray();
			for (var i = 0; i < keyPath.length; i++) {
				if (i < dataDetails.level) {
					rootDataNode = rootDataNode.children;
					if (rootDataNode === undefined)
						break;
				}

				if (i === keyPath.length - 1) {
					data = rootDataNode[keyPath[i]];
				}
				else {
					rootDataNode = rootDataNode[keyPath[i]];
					if (rootDataNode === undefined)
						break;
				}
			}
		}

		if (data === undefined)
			return null;

		return data;
	},

	getNoteBox: function (noteDetails) {

		var noteData = this.getData(noteDetails, this.userdata);

		if (noteData === null)
			noteData = new JASPWidgets.Note();

		noteData = new JASPWidgets.Note(noteData);

		var key = noteDetails.GetFullKey();

		var widget = this.viewNotes[key + 'NoteBox'];
		if (widget === undefined || widget === null) {
			widget = new JASPWidgets.NoteBox({ className: "jasp-display-primitive jasp-notes jasp-" + key + "-note", model: noteData });
			this.viewNotes[key + 'NoteBox'] = widget;
			this.viewNotes.list.push({ noteDetails: noteDetails, widget: widget, note: noteData });

			this.listenTo(widget, "NoteBox:textChanged", function () {
				this.trigger("analysis:userDataChanged");
			});
		}

		return widget;
	},

	getNextView: function (view, name) {

		var next;
		if (view.views) {
			next = _.find(view.views, function (cv) { return cv.model.get('name') === name; });
			if (next === null)
				next = undefined;
		}

		return next;
	},

	getAllUserData: function () {

		var getUserData = function (item) {

			var hasData = true;

			var userData = null;

			if (item.getLocalUserData)
				userData = item.getLocalUserData();

			if (userData === null) {
				userData = {};
				hasData = false;
			}

			if (item.views) {
				for (var i = 0; i < item.views.length; i++) {
					var child = item.views[i];
					var childData = getUserData(child);
					if (childData !== null) {
						var name = child.model.get('name');

						if (userData.children === undefined)
							userData.children = {};

						userData.children[name] = childData;
						hasData = true;
					}
				}
			}

			if (hasData)
				return userData;

			return null
		}

		var data = {
			id: this.model.get('id'),
			userdata: getUserData(this)
		};

		return data;
	},

	getLocalUserData: function () {

		var hasData = false;

		var userData = {};

		if (_.isArray(this.displayOrder) && this.displayOrder.length > 0) {
			userData.displayOrder = this.displayOrder.slice();
			hasData = true;
		}

		if (this.viewNotes.firstNoteNoteBox.visible) {

			var firstNoteData = {};

			if (this.viewNotes.firstNoteNoteBox.isTextboxEmpty())
				firstNoteData.text = '';
			else
				firstNoteData.text = this.viewNotes.firstNoteNoteBox.model.get('text');

			firstNoteData.format = 'html';
			firstNoteData.deltaAvailable = this.viewNotes.firstNoteNoteBox.model.get('deltaAvailable');
			firstNoteData.delta = this.viewNotes.firstNoteNoteBox.model.get('delta');

			firstNoteData.visible = this.viewNotes.firstNoteNoteBox.visible;

			userData.firstNote = firstNoteData;

			hasData = true;
		}

		if (this.viewNotes.lastNoteNoteBox.visible) {

			var lastNoteData = {};

			if (this.viewNotes.lastNoteNoteBox.isTextboxEmpty())
				lastNoteData.text = '';
			else
				lastNoteData.text = this.viewNotes.lastNoteNoteBox.model.get('text');
				// lastNoteData.text = Mrkdwn.fromHtmlText(this.viewNotes.lastNoteNoteBox.model.get('text'));

				lastNoteData.format = 'html';
			lastNoteData.visible = this.viewNotes.lastNoteNoteBox.visible;
			lastNoteData.deltaAvailable = this.viewNotes.lastNoteNoteBox.model.get('deltaAvailable');
			lastNoteData.delta = this.viewNotes.lastNoteNoteBox.model.get('delta');

			userData.lastNote = lastNoteData;

			hasData = true;
		}

		if (hasData)
			return userData;
		else
			return null;
	},

   hasCitation: function () {

	   var optCitation = this.model.get("citation");

	   if(optCitation !== null)
		   return true;

		if (item.views)
			for (var i = 0; i < item.views.length; i++)
			{
				var child = item.views[i];
				if(child.model.get('citation') !== null)
						return true;
			}

		return false;
   },

   citeMenuClicked: function () {
	   var exportParams = new JASPWidgets.Exporter.params();
	   exportParams.format = JASPWidgets.ExportProperties.format.html;
	   exportParams.process = JASPWidgets.ExportProperties.process.copy;
	   exportParams.htmlImageFormat = JASPWidgets.ExportProperties.htmlImageFormat.temporary;
	   exportParams.includeNotes = false;

	   var resultsModel = this.model.get("results");
	   var optCitation = resultsModel === undefined ? undefined : resultsModel.citation;

	   if(optCitation === null || optCitation === undefined)
		   optCitation = []

	   if (this.views)
		   for (var i = 0; i < this.views.length; i++)
				if(this.views[i].getCitations)
					optCitation = optCitation.concat(this.views[i].getCitations())

	   var htmlCite = '<p>' + optCitation.join("</p><p>") + '</p>';

	   var exportContent = new JASPWidgets.Exporter.data(optCitation.join("\n\n"), htmlCite);

	   pushTextToClipboard(exportContent, exportParams);
	   return true;
   },

	passUserDataToView: function (path, itemView) {

		if (itemView.views !== undefined) {
			for (var i = 0; i < itemView.views.length; i++) {
				var subView = itemView.views[i]
				var name = subView.model.get('name');
				if (name !== null)
					this.passUserDataToView(path.concat([name]), subView);
				else
					throw "there must be a name parameter."
			}
		}

		var dataDetails = new JASPWidgets.DataDetails("", path);
		if (itemView.setUserData)
			itemView.setUserData(dataDetails, this.getData(dataDetails, this.userdata));

		if (itemView.hasNotes === undefined || itemView.hasNotes() === false)
			return;

		var noteKeys = ['note'];
		//if (itemView.avaliableNoteKeys) //Commented out because it wasn't defined anywhere so it probably isn't functional...
		//	noteKeys = itemView.avaliableNoteKeys();

		for (var i = 0; i < noteKeys.length; i++) {
			var noteKey = noteKeys[i];
			var noteDetails = dataDetails.GetExtended(noteKey)
			var noteBox = this.getNoteBox(noteDetails)
			itemView.setNoteBox(noteDetails.GetFullKey(), noteKey, noteBox);
		}
	},

	_hoveringStart: function (e) {
		this.toolbar.setVisibility(true);
	},

	_hoveringEnd: function (e) {
		this.toolbar.setVisibility(false);
	},

	notesMenuClicked: function (noteType, visibility) {

		var scrollIntoView = true;
		for (var i = 0; i < this.viewNotes.list.length; i++) {
			var noteBoxData = this.viewNotes.list[i];

			if (noteBoxData.noteDetails.level === 0) {
				var noteBox = noteBoxData.widget;
				if (noteBox.visible !== visibility) {
					noteBox.setVisibilityAnimate(visibility, scrollIntoView);
					scrollIntoView = false;
				}
			}
		}

		return true;
	},

	noteOptions: function () {
		var firstOpt = { key: 'all', visible: this.viewNotes.firstNoteNoteBox.visible && this.viewNotes.lastNoteNoteBox.visible };

		return [firstOpt];
	},

	copyMenuClicked: function () {

		var exportParams = new JASPWidgets.Exporter.params();
		exportParams.format = JASPWidgets.ExportProperties.format.html;
		exportParams.process = JASPWidgets.ExportProperties.process.copy;
		exportParams.htmlImageFormat = JASPWidgets.ExportProperties.htmlImageFormat.temporary;
		exportParams.includeNotes = true;

		return this.exportBegin(exportParams);
	},

	exportMenuClicked: function () {

		var exportParams = new JASPWidgets.Exporter.params();
		exportParams.format = JASPWidgets.ExportProperties.format.html;
		exportParams.process = JASPWidgets.ExportProperties.process.save;
		exportParams.htmlImageFormat = JASPWidgets.ExportProperties.htmlImageFormat.embedded;
		exportParams.includeNotes = true;

		return this.exportBegin(exportParams);
	},

	exportBegin: function (exportParams, completedCallback) {
		if (exportParams == undefined)
			exportParams = new JASPWidgets.Exporter.params();
		else if (exportParams.error)
			return false;

		var callback = this.exportComplete;
		if (completedCallback !== undefined)
			callback = completedCallback;

		return JASPWidgets.Exporter.begin(this, exportParams, callback, true);
	},

	exportComplete: function (exportParams, exportContent) {

		if (!exportParams.error)
			pushHTMLToClipboard(exportContent, exportParams);
	},

	removeMenuClicked: function () {
		this.trigger("analysis:remove", this.model.get('id'));
	},

	duplicateMenuClicked: function () {
		this.trigger("analysis:duplicate", this.model.get('id'));
   },

	menuName: "Analysis",

	createResultsViewFromMeta: function (results, resultsMeta, $result) {

		//The user can reorder the top-level display items by dragging them around (this.$el.sortable in render()).
		//That order is persisted in the analysis' userdata as displayOrder: an array of meta names in visual order.
		//Names are unique here because they are the keys of the results object.
		let savedOrder = (this.userdata !== null && this.userdata !== undefined && _.isArray(this.userdata.displayOrder)) ? this.userdata.displayOrder : null;

		let orderedMeta = resultsMeta;

		if (savedOrder !== null && savedOrder.length > 0) {

			let nameToIndex = {};
			for (let o = 0; o < savedOrder.length; o++)
				nameToIndex[savedOrder[o]] = o;

			//Items known in the saved order keep it; new items (unknown names) are appended in meta order
			let knownNames = [];
			let unknownNames = [];
			for (let i = 0; i < resultsMeta.length; i++) {
				let meta = resultsMeta[i];
				if (_.has(results, meta.name) && _.has(nameToIndex, meta.name))
					knownNames.push(meta);
				else
					unknownNames.push(meta);
			}

			knownNames.sort(function (a, b) { return nameToIndex[a.name] - nameToIndex[b.name]; });

			orderedMeta = knownNames.concat(unknownNames);
		}

		for (let i = 0; i < orderedMeta.length; i++) {

			let meta = orderedMeta[i];
			let name = meta.name;

			if (!_.has(results, name))
				continue

			let data = results[name];
			let itemView = this.createChild(data, this.model.get("status"), meta);

			if (itemView === null)
				continue;

			this.passUserDataToView([name], itemView);

			this.views.push(itemView);
			this.volatileViews.push(itemView);

			itemView.render();
			$result.append(itemView.$el);
			itemView.$el.data("jasp-name", name);

			if (itemView.$el.find("> .jasp-drag-handle").length === 0)
				itemView.$el.prepend('<div class="jasp-drag-handle do-not-copy"></div>');

		}
	},

	setErrorOnPreviousResults: function (errorMessage, status, $lastResult, $result) {
		if (errorMessage == null) // parser.parse() in the engine was unable to parse the R error message
			errorMessage = "An unknown error occurred.";

		errorMessage = errorMessage.replace(/\n/g, '<br>');
		errorMessage = errorMessage.replace(/  /g, '&nbsp;&nbsp;');

		$lastResult.removeClass("unselected selected");

		var $previousResults = $lastResult.hasClass("error-state")
			? $lastResult.find(".jasp-analysis").not(".error-state").clone()
			: $lastResult.clone();

		//The copy is a transient visual duplicate: strip its ids so the (now
		//table-unique) header-/cell- ids and the analysis id itself cannot
		//collide with the live tree.
		$previousResults.find("[id]").addBack().removeAttr("id");

		$result.append($previousResults);

		$result.find(".status").removeClass("waiting running");
		$result.find(".error-message-box").remove();
		$result.addClass('error-state');

		$result.append('<div class="' + status + ' analysis-error-message error-message-box ui-state-error" role="alert" tabindex="0"><span class="ui-icon ui-icon-' + (status === "fatalError" ? 'alert' : 'info') + '" style="float: left; margin-right: .3em;"></span>' + errorMessage + '</div>');
	},

	setHeightErroredAnalysis: function ($result) {
		// the error box has an absolute position and unknown height, we need to manually verify the container height
		var $selectedAnalysis = $result.find(".jasp-analysis");
		var errorBoxHeight = $result.find(".analysis-error-message").outerHeight();
		if ($selectedAnalysis.height() < errorBoxHeight)
			$selectedAnalysis.height(errorBoxHeight);
	},

	updateProgressbarInResults: function() {
		this.progressbar.render();
		this.$el.find(".jasp-progressbar-container").replaceWith(this.progressbar.$el);
	},

	editTitleClicked: function () {
		var id = this.model.get("id");
		this.toolbar.startEdit(function(title) { jasp.analysisTitleChangedInResults(id, title); } );
	},

	createChild: function (result, status, metaEntry) {

		return JASPWidgets.objectConstructor.call(this, result, { meta: metaEntry, status: status, childOfCollection: false, embeddedLevel: 1, indent: false }, false);
	},

	overwriteUserData: function(userdata) {
		this.userdata = userdata;

		if (userdata && _.isArray(userdata.displayOrder))
			this.displayOrder = userdata.displayOrder.slice();

		var firstNote = this.viewNotes.firstNoteNoteBox
		var lastNote = this.viewNotes.lastNoteNoteBox
		var newList = []
		for (var i = 0; i < this.viewNotes.list.length; i++) {
			if (this.viewNotes.list.widget === firstNote || this.viewNotes.list.widget === lastNote)
				newList.push(this.viewNotes.list[i])
		}

		this.viewNotes = { list: newList, firstNoteNoteBox: firstNote, lastNoteNoteBox: lastNote };
	},

	render: function () {

		// Refresh userdata from the model while preserving in-flight local
		// changes (e.g., a plot's interactive/static toggle) that may not
		// have reached the C++ side yet via the async QWebChannel call.
		//
		// When the user toggles interactive/static, image.interactiveImageClicked:
		//   1. Sets model properties (interactive, userInteractive)
		//   2. Triggers "changed:userData" event -> onUserDataChanged -> setData
		//   3. setData calls jasp.setUserData() via QWebChannel (async)
		// If render() fires before the QWebChannel roundtrip completes, the
		// model's userdata still has the old toggle state. $.extend(true, ...)
		// overlays this.userdata.children (which has the correct in-flight local
		// state) onto the fresh model data, so the toggle survives the race.
		var fresh = this.model.get('userdata');
		if (fresh) {
			if (this.userdata && this.userdata.children && fresh.children) {
				// Overlay local changes onto the model's fresh data so
				// setData updates survive the round-trip race
				$.extend(true, fresh.children, this.userdata.children);
			}

			if (this.userdata && _.isArray(this.userdata.displayOrder) && !_.isArray(fresh.displayOrder))
				fresh.displayOrder = this.userdata.displayOrder.slice();
			this.userdata = fresh;
		}

		//Refresh displayOrder from userdata: either the persisted order (after a refresh or a load from a .jasp file) or an empty array that will be
		//filled from the meta order below (first render).
		this.displayOrder = (this.userdata && _.isArray(this.userdata.displayOrder)) ? this.userdata.displayOrder.slice() : [];

		var results				= this.model.get("results");
		var titleAnalysis		= this.model.get("title");
		var dataSpecAnalysis	= this.model.get("dataSpec");

		if (results === "" || results === null) {
			progress = this.model.get("progress");

			if (progress !== null && progress.value > -1)
				this.updateProgressbarInResults();
			return this;
		}

		// Accessibility: this render swaps out the DOM the analysis lives in.
		// If a table drill-in or the keyboard focus is inside it, leave the
		// drill first and remember the focused block (by its order among the
		// narratable blocks of this analysis) so focus can be restored on the
		// new tree instead of falling back to <body>.
		var a11y = JASPWidgets.a11y;
		var focusWasInside = false;
		var focusBlockIndex = -1;
		if (a11y) {
			if (a11y.drillTable && this.$el[0].contains(a11y.drillTable))
				a11y.exitDrill();

			var activeEl = document.activeElement;
			if (activeEl && activeEl !== document.body && this.$el[0].contains(activeEl)) {
				focusWasInside = true;
				var blocksBefore = a11y.visibleBlocks().filter(function (block) { return this.$el[0].contains(block); }, this);
				focusBlockIndex = blocksBefore.indexOf(activeEl);
			}
		}

		this.toolbar.$el.detach();
		this.detachNotes();

		var $innerElement = this.$el;
		$innerElement.find(".jasp-progressbar-container").remove();

		var $tempClone = $innerElement.clone();
		//Transient visual copy used for the error fallback: strip the ids so the
		//cloned table-unique header-/cell- ids can never collide with the tree
		//that is about to be built (the error path clones this copy again).
		$tempClone.find("[id]").addBack().removeAttr("id");
		this.$el.before($tempClone).detach();

		this.destroyViews();

		this.views.push(this.rSyntaxView)

		this.views.push(this.viewNotes.firstNoteNoteBox);

		$innerElement.empty();

		if (!results.error) {
			$innerElement.removeClass("error-state");
			meta = results[".meta"]
			if (meta) {
				this.createResultsViewFromMeta(results, meta, $innerElement);

				//Make sure displayOrder actually reflects what is on screen now: createResultsViewFromMeta applies the persisted order, but on a
				//first render (no saved order) or when meta entries were added or removed we (re)build it from the views that were just created.
				if (this.views) {
					var names = [];
					for (var v = 0; v < this.views.length; v++) {
						var view = this.views[v];
						if (view === this.rSyntaxView || view === this.viewNotes.firstNoteNoteBox || view === this.viewNotes.lastNoteNoteBox)
							continue;
						if (view.model && view.model.get && view.model.get('name') !== undefined)
							names.push(view.model.get('name'));
					}
					if (names.length > 0)
						this.displayOrder = names;
				}
			}
		} else {
			var status = this.model.get("status");
			var errorMessage = results.errorMessage
			this.setErrorOnPreviousResults(errorMessage, status, $tempClone, $innerElement);
		}

		this._setTitle(titleAnalysis, 'h2', dataSpecAnalysis);

		this.progressbar.render();
		$innerElement.prepend(this.progressbar.$el);

		this.viewNotes.lastNoteNoteBox.render();
		$innerElement.append(this.viewNotes.lastNoteNoteBox.$el);

		this.viewNotes.firstNoteNoteBox.render();
		$innerElement.prepend(this.viewNotes.firstNoteNoteBox.$el);

		// this.rSyntaxView.render(); //in fact only need to push the view without rendering it again
		$innerElement.prepend(this.rSyntaxView.$el);

		this.toolbar.setStatus(this.model.get("status"));
		this.toolbar.render();
		$innerElement.prepend(this.toolbar.$el);

		this.views.push(this.viewNotes.lastNoteNoteBox);

		$tempClone.replaceWith($innerElement);
		$tempClone.empty();

		// Accessibility: now that the tree is attached, give plots their
		// narratable role/label (container -> analysis title -> position),
		// and bind AT activation handlers to the narratable blocks.
		if (JASPWidgets.a11y) {
			JASPWidgets.a11y.enrichPlots($innerElement, titleAnalysis);
			JASPWidgets.a11y.enrichActions($innerElement);
		}

		// Accessibility: put the keyboard focus back where it was before the
		// re-render destroyed the old tree. The counterpart block is matched
		// by its order among this analysis's narratable blocks; anything that
		// cannot be matched (e.g. focus was on a cell or inside an editor)
		// falls back to the analysis title.
		if (a11y && focusWasInside) {
			var blocksAfter = a11y.visibleBlocks().filter(function (block) { return this.$el[0].contains(block); }, this);
			var restoreTo = (focusBlockIndex >= 0 && focusBlockIndex < blocksAfter.length) ? blocksAfter[focusBlockIndex] : null;
			if (!restoreTo)
				restoreTo = this.$el.find('.in-toolbar').first()[0] || null;
			if (restoreTo)
				restoreTo.focus();
		}

		if (results.error)
			this.setHeightErroredAnalysis($innerElement);

		var self = this;

		//While dragging: shrink ALL display items (the dragged one included) into
		//miniatures of their real content, Restored on drop/cancel.
		var collapseItem = function ($item) {
			if ($item.length === 0 || $item.hasClass("jasp-drag-mini"))
				return;

			//zoom (Chromium/QtWebEngine) re-layouts the content at reduced size:
			//a true miniature with no cropping and no leftover blank space.
			var h = $item.outerHeight();
			$item.css("zoom", Math.min(0.4, 120 / Math.max(h, 1)));
			$item.addClass("jasp-drag-mini");
		};

		var collapseSiblings = function (exceptEl) {
			self.$el.children(".jasp-display-item").each(function () {
				var $item = $(this);
				if ($item.get(0) === exceptEl)
					return;

				collapseItem($item);
			});
			self.$el.addClass("jasp-dragging");
		};

		var expandSiblings = function () {
			self.$el.children(".jasp-display-item.jasp-drag-mini").each(function () {
				$(this).css("zoom", "").removeClass("jasp-drag-mini");
			});
			self.$el.removeClass("jasp-dragging");
		};

		this.$el.sortable({
				items: "> .jasp-display-item",
				handle: ".jasp-drag-handle",
				revert: true,
				tolerance: "pointer",
				cursor: "move",
				placeholder: "ui-state-highlight",
				helper: function (event, $item) {
					//Screenshot-like thumbnail: a zoomed-down clone of the full item
					//(DOM + CSS do the "capture", no canvas needed).
					var $clone = $item.clone(); //deep, without events/data
					$clone.find(".jasp-drag-handle").remove();
					$clone.removeClass("jasp-drag-mini");

					var w = $item.outerWidth();
					var h = $item.outerHeight();
					var z = Math.min(0.35, 240 / Math.max(w, 1), 160 / Math.max(h, 1));
					$clone.css({ width: w, zoom: z });

					var $thumb = $("<div class='jasp-drag-thumb'></div>");
					$thumb.css({
						width: Math.round(w * z),
						height: Math.round(h * z)
					});
					$thumb.append($clone);
					return $thumb;
				},
				start: function (event, ui) {
					collapseSiblings(ui.item.get(0));
					//FIXME: The dragged item is represented by the helper thumbnail above;shrink + hide the in-flow source so sortable's follow-offset math is not applied to a zoomed element.
					collapseItem(ui.item);
					ui.item.css("visibility", "hidden");

					var sortable = self.$el.sortable("instance");
					sortable.refreshPositions(true);
					sortable.options.placeholder.update(sortable, sortable.placeholder); 	//zoom changed every item's layout AFTER sortable cached their geometry at mousedown; without this refreshPositions/update the placeholder jumps between stale rects for the first few mousemoves.
				},
				stop: function (event, ui) {
					ui.item.css("visibility", "");
					expandSiblings();
				},
				update: function (event, ui) {
					if (ui.sender)
						return; // item moved between sortables, not supported here

					var order = [];
					self.$el.children(".jasp-display-item").each(function () {
						var name = $(this).data("jasp-name");
						if (name !== undefined && name !== null)
							order.push(name);
					});

					if (order.length > 0 && !_.isEqual(order, self.displayOrder)) {
						self.displayOrder = order;

						//Keep this.views in sync with the new visual order: the exporter serializes views in array order,so a stale views order would export an unsorted index.html.
						var byName = {};
						for (var v = 0; v < self.views.length; v++)
							byName[self.views[v].model.get('name')] = self.views[v];
						var reorderedViews = [];
						for (var o = 0; o < order.length; o++) {
							var view = byName[order[o]];
							if (view !== undefined)
								reorderedViews.push(view);
						}
						//Append any views not represented in the DOM order (notes, rsyntax, ...)
						for (var v = 0; v < self.views.length; v++) {
							if (reorderedViews.indexOf(self.views[v]) === -1)
								reorderedViews.push(self.views[v]);
						}
						self.views = reorderedViews;

						//analysis:userDataChanged -> window.getAllUserData() -> jasp.setAllUserDataFromJavascript -> Analysis::setUserData
						self.trigger("analysis:userDataChanged");
					}
				}
			})
			.disableSelection();

		return this;
	},

	setRSyntax: function(syntax) {
		if (syntax) {
			this.rSyntaxView.setScript(syntax);
			this.rSyntaxView.setVisibility(true)
		} else
			this.rSyntaxView.setVisibility(false)
	},

	unselect: function () {
		this.$el.removeClass("selected");
	},

	select: function () {
		this.$el.addClass("selected")
	},

	setHasReport: function (hasReport) {
		if(hasReport)	{ this.$el.addClass		("hasJaspReport")
		} else			{ this.$el.removeClass	("hasJaspReport")	}
	},

	destroyViews: function() {
		for (var i = 0; i < this.volatileViews.length; i++)
			this.volatileViews[i].close();

		this.volatileViews = [];
		this.views = [];
	},

	// JASPWidgets.imagePrimitive view nested inside an imageView wrapper, this is the view that owns the DOM rendering.
	findImagePrimitive: function(name) {
		var found = null;
		var searchViews = function(views) {
			for (var i = 0; i < views.length && found === null; i++) {
				var view = views[i];
				if (!view) continue;
				if (view.myView && view.model && view.model.get("name") === name) {
					found = view.myView;
					return;
				}
				if (view.views) searchViews(view.views);
				if (view.localViews) searchViews(view.localViews);
			}
		};
		searchViews(this.volatileViews);
		return found;
	},

	onClose: function () {
		this.destroyViews();
		this.toolbar.close();

		for (var i = 0; i < this.viewNotes.list.length; i++)
			this.viewNotes.list[i].widget.close();
	}
});
