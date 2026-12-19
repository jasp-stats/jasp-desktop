var JASPWidgets = {};

var i18nStrsObj = {};
// The global translation function needs to be loaded before all other .js files.
window.setI18nStrings = function (i18nObject) {
		i18nStrsObj = i18nObject
		return i18nStrsObj
}

// Use i18n(...) to call strings to be translated then update them in MainPage.qml
function i18n(str) {
	if (typeof str === "string") {
		let findI18nStr = i18nStrsObj[str] !== null && i18nStrsObj[str] !== undefined;
		if (findI18nStr) {
			return i18nStrsObj[str];
		} else {
			return str;
		}
	} else {
		console.error("i18n can only be used for literal strings")
		return str;
	}
}

class SvgToPng {
	constructor() { }

	/**
	 * Convert all SVG inside the specified element to PNG format and replace the original SVG elements with PNG
	 * @method convert
	 * @param {HTMLElement} element
	 * @returns {HTMLElement}
	 */
	convert(element) {
		const svgs = element.querySelectorAll("svg");
		if (svgs.length > 0) {
			svgs.forEach(svg => {
				const canvas = document.createElement('canvas');
				const svgWidth = svg.width ? svg.width.baseVal.value : svg.getAttribute("width");
				const svgHeight = svg.height ? svg.height.baseVal.value : svg.getAttribute("height");
				const svgDisplay = window.getComputedStyle(svg, null).display;
				const svgVerticalAlign = window.getComputedStyle(svg, null).verticalAlign;
				canvas.width = parseFloat(svgWidth) * 1.5;
				canvas.height = parseFloat(svgHeight) * 1.5;
				const img = new Image();
				img.src = 'data:image/svg+xml;base64,' + btoa(unescape(encodeURIComponent(svg.outerHTML)));
				img.onload = ()=> {
					canvas.getContext('2d').drawImage(img, 0, 0, canvas.width, canvas.height);
					const pngDataUrl = canvas.toDataURL('image/png', 1);
					const newImg = new Image();
					newImg.src = pngDataUrl;
					newImg.width = svgWidth;
					newImg.height = svgHeight;
					newImg.style.display = svgDisplay ? svgDisplay : "inline-block";
					newImg.style.verticalAlign = svgVerticalAlign ? svgVerticalAlign : "middle";
					if (svg.parentNode)
						svg.parentNode.replaceChild(newImg, svg);
				};
			});
			return element;
		}
		return element;
	}

	static convert(element) {
		const svgToPng = new SvgToPng();
		return svgToPng.convert(element);
	}
}

JASPWidgets.ExportProperties = {

	format: {
		raw: 0,
		html: 1, //bit 1
		formatted: 2, //bit 2
		formattedHTML: 3
	},

	process: {
		copy: 0,
		save: 1
	},

	htmlImageFormat: {
		temporary: 0,
		resource: 1,
		embedded: 2
	}
}

JASPWidgets.Exporter = {

	params: function () {

		this.format = JASPWidgets.ExportProperties.format.raw,
		this.process = JASPWidgets.ExportProperties.process.copy,
		this.htmlImageFormat = JASPWidgets.ExportProperties.htmlImageFormat.temporary,
		this.includeNotes = false;

		this.htmlOnly = function () {
			return (this.format & JASPWidgets.ExportProperties.format.html) === JASPWidgets.ExportProperties.format.html
		};

		this.clone = function () {
			var cloneParams = new JASPWidgets.Exporter.params();
			cloneParams.format = this.format;
			cloneParams.process = this.process;
			cloneParams.htmlImageFormat = this.htmlImageFormat;
			cloneParams.includeNotes = this.includeNotes;
			return cloneParams;
		};
	},

	data: function (raw, html) {

		if (raw == null)
			raw = "";

		this.raw = raw;
		this.html = html;
	},

	begin: function (exportObj, exportParams, completedCallback, useNBSP, innerStyle) {

		if (innerStyle === undefined)
			innerStyle = "";

		if (useNBSP == undefined)
			useNBSP = false;

		if (exportParams == undefined)
			exportParams = new JASPWidgets.Exporter.params();
		else if (exportParams.error)
			return false;

		if (exportObj.views) {
			var viewList = [];
			for (var i = 0; i < exportObj.views.length; i++) {
				var view = exportObj.views[i];
				if (exportParams.includeNotes || view.$el.hasClass('jasp-notes') === false) {
					if (view.$el.hasClass('removed') === false)
						viewList.push(view);
				}
			}

			if (viewList.length === 0)
				completedCallback.call(exportObj, exportParams, new JASPWidgets.Exporter.data(null, ""));
			else {
				exportObj.buffer = [];
				exportObj.exportCounter = viewList.length;

				for (var i = 0; i < viewList.length; i++)
					this._exportView(exportParams, viewList[i], i, exportObj, useNBSP, innerStyle, completedCallback);
			}
		}
		else if (exportObj.exportBegin)
			exportObj.exportBegin(exportParams, completedCallback);
		else
			return false;


		return true;
	},

	_exportView: function (exportParams, view, i, parent, useNBSP, innerStyle, completedCallback) {

		var self = parent;
		var index = i;
		var callback = completedCallback;

		var cc = function (exParams, exContent) {
			self.buffer[index] = exContent;
			self.exportCounter -= 1;
			if (self.exportCounter === 0) {
				var completeText = "";
				var raw = null;
				if (!exportParams.error) {
					completeText = `<div class="${self.className}" ${self.getStyleAttr()} >\n`;
					completeText += `<div style="display:inline-block; ${innerStyle}">\n`;
					if (!self.disableTitleExport && self.toolbar !== undefined) {
						completeText += JASPWidgets.Exporter.getTitleHtml(self.toolbar, exportParams)
					}
					var firstItem = true;
					for (var j = 0; j < self.buffer.length; j++) {
						if (self.buffer[j]) {
							if (self.buffer[j].raw !== null && self.buffer[j].raw !== '')
								raw = self.buffer[j].raw;

							var bufferHtml = self.buffer[j].html;
							if (bufferHtml !== '') {
								var includeSpacer = false;
								if (exParams.format !== JASPWidgets.ExportProperties.format.formattedHTML) {
									if (firstItem === false && (JASPWidgets.Exporter.isInlineStyle(self.views[j - 1].$el) == false)) {
										if ((this.hasExportNSBFOverride && this.hasExportNSBFOverride()) || this.useExportNSBF)
											includeSpacer = this.useExportNSBF();
										else
											includeSpacer = useNBSP;
									}
								}

								if (includeSpacer)
									completeText += "&nbsp;";

								completeText += self.buffer[j].html;
								firstItem = false;
							}
						}
					}
					completeText += "</div>";
					completeText += "</div>";
				}

				if (parent.exportWrapper)
					completeText = parent.exportWrapper(completeText);

				callback.call(self, exportParams, new JASPWidgets.Exporter.data(raw, completeText));
				self.buffer = [];
			}
		}
		view.exportBegin(exportParams, cc);
	},

	getStyles: function (element, styleItems) {

		var css = element.css(styleItems);
		if (css === undefined)
			return "";

		var style = "";
		for (var i = 0; i < styleItems.length; i++)
		{
			var styleItem = styleItems[i];
			if (css[styleItem])
				style += styleItem + ": " + css[styleItem] + "; "
		}

		if (style)
			style = "style='" + style + "'";

		return style;
	},

	getSpacingStyles: function (element, exportParams) {
		return JASPWidgets.Exporter.getStyles(element, ["padding", "margin", "display", "float"]);
	},

	getHeaderStyles: function (element, exportParams) {
		return JASPWidgets.Exporter.getStyles(element, ["padding", "text-align", "margin", "display", "float", "vertical-align", "font-size", "font", "font-weight", "color", "font-style", "text-transform"]);
	},

	getTableStyles: function (element, exportParams) {
			return JASPWidgets.Exporter.getStyles(element, ["border-collapse", "border-top-width", "border-bottom-width", "border-left-width", "border-right-width", "border-color", "border-style", "padding", "text-align", "margin-bottom", "margin-top", "display", "float", "color"]);
	},

	getTableContentStyles: function (element, exportParams) {
			return JASPWidgets.Exporter.getStyles(element, ["border-collapse", "border-top-width", "border-bottom-width", "border-left-width", "border-right-width", "border-color", "border-style", "padding", "text-align", "margin", "display", "float", "font-size", "font-weight", "font", "color", "background", "background-color"]);
	},

	getErrorStyles: function (element, component) {
		if (component === "error-message-positioner")
			return JASPWidgets.Exporter.getStyles(element, ["padding", "margin", "display", "float", "color", "height", "overflow", "position", "top", "z-index"]);
		else if (component === "error-message-box")
			return JASPWidgets.Exporter.getStyles(element, ["margin", "border", "background-color", "color", "padding", "display", "float", "border-radius", "min-width", "max-width", "white-space"]);
		else if (component === "error-message-symbol ")
			return JASPWidgets.Exporter.getStyles(element, ["margin", "border", "background-color", "color", "padding", "display", "float"]);
		else
			return JASPWidgets.Exporter.getStyles(element, ["margin", "border", "background-color", "color", "padding", "text-align", "display", "float", "vertical-align", "font-size", "font", "font-weight"]);
	},

	getNoteStyles: function (element, exportParams) {
			return JASPWidgets.Exporter.getStyles(element, ["margin", "padding", "max-width", "min-width", "display", "font-size", "font-weight", "font", "color", "border-top-style", "border-top-width", "border-top-color", "border-bottom-style", "border-bottom-width", "border-bottom-color"]);
	},

	exportErrorWindow: function (element, error) {
		var text = "";

		if (error && error.errorMessage) {

			text += '<div ' + JASPWidgets.Exporter.getErrorStyles(element, 'error-message-positioner') + '>'
			text += '<div ' + JASPWidgets.Exporter.getErrorStyles(element.find('.error-message-box'), 'error-message-box') + '>'
			text += '<span ' + JASPWidgets.Exporter.getErrorStyles(element.find('.error-message-symbol'), 'error-message-symbol') + '></span>'
			text += '<div ' + JASPWidgets.Exporter.getErrorStyles(element.find('.error-message-message'), 'error-message-message') + '>' + error.errorMessage + '</div>'
			text += '</div>'
			text += '</div>'
		}

		return text;
	},

	isInlineStyle: function (element) {
		var css = element.css("display");

		return css === "inline" || css === "inline-block";
	},

	getTitleHtml: function (toolbar, exportParams) {
		var title = toolbar.title === undefined ? "" : toolbar.title;

		//The dataset/filter indication is shown as part of the heading, so it is exported along with it.
		//The export carries no stylesheet, hence the space that the stylesheet provides when displaying.
		if (toolbar.titleSuffix !== undefined && toolbar.titleSuffix !== "")
			title += " " + toolbar.titleSuffix;

		var html = title;
		if (toolbar.titleTag !== undefined) {
			var headerStyles = " " + JASPWidgets.Exporter.getHeaderStyles(toolbar.$title(), exportParams);
			html = '<' + toolbar.titleTag + headerStyles + '>' + title + '</' + toolbar.titleTag + '>';
		}

		var topLevelStyles = " " + JASPWidgets.Exporter.getSpacingStyles(toolbar.$el, exportParams);
		return '<div ' + topLevelStyles + '>' + html + '</div>';
	},
};

JASPWidgets.View = Backbone.View.extend({

	inCollection: false,

	getStyleAttr: function (styleItems) {

		return JASPWidgets.Exporter.getStyles(this.$el, ["padding", "text-align", "margin-bottom", "margin-top", "margin-left", "margin-right", "display", "float", "position"]);

	},

	_isClosed: false,
	/** Removes DOM tree elements and any listeners from or too the view object */
	close: function () {
		if (!this._isClosed) {
			if (this.onClose)
				this.onClose();

			//Views that bind document-level handlers (Toolbar, ResizeableView)
			//override this to unbind exactly *their* handlers in close().
			if (this._unbindDocumentHandlers)
				this._unbindDocumentHandlers();

			this.remove();
			this.off();
			this._isClosed = true;
		}
	},
})


JASPWidgets.Toolbar = JASPWidgets.View.extend({
	initialize: function () {
		//A per-instance wrapper (the prototype method is shared by every
		//toolbar) plus a namespace, so close() can unbind exactly this
		//toolbar's document-level handler without touching the others'.
		var self = this;
		this._documentMouseDown = function (e) { self._mouseDownGeneral(e); };
		$(document).on("mousedown.jaspToolbar", this, this._documentMouseDown);
		this.fixed = false;
		this.visible = false;
		this.selected = false;
		this.editing = false;
	},

	_unbindDocumentHandlers: function () {
		if (this._documentMouseDown)
			$(document).off("mousedown.jaspToolbar", this._documentMouseDown);
	},

	$title: function() {
		return this.$el.find(this.titleTag);
	},

	//The heading can hold a suffix (the dataset/filter an analysis runs on) that is shown but not editable,
	//so everything to do with editing goes through the title part alone.
	$titleCore: function() {
		var $title	= this.$title();
		var $core	= $title.find('.toolbar-title-core');

		return $core.length > 0 ? $core : $title;
	},

	titleHtml: function() {
		var suffix = (this.titleSuffix === undefined || this.titleSuffix === "") ? "" : '<span class="toolbar-title-suffix">' + this.titleSuffix + '</span>';

		return '<span class="toolbar-title-core">' + this.title + '</span>' + suffix;
	},

	setStatus: function(status) {
		this.status = status;
	},

	render: function () {
		this.$el.empty();

		if (this.titleTag !== undefined)
			this.$el.addClass(this.titleTag + "-toolbar");

		if (this.title !== undefined) {
			if (this.titleTag !== undefined) {
				// Accessibility: make the title focusable so screen-reader
				// users can reach it; collapsible containers also expose
				// their state via aria-expanded (kept in sync in
				// setCollapsedState).
				var collapsible = this.options && this.options.hasCollapse && this.parent.setCollapsedState !== undefined;
				var expandedAttr = '';
				if (collapsible) {
					var collapsedNow = this.parent.isCollapsed && this.parent.isCollapsed();
					expandedAttr = ' aria-expanded="' + (collapsedNow ? 'false' : 'true') + '"';
				}
				this.$el.append('<' + this.titleTag + ' class="in-toolbar toolbar-clickable" tabindex="0"' + expandedAttr + '>' + this.titleHtml() + '</' + this.titleTag + '>');
			}
			else
				this.$el.append(this.title);
		}

		if (this.hasMenu)
		{
			this.$el.append('<div class="toolbar-button toolbar-clickable jasp-menu jasp-hide"/>')

			//var $menuBtn = this.$el.find(".jasp-menu")

			var $self = this.$el.find(">:first-child");
			$self.tooltip({
				content: "...",
				items: "*",
				disabled: true,
				show: {
					duration: 250,
					effect: "fade",
					delay: 250
				},
				close: function () {
					window.setTimeout(function () {
						$self.tooltip("option", "disabled", true)
					}, 2000)
				},
				position: {
					my: "left top",
					at: "left bottom+5",
					collision: "flipfit"
				}
			})
		}

		if (this.status !== undefined)
			this.$el.append('<div class="status ' + this.status + '"></div')

		return this;
	},

	events: {
		'mousedown .toolbar-clickable': '_mouseDown',
		'focusout': '_looseFocus',
		'keydown .in-toolbar': '_keydown',

	},

	startEdit: function (callbackWhenDone) {
		this.editing	= true;
		var element		= this.$titleCore();

		this["callback"] = callbackWhenDone;

		element.addClass("toolbar-editing");
		element[0].setAttribute("contenteditable", true);

		element.focus();

		//Plain-text paste interception: must be a DIRECT "paste" handler. The 3-arg
		//.on("focus", "paste", ...) form binds a delegated handler with SELECTOR "paste"
		//(matches nothing), so the interception never fired and rich clipboard HTML landed
		//in this contenteditable title unsanitized (PR #5051's fix had regressed).
		element.on("paste", function (event) {
			var pastedData = event.originalEvent.clipboardData.getData('text/plain');
			this.innerHTML = pastedData;
			event.preventDefault();
		});
	},

	endEdit: function (saveTitle) {
		if (this._editEnding)
			return;

		this._editEnding	= true;
		var element			= this.$titleCore();
		element.removeClass("toolbar-editing");

		element[0].setAttribute("contenteditable", false);
		this.editing	= false;
		var selection	= window.getSelection();
		selection.removeAllRanges();

		element.off("paste");

		if (saveTitle)	this.setTitle(element.text());
		else			element.html(this.title);

		this._editEnding = false;

		if(this["callback"] !== undefined && this["callback"] !== null)
		{
			this["callback"](this.title);
			this["callback"] = null;
		}
	},

	setTitle: function(title) {
		this.title = title;
	},

	_looseFocus: function () {
		this.endEdit(true);
	},

	_keydown: function (e) {
		if (this.editing) {
			if (e.which == 9) {
				e.preventDefault();
			}
			else if (e.which == 13) {
				e.preventDefault();
				this.endEdit(true);
			}
			else if (e.which == 27) {
				e.preventDefault();
				this.endEdit(false);
			}
			return;
		}

		// Accessibility: keyboard activation of titles/expanders.
		// Enter/Space toggles a collapsible container. On titles that have a
		// menu but no expander (e.g. an analysis or table title) plain
		// Enter/Space opens that menu — the title's activation *is* the menu.
		// Shift+Enter (also Ctrl+Enter, or Shift+F10) opens the menu on any
		// title, so activating a table can't accidentally open the menu.
		if (e.which == 13 || e.which == 32) {
			e.preventDefault();
			if (e.shiftKey || e.ctrlKey) {
				this._showMenu(0, 0);
			}
			else if (this.options && this.options.hasCollapse && this.parent.setCollapsedState !== undefined) {
				this.parent.collapseMenuClicked();
			}
			else if (this.hasMenu) {
				this._showMenu(0, 0);
			}
		}
		else if (e.which == 93 || (e.shiftKey && e.which == 121)) {
			e.preventDefault();
			this._showMenu(0, 0);
		}
	},

	_mouseDownGeneral: function (e) {
		if (!e || !e.data) return;
		var self = e.data;
		self.decreaseFixedness();
	},

	setVisibility: function (value) {
		this.visible = value;

		if (this.fixed)
			return;

		if (value) {
			this.$(".toolbar-button").removeClass('jasp-hide');
		}
		else {
			this.$(".toolbar-button").addClass('jasp-hide');
		}
	},

	_mouseDown: function (e) {
		return this._showMenu(e.screenX, e.screenY);
	},

	// Opens the analysis/context menu for this title. screenX/screenY are
	// only stored for legacy compatibility — the QML menu anchors to the
	// element-derived rX/rY/rXright, so keyboard activation passes 0s.
	_showMenu: function (screenX, screenY) {

		if (this.editing)
			return true;

		if (this.parent.isCollapsed && this.parent.isCollapsed() && this.parent.setCollapsedState) {
			this.parent.setCollapsedState(false);
			return true;
		}

		this.setFixedness(2);

		var $titleLabel = this.$el.find('>:first-child');

		var offset = $titleLabel.offset();

		var posY = offset.top + $titleLabel.height() - $(window).scrollTop() + 3;
		var posX = offset.left - $(window).scrollLeft();
		var posXright = offset.left + $titleLabel.outerWidth() - $(window).scrollLeft();

		this.options.rX = posX;
		this.options.rY = posY;
		this.options.rXright = posXright;

		this.options.x = screenX;
		this.options.y = screenY;

		if (this.options.hasNotes)
			this.options['noteOptions'] = this.parent.noteOptions();

		if (this.options.hasCollapse)
			this.options['collapseOptions'] = this.parent.collapseOptions();

		// TODO: check if this is needed
		if (this.options.hasInteractiveImg)
			this.options['interactiveOptions'] = this.parent.interactiveOptions();

		if (this.parent.model && this.parent.model.get('id') !== undefined)
			this.options['_analysisId'] = this.parent.model.get('id');

		this.parent.trigger('toolbar:showMenu', this.parent, this.options);

		return true;
	},

	decreaseFixedness: function() {
		this.setFixedness(this.fixed - 1);
	},

	setFixedness: function (value) {
		this.fixed = Math.max(0, value);
		this.setVisibility(this.visible);
		this.setSelected(this.fixed !== 0);
	},

	setParent: function (parent) {
		this.parent = parent;
		this.options = {
			//If you add something here don't forget to do the same in resultmenumodel.cpp
			hasCopy:				(parent.hasCopy			=== undefined || parent.hasCopy())			&& parent.copyMenuClicked			!== undefined,
			hasCite:				(parent.hasCitation		=== undefined || parent.hasCitation())		&& parent.citeMenuClicked			!== undefined,
			hasNotes:				(parent.hasNotes		=== undefined || parent.hasNotes())			&& parent.notesMenuClicked			!== undefined,
			hasSaveImg:				(parent.isConvertible	=== undefined || parent.isConvertible())	&& parent.saveImageClicked			!== undefined,
			hasEditImg:				(parent.isEditable		=== undefined || parent.isEditable())		&& parent.editImageClicked			!== undefined,
			hasInteractiveImg:		(parent.hasInteractive	=== undefined || parent.hasInteractive())	&& parent.interactiveImageClicked	!== undefined,
			hasEditTitle:			(parent.hasEditTitle	=== undefined || parent.hasEditTitle())	&& parent.editTitleClicked			!== undefined,
			hasRemove:				(parent.hasRemove		=== undefined || parent.hasRemove())		&& parent.removeMenuClicked			!== undefined,
			hasDuplicate:			(parent.hasDuplicate	=== undefined || parent.hasDuplicate())	&& parent.duplicateMenuClicked		!== undefined,
			hasShowDeps:			(parent.hasShowDeps		=== undefined || parent.hasShowDeps())		&& parent.showDependenciesClicked	!== undefined,
			hasCollapse:			(parent.hasCollapse		=== undefined || parent.hasCollapse())		&& parent.collapseMenuClicked		!== undefined,
			hasLaTeXCode:			(parent.hasLaTeXCode	=== undefined || parent.hasLaTeXCode())	&& parent.latexCodeMenuClicked		!== undefined,
			hasRemoveAllAnalyses:	parent.menuName			=== 'All',
			hasRefreshAllAnalyses:	parent.menuName			=== 'All',
			hasExportResults:		parent.menuName			=== 'All' || parent.menuName === 'Analysis',
			hasShowRSyntax:			parent.menuName			=== 'All',

			objectName:				parent.menuName
		};

		this.hasMenu =	this.options.hasCopy			|| this.options.hasCite		|| this.options.hasSaveImg		|| this.options.hasEditImg		||
						this.options.hasDuplicate		|| this.options.hasNotes	|| this.options.hasRemove		|| this.options.hasRemoveAll	||
						this.options.hasEditTitle		|| this.options.hasCollapse || this.options.hasLaTeXCode	|| this.options.hasShowDeps		||
						this.options.hasExportResults	|| this.options.hasInteractiveImg ;
	},

	selectionElement: function() {	return this.parent.$el;	},

	setSelected: function (value) {
		this.selected			= value;
		var $selectionElement	= this.selectionElement();

		if (value)	$selectionElement.addClass(		"jasp-menu-selected")
		else		$selectionElement.removeClass(	"jasp-menu-selected")

	},

	displayMessage: function (msg) {
		if (msg !== undefined) {
			var $self = this.$el.find(">:first-child");
			$self.tooltip("option", "content", msg)
			$self.tooltip("option", "disabled", false)
			$self.tooltip("open")

			window.setTimeout(function () {	$self.tooltip("close")	}, 2000)
		}
	},

	completeEvent: function () {
		this.setFixedness(0);
	}
})

JASPWidgets.RSyntaxModel = Backbone.Model.extend({
	defaults: {
		analysis: {},
		script: ""
	},
	getFromAnalysis: function(item) {
		return this.attributes.analysis.model.get(item);
	}

});

JASPWidgets.RSyntaxView = JASPWidgets.View.extend({
	initialize: function() {
		this.$el.addClass("jasp-rsyntax-container");
		this.$el.addClass("jasp-hide");
		this.$el.addClass("jasp-code");
		this._insertRSyntax()
	},
	setVisibility: function (value) {
		var self = this;
		self.$el.css("opacity", value ? 0 : 1);

		if (value === true) {
			self.$el.slideDown(200, function () {
				self._setVisibility(value);
				self.$el.animate({ "opacity": 1 }, 200, "easeOutCubic", function () {});
			});
		}
		else {
			self.$el.slideUp(200, function () {
				self._setVisibility(value);
			});
		}
	},

	_setVisibility: function(value) {
		this.visible = value
		if (value)
			this.$el.removeClass('jasp-hide');
		else
			this.$el.addClass('jasp-hide');
	},
	render: function() {
		let rScript = this.model.get("script").replace(/<br>/g, "\n");
		this.$el.find(".jasp-rsyntax")
					.html("<pre><code class='language-r'>" + rScript + "</code></pre>");
		setTimeout(() => {
			this.$el.find(".jasp-rsyntax")[0].querySelectorAll('pre code').forEach((el) => {
				el.innerHTML = hljs.highlight(el.textContent, { language: 'r' }).value;
			});
		}, 200);
	},
	_insertRSyntax: function() {
		$script = $("<span/>");
		$script.attr({
		  class: "jasp-rsyntax",
		  id: "rsyntax-" + this.model.getFromAnalysis("id")
		});

		this.$el.append($script);
	},
	setScript: function(value) {
		this.model.set("script", value);
		this.render();
	},
	clear: function() {
		this.$el.empty();
		this.initialize();
	},

	exportBegin: function (exportParams, completedCallback) {
		if (exportParams == undefined)
			exportParams = new JASPWidgets.Exporter.params();
		else if (exportParams.error)
			return false;

		var callback = this.exportComplete;
		if (completedCallback !== undefined)
			callback = completedCallback;

		var html = '';
		if (this.visible === true) {
			html += '<div ' + JASPWidgets.Exporter.getStyles(this.$el, ["padding", "border", "background-color", "font-size", "font", "font-weight", "display"]) + '>' + this.$el.get(0).innerHTML + '</div>';
		}

		callback.call(this, exportParams, new JASPWidgets.Exporter.data(null, html));
	},

	exportComplete: function (exportParams, exportContent) {
		if (!exportParams.error)
			pushHTMLToClipboard(exportContent, exportParams);
	}

});

JASPWidgets.Progressbar = Backbone.Model.extend({
	defaults: {
		analysis: {},
		label: "",
		value: -1,
		maxValue: 100
	},

	getFromAnalysis: function(item) {
		return this.attributes.analysis.model.get(item);
	}
});

JASPWidgets.ProgressbarView = JASPWidgets.View.extend({
	initialize: function() {
		this.$el.addClass("jasp-progressbar-container");
		// Accessibility: the container is the one element that survives re-renders
		// (only its children change), so it is the stable live region: progress
		// labels are announced as they change, and the terminal status is added
		// as text by _setDoneStatus. The status dot in the toolbar is
		// visibility:hidden, so it can carry nothing to a screen reader.
		this.$el.attr('role', 'status').attr('aria-live', 'polite');
		this.fadeOutActive = false;
	},

	render: function() {
		if(this.model.getFromAnalysis("progress") === null)
		{
			if (this._wasActive && !this._announcedDone && this._isFailedStatus())
				this._setDoneStatus(true); //the run ended without reaching max: a failure
			this._resetModel();
			this._fadeOut();
		}
		else if(this.model.getFromAnalysis("progress") !== undefined)
		{
			this._announcedDone = false; //new progress data: a (new) run is under way

			var label = this.model.getFromAnalysis("progress").label;
			var value = this.model.getFromAnalysis("progress").value;

			if(label !== undefined && value !== undefined)
			{

				if (this._blockRequest(value)) {
					return this;
				} else if (this._needsToComplete(value)) {
					label = this.model.get("label");
					value = this.model.get("maxValue");
				} else {
					label = this._makePrettyLabel(label);
					value = Math.min(this.model.get("maxValue"), value)
				}

				this.model.set("value", value);
				this.model.set("label", label);
			}

			this.clear();
			this._insertBar();
			this._wasActive = true;

			if (this.isComplete()) {
				this._setDoneStatus(false);
				this._resetModel();
				this._fadeOut();
			}
			else if (this._isFailedStatus())
				this._setDoneStatus(true);
		}

		return this;
	},

	clear: function() {
		this.$el.empty();
		this.initialize();
	},

	isActive: function() {
		return -1 < this.model.get("value") && this.model.get("value") < this.model.get("maxValue");
	},

	isComplete: function() {
		return this.model.get("maxValue") <= this.model.get("value");
	},

	_isFailedStatus: function() {
		var status = this.model.getFromAnalysis("status");
		return status === "fatalError" || status === "validationError";
	},

	// Screen readers: the container is an aria-live region, so a textual
	// terminal state is announced ("Analysis complete"/"Analysis failed") —
	// the bar only carries intermediate labels. Announced once per run.
	_setDoneStatus: function(failed) {
		if (this._announcedDone)
			return;
		this._announcedDone = true;
		this.$el.find(".jasp-progressbar-status").remove();
		this.$el.append('<span class="jasp-progressbar-status sr-only">' + (failed ? i18n('Analysis failed') : i18n('Analysis complete')) + '</span>');
	},

	_resetModel: function() {
		var defaults = this.model.defaults;
		defaults.analysis = this.model.get("analysis");
		this.model.clear().set(defaults);
	},

	_fadeOut: function() {
		this.fadeOutActive = true;
		var self = this;
		window.setTimeout(function() {
			if (self.fadeOutActive) { // no new progressbar was made in the mean time
				self._getCurrent().fadeOut(750, function() {
					self.clear();
				});
			}
		}, 250);
	},

	_getCurrent: function() {
		return this.$el.find(".jasp-progressbar");
	},

	_insertBar: function() {
		$container = $("<div/>");
		$container.attr({
			class: "jasp-progressbar",
			id: "progressbar-" + this.model.getFromAnalysis("id")
		});

		$progressbar = $("<progress class=''></progress>");
		$progressbar.attr({
			value: this.model.get("value"),
			max: this.model.get("maxValue")
		});

		$label = $("<span/>");
		$label.attr({
			class: "jasp-progressbar-label"
		});
		$label.html(this.model.get("label"));

		$container.append($progressbar);
		$container.append($label);

		this.$el.append($container);
	},

	_makePrettyLabel: function(label) {
		return this._addTrailingEllipsis(this._truncate(label));
	},

	_truncate: function(label) {
		var maxChars = 80;
		var sep = "...";
		if (maxChars < label.length) {
			var nCharsPerChunk = Math.floor((maxChars - sep.length) / 2);
			label = label.substring(0, nCharsPerChunk) + '<span class="jasp-progressbar-label-sep">' + sep + '</span>' + label.substring(label.length - nCharsPerChunk);
		}
		return label;
	},

	_addTrailingEllipsis: function(label) {
		if (label.length == 0)
			return label;

		var alphaNumericOrDotEnding = label.match(/[a-z0-9.]$/i)||[];
		if (alphaNumericOrDotEnding.length == 0)
			return label; // might look weird otherwise, e.g., ~~~...

		var endingDots = label.match(/\.+$/g)||[""];
		var numDotsToAdd = 3 - endingDots[0].length;
		if (numDotsToAdd < 0)
			return label.slice(0, numDotsToAdd);
		return label + ".".repeat(numDotsToAdd);
	},

	_blockRequest: function(value) {
		return !this.isActive() && (value == -1 || value >= this.model.get("maxValue"));
	},

	_needsToComplete: function(value) {
		return this.isActive() && (value == -1 || this.model.getFromAnalysis("status") == "complete");
	}
});

JASPWidgets.ActionView = JASPWidgets.View.extend({
	initialize: function () {
		this.$el.addClass('jasp-hide');
	},

	actionDisabled: function () {
		return false;
	},

	actionTargetElement: function () {
		return null;
	},

	setAction: function(action) {
		this.actionCallback = action;
	},

	render: function () {
		this.actionTargetElement().append(this.$el)

		return this;
	},

	events: {
		'click': '_clickHandler'
	},

	_clickHandler: function (e) {
		if (!this.actionDisabled())
			this.actionCallback.call(this);
	},

	setVisibility: function (value) {
		if (value && !this.actionDisabled())
			this.$el.removeClass('jasp-hide');
		else
			this.$el.addClass('jasp-hide');
	}
});

JASPWidgets.Resizeable = Backbone.Model.extend({

	defaults: { width: 150, height: 150 },

	setDim: function (w, h) {
		this.set({ width: w, height: h });
	}
});


JASPWidgets.ResizeableView = JASPWidgets.View.extend({

	/** Property used to silence events from firing when needed. This is not to be set directly. Set using 'resizeStart' method.*/
	silent: false,

	/** Initialises the class by assigning listeners to the model for external size changes and for global mouse events. */
	initialize: function () {
		this._resizeableViewBase = JASPWidgets.View.prototype;

		this.$el.addClass('jasp-hide');

		//Per-instance wrappers (the prototype methods are shared) plus a
		//namespace, so close() can unbind exactly this view's document-level
		//handlers without touching sibling views'.
		var self = this;
		this._documentMouseMove = function (e) { self._mousemove(e); };
		this._documentMouseUp   = function (e) { self._mouseup(e); };
		$(document).on("mousemove.jaspResizeable", this, this._documentMouseMove)
			.on("mouseup.jaspResizeable", this, this._documentMouseUp);
		this.listenTo(this.model, 'change:width', this.onModelChange);
		this.listenTo(this.model, 'change:height', this.onModelChange);
	},

	_unbindDocumentHandlers: function () {
		if (this._documentMouseMove)
			$(document).off("mousemove.jaspResizeable", this._documentMouseMove);
		if (this._documentMouseUp)
			$(document).off("mouseup.jaspResizeable", this._documentMouseUp);
	},

	/**
	* Returns the DOM tree element whose size attributes with be affected during resizing.
	This allows for the inheriting class to choose another element when required. See image.js
	* @return {Object} DOM Tree element
	*/
	resizeTargetElement: function() {
		return null;
	},

	/**
	* Renders the mouse resize button to the targeted DOM tree element.
	* @return {Object} 'this' for chaining.
	*/
	render: function () {
		this.resizeTargetElement().append(this.$el)

		this._refreshView();
		return this;
	},

	/** Called when an external event changes the views model obejct. */
	onModelChange: function () {
		var size = this._refreshView();
		this.onResized(size.width, size.height);
	},

	/**
	* Called when the model has been resized.
	* @param {Number} w - The width the model was resied to.
	* @param {Number} h - The height the model was resied to.
	*/
	onResized: function (w, h) {
		this.trigger("ResizeableView:resized", w, h)
	},

	/**
	* Refreshes the size of the view using the model information.
	* @return {Object} The size of the view. The object has a width and height property.
	*/
	_refreshView: function(){
		var w = this.model.get('width');
		var h = this.model.get('height');
		this.resizeView(w, h);
		return {
			width: w,
			height: h
		}
	},

	/**
	* Defines the maximum and minimum sizes the view can be resied to.
	* @return {Object} The object has a minWidth, minHeight, maxWidth, maxHeight properties.
	*/
	sizeLimit: function () {
		return {
			minWidth: 160,
			minHeight: 160,
			maxWidth: 2000,
			maxHeight: 2000
		};
	},

	/**
	* Defines the maximum and minimum sizes the view can be resied to.
	* @return {Object} The object has a minWidth, minHeight, maxWidth, maxHeight properties.
	*/
	_mouseResizingStart: function (e) {

		this.iX = e.pageX;
		this.iY = e.pageY;
		var limited = this._normaliseSize(this.model.get("width"), this.model.get("height"));
		this.iW = limited.width;
		this.iH = limited.height;
		this.mouseResizing = true;
		this.resizeStart(this.iW, this.iH, false);
		return false;
	},

	_normaliseSize: function(w, h) {
		var normalised = {};
		var limit = this.sizeLimit();
		normalised.width = Math.min(Math.max(w, limit.minWidth), limit.maxWidth);
		normalised.height = Math.min(Math.max(h, limit.minHeight), limit.maxHeight);
		return normalised;
	},

	resizeStart: function (w, h, silent) {
		this.silent = silent;
		this.resizing = true;
		this.onResizeStart(w, h);
	},

	onResizeStart: function(w, h)
	{
		if (this.silent === false)
			this.trigger("ResizeableView:resizeStart", w, h)
	},

	resizeView: function (w, h) {
		this.resizeTargetElement().css({
			width: w,
			height: h
		});
		this.onResizeView(w, h);
	},

	onResizeView: function (w, h) {
		if (this.silent === false)
			this.trigger("ResizeableView:viewResized", w, h);
	},

	resizeStop: function (w, h) {
		this.model.setDim(w, h);
		this.resizing = false;
		this.mouseResizing = false;
		this.silent = false;
		this.onResizeStop(w, h);
	},

	onResizeStop: function (w, h) {
		if (this.silent === false)
			this.trigger("ResizeableView:resizeStop", w, h)
	},

	isResizing: function () {
		return this.resizing;
	},

	isMouseResizing: function () {
		return this.mouseResizing;
	},

	events: {
			'mousedown': '_mouseResizingStart'
	},

	setVisibility: function (value) {
		if (value)
			this.$el.removeClass('jasp-hide');
		else
			this.$el.addClass('jasp-hide');
	},

	_mouseup: function (e) {
		if (!e || !e.data) return;
		var self = e.data;
		if (self.mouseResizing) {
			var limited = self._normaliseSize(self.iW + e.pageX - self.iX, self.iH + e.pageY - self.iY);
			self.iW = limited.width;
			self.iH = limited.height;
			self.resizeStop.call(self, self.iW, self.iH);
		}
	},

	_mousemove: function (e) {
		if (!e || !e.data) return;
		var self = e.data;
		if (self.mouseResizing) {
			var limited = self._normaliseSize(self.iW + e.pageX - self.iX, self.iH + e.pageY - self.iY);
			self.iW = limited.width;
			self.iH = limited.height;
			self.resizeView(self.iW, self.iH);
			self.iX = e.pageX;
			self.iY = e.pageY;
		}
	},
});
