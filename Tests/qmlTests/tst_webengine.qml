import QtTest
import QtQuick
import QtWebEngine
import QtWebChannel
import QtQuick.Controls
//import JASP.Controls		as JC


TestCase
{
		
	WebEngineView
	{
		id:						resultsView

		url:					"qrc:///html/index-jasp.html"
		
		signal jsDone(result: var);
		signal resultsLoaded();

		// Why the page did not load, for the failure message of waitForResultsPage
		property string loadProblem: ""

		onLoadingChanged: (loadRequest)=>
		{
			if(loadRequest.status === WebEngineView.LoadSucceededStatus)
				resultsLoaded();
			else if(loadRequest.status === WebEngineView.LoadFailedStatus)
				loadProblem = "loading " + loadRequest.url + " failed: " + loadRequest.errorString + " (error domain " + loadRequest.errorDomain + ", code " + loadRequest.errorCode + ")";
		}

		onRenderProcessTerminated: (terminationStatus, exitCode)=>
		{
			loadProblem = "the render process ended (termination status " + terminationStatus + ", exit code " + exitCode + ")";
		}
		
	}
	
	SignalSpy
	{
		id:				spyLoader
		target:			resultsView
		signalName:		"resultsLoaded"
	}
	
	SignalSpy
	{
		id:				spy
		target:			resultsView
		signalName:		"jsDone"
	}

	// The first QtWebEngine start can take several seconds on a CI runner (Windows especially).
	// tryCompare also passes when the page already finished loading, where SignalSpy.wait would time out.
	function waitForResultsPage()
	{
		tryVerify(function() { return spyLoader.count > 0 || resultsView.loadProblem !== ""; }, 30000,
				  "the results page did not finish loading within 30 s (no load result; loadProgress " + resultsView.loadProgress + ")");
		verify(resultsView.loadProblem === "", resultsView.loadProblem);
		compare(spyLoader.count, 1);
	}

	function test_format()
	{
		waitForResultsPage();
		
		
		resultsView.runJavaScript(	"let column=[{content: 1.234}];" +
									"let result = formatColumn(column=column, type='number', format='sf:4', alignNumbers=false, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		//console.log(spy.signalArguments[0][0])
		compare(spy.signalArguments[0][0], "1.234");
		
		spy.clear();
		resultsView.runJavaScript(	"result = formatColumn(column=column, type='number', format='sf:2', alignNumbers=false, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "1.2");
		
		
		spy.clear()
		resultsView.runJavaScript(	"result = formatColumn(column=column, type='number', format='sf:4', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "1.234");
		
		spy.clear()
		resultsView.runJavaScript(	"column=[{content: 123456789}];" +
									"result = formatColumn(column=column, type='number', format='sf:3', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
									function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "1.23&times;10<sup>+8</sup>");
		
		spy.clear()
		resultsView.runJavaScript(	"column=[{content: 1.234}];" +
									"result = formatColumn(column=column, type='number', format='dp:3', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
									function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "1.234");
		
		
		spy.clear()
		resultsView.runJavaScript(	"result = formatColumn(column=column, type='number', format='dp:1', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "1.2");
		
		
		spy.clear()
		resultsView.runJavaScript(	"column=[{content: 0.9999}];" +
									"result = formatColumn(column=column, type='number', format='p:0.01;dp:3', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "1.000");
		
		
		spy.clear()
		resultsView.runJavaScript(	"column=[{content: 0.9}];" +
									"result = formatColumn(column=column, type='number', format='p:0.01;dp:3', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], ".900");
		
		
		spy.clear()
		resultsView.runJavaScript(	"column=[{content: 1000234}];" +
									"setCurrentLocaleID('en', false);"+
									"result = formatColumn(column=column, type='number', format='monetary:EUR;thousands', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "€1,000,234");
		
		spy.clear()
		resultsView.runJavaScript(	"column=[{content: 1000234}];" +
									"setCurrentLocaleID('en', false);"+
									"result = formatColumn(column=column, type='number', format='monetary:EUR', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "€1000234");
		
		spy.clear()
		resultsView.runJavaScript(	"column=[{content: 1000234}];" +
									"setCurrentLocaleID('en', true);"+
									"result = formatColumn(column=column, type='number', format='monetary:EUR', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "€1,000,234");
		
		
		spy.clear()
		resultsView.runJavaScript(	"column=[{content: 1.01}];" +
									"result = formatColumn(column=column, type='number', format='pc', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "101.00&thinsp;%");
		
		
		spy.clear()
		resultsView.runJavaScript(	"column=[{content: 0.01}];" +
									"result = formatColumn(column=column, type='number', format='pc', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "1.00&thinsp;%");
		
		spy.clear()
		resultsView.runJavaScript(	"column=[{content: 0.9999}];" +
									"result = formatColumn(column=column, type='number', format='pc', alignNumbers=true, combine=false, modelFootnotes='');" +
									"result[0].content",
								  function(result) { resultsView.jsDone(result); });
		
		spy.wait(1000);
		compare(spy.count, 1);
		compare(spy.signalArguments[0][0], "99.99&thinsp;%");
	}

	function test_utils_comprehensive()
	{
		waitForResultsPage();

		spy.clear();
		//utils-test.js is no longer loaded in production (test code does not belong in
		//the shipped results page): load it on demand here. qrc supports synchronous
		//XHR, so the definitions are in place before runAllUtilTests() is called.
		resultsView.runJavaScript(
			"var __x = new XMLHttpRequest();" +
			"__x.open('GET', 'qrc:///html/js/utils-test.js', false);" +
			"__x.send();" +
			"(0, eval)(__x.responseText);" +
			"var r = runAllUtilTests();" +
			"JSON.stringify(r);",
			function(result) { resultsView.jsDone(result); }
		);

		spy.wait(1000);
		compare(spy.count, 1);

		var parsed = JSON.parse(spy.signalArguments[0][0]);

		console.log("Utils tests: " + parsed.passed + " passed, " + parsed.failed + " failed, " + parsed.total + " total");

		if (parsed.failed > 0) {
			for (var i = 0; i < parsed.results.length; i++) {
				var r = parsed.results[i];
				if (!r.passed)
					console.log("  FAIL: " + r.test + " | expected: '" + r.expected + "' | actual: '" + r.actual + "'");
			}
		}

		compare(parsed.failed, 0, "All util tests should pass (" + parsed.total + " total)");
	}

}




//function formatColumn(column, type, format, alignNumbers, combine, modelFootnotes, html = true, errorOnMixed = false) {
	/**
	 * Prepares the columns of a table to the required format
	 * @param column
	 * @param type           column type - string, number, pvalue, integer, ...
	 * @param format         decimal format, p-value format
	 * @param alignNumbers
	 * @param combine
	 * @param modelFootnotes
	 * @param html           html render or latex code. Default is true
	 * @param errorOnMixed   internal, used to avoid infinite loops
	 */
