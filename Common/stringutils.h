#ifndef STRINGUTILS_H
#define STRINGUTILS_H

#include <set>
#include <string>
#include <vector>
#include <sstream>
#include <algorithm>
#include <locale>
#include <cctype>
#include <iostream>
#include "utils.h"

/// This class groups a variety of string related utility functions for use throughout JASP
/// All functions are inline and here to avoid problems through the mixing of MSVC and GCC on Windows. 
/// (Because this code can be used from R-Interface which can only be compiled with RTools and Common with MSVC...)
class stringUtils
{
public:    
	inline static std::string stripRComments(const std::string & rCode, bool stripStrings = false)
	{
		std::stringstream out;

		//Fixes https://github.com/jasp-stats/INTERNAL-jasp/issues/72
		//Gotta do some rudimentary parsing here... A comment starts with # and ends with newline, but if a # is inside a string then it doesn't start a comment...
		//String are started with ' or "

		enum class status { R, Comment, SingleStr, DoubleStr };

		status curStatus = status::R;

		for(size_t r=0; r<rCode.size(); r++)
		{
			bool pushMe = true;

			char kar = rCode[r];

			switch(curStatus)
			{
			case status::R:
				switch(kar)
				{
				case '\'':	
					curStatus	= status::SingleStr;	
					pushMe		= !stripStrings;
					break;
				case '"':	
					curStatus	= status::DoubleStr;	
					pushMe		= !stripStrings;
					break;
				case '#':
					curStatus	= status::Comment;
					pushMe		= false;
					break;
				}
				break;

			case status::Comment:
				if(kar == '\n')	curStatus	= status::R;
				else			pushMe		= false;
				break;

			case status::SingleStr:
				if(kar == '\'' && rCode[r - 1] != '\\')
					curStatus = status::R;
				else if(stripStrings)
					pushMe = false;
				break;

			case status::DoubleStr:
				if(kar == '"' && rCode[r - 1] != '\\')
					curStatus = status::R;
				else if(stripStrings)
					pushMe = false;
				break;
			}

			if(pushMe)
				out << kar;
		}

		return out.str();
	}

	inline static std::vector<std::string> split(const std::string & str, const char sep = ',')
    {
        stringvec			vecString;
        std::string			item;
        std::stringstream	stringStream(str);

		while (std::getline(stringStream, item, sep))
			vecString.push_back(item);

		return vecString;
	}

	inline static std::string join(const stringvec & strs, const std::string & sep = ",")
	{
		std::stringstream strm;

		unsigned char howFarAreWe = 0;
		for(const std::string & str : strs)
			strm << (howFarAreWe++ ? sep : "") << str;

		return strm.str();

	}

	inline static std::string toLower(std::string input)
	{
		std::transform(input.begin(), input.end(), input.begin(), ::tolower);
		return input;
	}

	inline static std::string replaceBy(std::string input, const std::string & replaceThis, const std::string & withThis)
	{
		//std::cout << "replaceBy('" << input << "', '" << replaceThis << "', '" << withThis << "');" << std::endl;

		size_t	oldLen = replaceThis.size(),
				newLen = withThis.size();

		for	(	std::string::size_type curPos = input.find(replaceThis)
			;	curPos + oldLen <= input.size() && curPos != std::string::npos
			;	curPos = input.find(replaceThis, curPos+newLen)
		)
			input.replace(curPos, oldLen, withThis);

		return input;
	}

	///Sanitize a string that will be interpolated into the results page as HTML.
	///
	///Content arriving here is user data (column names, factor levels, option values
	///echoed in error messages) mixed with intentional inline markup from the analysis.
	///Everything that looks like a tag but is not whitelisted is removed: executable or
	///hostile containers (script, style, iframe, ...) lose their content as well, any
	///other unknown tag is unwrapped so its text survives. Whitelisted tags pass through
	///with their attributes stripped - the results page builds its own trusted,
	///attribute-carrying markup (number-formatting spans/sups, the η²ₚ construction)
	///after this point, so nothing of that needs to be allowed here.
	///
	///Bare "<" (as in "a < b") is left alone - HTML5 renders a '<' not followed by a
	///letter as literal text - and entities like "&nbsp;" coming from R are untouched:
	///they are text, not tags. Tags are compared case-insensitively.
	inline static std::string sanitizeResultsHtmlFragment(std::string input)
	{
		static const std::set<std::string> allowedTags = { "sub", "sup", "small", "b", "i", "em", "strong", "u", "br", "span" };
		static const std::set<std::string> droppedWithContent = { "script", "style", "iframe", "object", "embed", "applet", "template", "noscript", "svg", "math" };

		const auto lower = [](std::string s)
		{
			std::transform(s.begin(), s.end(), s.begin(), [](unsigned char c) { return std::tolower(c); });
			return s;
		};

		std::string out;
		out.reserve(input.size());

		size_t pos = 0;
		while (pos < input.size())
		{
			const size_t tagStart = input.find('<', pos);

			if (tagStart == std::string::npos)
			{
				out.append(input, pos, std::string::npos); //pure text to the end
				break;
			}

			out.append(input, pos, tagStart - pos); //text before the tag, verbatim

			const size_t tagEnd = input.find('>', tagStart);

			if (tagEnd == std::string::npos) //no '>' anymore: the '<' can only be literal text
			{
				out += "&lt;";
				pos = tagStart + 1;
				continue;
			}

			std::string tag = lower(input.substr(tagStart + 1, tagEnd - tagStart - 1));

			const bool closing = !tag.empty() && tag.front() == '/';
			if (closing)
				tag.erase(0, 1);

			//HTML5: a '<' not followed by a letter (or '/' for a closer) is literal text,
			//not a tag - "a < b > c" must survive intact. Comments/doctype ('!') and
			//processing instructions ('?') have no business in results content and render
			//literally as well.
			if (tag.empty() || (!std::isalpha(static_cast<unsigned char>(tag.front())) && tag.front() != '/'))
			{
				out += "&lt;";
				pos = tagStart + 1;
				continue;
			}

			//name = tag up to the first separator (attributes and the self-closing '/' stripped)
			const size_t separator = tag.find_first_of(" \t\n\r/");
			const std::string name = separator == std::string::npos ? tag : tag.substr(0, separator);

			if (droppedWithContent.count(name))
			{
				if (!closing)
				{
					//Drop the element *with* its content: skip to after its closing tag
					//(nesting of these is pathological and not supported here). A script
					//body must never become visible text either.
					const std::string closePrefix = "/" + name;
					size_t searchPos = tagEnd + 1;

					while (true)
					{
						const size_t closeStart = input.find('<', searchPos);
						if (closeStart == std::string::npos) { pos = input.size(); break; } //never closed: drop the rest

						const size_t closeEnd = input.find('>', closeStart);
						if (closeEnd == std::string::npos) { pos = input.size(); break; }

						if (lower(input.substr(closeStart + 1, closePrefix.size())) == closePrefix)
						{
							pos = closeEnd + 1;
							break;
						}

						searchPos = closeStart + 1;
					}
				}
				else
					pos = tagEnd + 1; //stray closing tag: drop it

				continue;
			}

			if (allowedTags.count(name))
				out += closing ? "</" + name + ">" : "<" + name + ">"; //whitelisted: bare, attributes stripped
			//else: unknown tag - unwrap (drop the token, keep whatever text follows)

			pos = tagEnd + 1;
		}

		return out;
	}

	inline static std::string escapeHtmlStuff(std::string input, bool doSquareBrackets = false)
	{
		input		= replaceBy(input,	"&", 				"&amp;"	);
		input		= replaceBy(input,	"\"",				"&quot;");
		input		= replaceBy(input,	"<", 				"&lt;"	);
		input		= replaceBy(input,	">", 				"&gt;"	);
		input		= replaceBy(input,	"&lt;sub&gt;",		"<sub>"	);
		input		= replaceBy(input,	"&lt;/sub&gt;",		"</sub>");
		input		= replaceBy(input,	"&lt;sup&gt;",		"<sup>"	);
		input		= replaceBy(input,	"&lt;/sup&gt;",		"</sup>");
		input		= replaceBy(input,	"&lt;b&gt;",		"<b>"	);
		input		= replaceBy(input,	"&lt;/b&gt;",		"</b>"	);
		input		= replaceBy(input,	"&lt;i&gt;",		"<i>"	);
		input		= replaceBy(input,	"&lt;/i&gt;",		"</i>"	);
		
		if(doSquareBrackets)
		{
			input	= replaceBy(input,	"[", 				"&#x5B;"	);
			input	= replaceBy(input,	"]", 				"&#x5D;"	);
		}

		return input;
	}

	inline static std::string stripNonAlphaNum(std::string input)
	{
		//std::remove_if makes sure all non-ascii chars are removed from your vector, but it does not change the length of the vector. That's why we erase the remaining part of the vector afterwards.
		input.erase(std::remove_if(input.begin(), input.end(), [](unsigned char x)
		{
	#ifdef _WIN32
			return !std::isalnum(x, std::locale());
	#else
			return !std::isalnum(x);
	#endif

		}), input.end());

		return input;
	}

	// Blatantly taken from https://stackoverflow.com/a/217605

	// trim from start (in place)
	static inline std::string ltrim(std::string &s) {
		s.erase(s.begin(), std::find_if(s.begin(), s.end(), [](unsigned char ch) {
			return !std::isspace(ch);	// see:https://en.cppreference.com/w/cpp/string/byte/isspace
		}));
		return s;
	}

	// trim from end (in place)
	static inline std::string rtrim(std::string &s) {
		s.erase(std::find_if(s.rbegin(), s.rend(), [](unsigned char ch) {
			return !std::isspace(ch);
		}).base(), s.end());
		return s;
	}

	// trim from both ends (in place)
	static inline std::string trim(std::string &s) {
		ltrim(s);
		rtrim(s);
		return s;
	}
	
	static inline std::string trimAndRemoveEscapes(std::string s) {
		ltrim(s);
		rtrim(s);
		return replaceBy(s, "\n", " ");
	}

	// trim from start (copying)
	static inline std::string ltrim_copy(std::string s) {
		ltrim(s);
		return s;
	}

	// trim from end (copying)
	static inline std::string rtrim_copy(std::string s) {
		rtrim(s);
		return s;
	}

	static inline bool startsWith(const std::string & line, const std::string & startsWithThis)
	{
		return line.size() >= startsWithThis.size() && line.substr(0, startsWithThis.size()) == startsWithThis;
	}
	
	static inline bool endsWith(const std::string & line, const std::string & endsWithThis)
	{
		return line.size() >= endsWithThis.size() && line.substr(line.size() - endsWithThis.size()) == endsWithThis;
	}

	static inline bool escapeValue(std::string &value)
	{
		bool useQuotes = false;
		std::size_t found = value.find(",");
		if (found != std::string::npos)
			useQuotes = true;

		if (value.find_first_of(" \n\r\t\v\f") == 0)
			useQuotes = true;


		if (value.find_last_of(" \n\r\t\v\f") == value.length() - 1)
			useQuotes = true;

		size_t p = value.find("\"");
		while (p != std::string::npos)
		{
			value.insert(p, "\"");
			p = value.find("\"", p + 2);
			useQuotes = true;
		}

		return useQuotes;
	}
	
	// Counts "first bytes" and thus hopefully code points, adapted from https://stackoverflow.com/a/4063229
	static inline uint64_t approximateVisualLength(const std::string & in)
	{
		uint64_t len = 0;
		for(const char kar : in)
			len += (kar & 0xc0) != 0x80;
		return len;
	}

private:
	stringUtils();
};

#endif // STRINGUTILS_H
