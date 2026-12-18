#ifndef FILTEREXCEPTION_H
#define FILTEREXCEPTION_H

#include <stdexcept>

///New exception to give feedback about possibly failing filters and such
class filterException : public std::logic_error
{
public:
	filterException(const std::string & what_arg)	: std::logic_error(what_arg) {}
	filterException(const char * what_arg)			: std::logic_error(what_arg) {}
};

#endif // FILTEREXCEPTION_H
