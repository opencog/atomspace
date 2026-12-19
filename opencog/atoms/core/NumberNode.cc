/*
 * opencog/atoms/core/NumberNode.cc
 *
 * Copyright (C) 2015 Linas Vepstas
 * SPDX-License-Identifier: AGPL-3.0-or-later
 */

#include <sstream>

#include <opencog/util/exceptions.h>
#include <opencog/util/oc_assert.h>

#include <opencog/atoms/value/FloatValue.h>
#include "NumberNode.h"

using namespace opencog;

/// Convert vector to json-format string
/// Why json? I dunno.
std::string NumberNode::vector_to_json(const std::vector<double>& vec)
{
	std::stringstream ss;
	ss << "[";
	for (double v: vec) ss << double_to_string(v) << ", ";
	ss << "]";
	return ss.str();
}

std::string NumberNode::vector_to_plain(const std::vector<double>& vec)
{
	std::stringstream ss;
	for (double v: vec) ss << double_to_string(v) << " ";

	// Drop the trailing blank.
	size_t len = ss.str().size();
	return ss.str().substr(0, len-1);
}

// Parse one numeric token. The whole token must be consumed by the
// number parser: std::stod() ignores trailing garbage silently,
// which would otherwise turn "0.1abc" into 0.1 without a word.
// std::stod also reports bad input with cryptic standard exceptions
// (what() == "stod"), for both non-numeric and out-of-range tokens;
// turn them into a readable error naming the offending token.
static double chk_number(const std::string& sub)
{
	size_t consumed = 0;
	double val = 0.0;
	try
	{
		val = std::stod(sub, &consumed);
	}
	catch (const std::exception&)
	{
		throw RuntimeException(TRACE_INFO,
			"Bad NumberNode: invalid number \"%s\"",
			sub.c_str());
	}
	if (consumed != sub.size())
		throw RuntimeException(TRACE_INFO,
			"Bad NumberNode: invalid number \"%s\"",
			sub.c_str());
	return val;
}

// Parse one token of a NumberNode string: a leading 't'/'f' selects
// a bool, everything else is a number.
static double chk_token(const std::string& sub)
{
	if ('f' == sub[0] or 'F' == sub[0]) return 0.0;
	if ('t' == sub[0] or 'T' == sub[0]) return 1.0;
	return chk_number(sub);
}

/// Support multiple formats:
///   plain)   "0.1 0.2 0.3"
///   bool)    "t f t f f" or "true false true"
///   csv)     "0.1, 0.2, 0.3"
///   tsv)     "0.1\t0.2\t0.3"
///   crlf)    "0.1\r\n0.2\r\n0.3"
///   scheme)  "#(0.1 0.2 0.3)"
///   json)    "[0.1, 0.2, 0.3]"
/// Why multiple formats? I dunno. Seems like a reasonable thing to do.
std::vector<double> NumberNode::to_vector(const std::string& str)
{
	std::vector<double> vec;

	// Peel off a scheme/json wrapper, if present, so that the closing
	// bracket does not end up glued to the last token. The bracket used
	// to be silently ignored by std::stod's leniency, which also
	// silently ignored genuine trailing garbage.
	std::string body = str;
	size_t sz = body.size();
	if (3 <= sz and '#' == body[0] and '(' == body[1] and ')' == body[sz-1])
		body = body.substr(2, sz - 3);
	else if (2 <= sz and '[' == body[0] and ']' == body[sz-1])
		body = body.substr(1, sz - 2);

	size_t pos = 0;
	size_t in = 0;

	// First condition in the loop will trim str.
	// NOTE: \r and \n are delimiters too. CRLF-separated values
	// (e.g. from a Windows CSV/TSV file) must split on both: parsed
	// as a single token, std::stod silently drops everything after
	// the first number.
	while ((in = body.find_first_not_of(", \t\r\n", in)) != std::string::npos
	       and (pos = body.find_first_of(", \t\r\n", in)) != std::string::npos)
	{
		vec.emplace_back(chk_token(body.substr(in, pos - in)));
		in = pos + 1;
	}
	if (in != std::string::npos)
	{
		// The final token may carry trailing blanks.
		std::string sub(body.substr(in));
		size_t end = sub.find_last_not_of(" \t\r\n");
		if (std::string::npos != end) sub.erase(end + 1);
		vec.emplace_back(chk_token(sub));
	}
	return vec;
}

// An empty NumberNode has no value, and get_value() reads _value[0]
// out of bounds. Reject an empty value in every constructor, the
// same way the other bad-NumberNode faults are rejected.
static void chk_non_empty(const std::vector<double>& vals)
{
	if (vals.empty())
		throw RuntimeException(TRACE_INFO,
			"Bad NumberNode constructor, expecting a non-empty value!");
}

// ============================================================
// Constructors

NumberNode::NumberNode(Type t, std::string&& s)
	: Node(t, std::string()), _value(to_vector(s))
{
	// Convert to number and back to string to avoid miscompares.
	// Note: Node is constructed with an empty name; the body below
	// replaces _name with the normalized vector_to_plain() form, so
	// no copy of the input string is needed.
	chk_non_empty(_value);
	_name = vector_to_plain(_value);

	OC_ASSERT(nameserver().isA(_type, NUMBER_NODE),
		"Bad NumberNode constructor!");
}

NumberNode::NumberNode(std::string&& s)
	: Node(NUMBER_NODE, std::string()), _value(to_vector(s))
{
	chk_non_empty(_value);
	_name = vector_to_plain(_value);
}

NumberNode::NumberNode(const std::vector<double>& vec)
	: Node(NUMBER_NODE, "")
{
	_value = vec;
	chk_non_empty(_value);
	_name = vector_to_plain(_value);
}

NumberNode::NumberNode(std::vector<double>&& vec)
	: Node(NUMBER_NODE, ""), _value(std::move(vec))
{
	chk_non_empty(_value);
	_name = vector_to_plain(_value);
}

NumberNode::NumberNode(const FloatValuePtr& fv)
	: Node(NUMBER_NODE, "")
{
	_value = fv->value();
	chk_non_empty(_value);
	_name = vector_to_plain(_value);
}

NumberNode::NumberNode(const ValuePtr& vp)
	: Node(NUMBER_NODE, "")
{
	if (nameserver().isA(vp->get_type(), NUMBER_NODE))
	{
		NumberNodePtr fv = NumberNodeCast(vp);
		_value = fv->value();
		chk_non_empty(_value);
		_name = vector_to_plain(_value);
		return;
	}
	if (nameserver().isA(vp->get_type(), FLOAT_VALUE))
	{
		FloatValuePtr fv = FloatValueCast(vp);
		_value = fv->value();
		chk_non_empty(_value);
		_name = vector_to_plain(_value);
		return;
	}
	throw RuntimeException(TRACE_INFO,
		"Bad NumberNode constructor, expecting FloatValue!");
}

// ============================================================

/// Scalar addition
ValuePtr opencog::plus(double f, const ValuePtr& vj, bool silent)
{
	Type vjtype = vj->get_type();

	// Are they numbers? If so, perform vector (pointwise) addition.
	if (NUMBER_NODE == vjtype)
		return plus(f, NumberNodeCast(vj));

	if (nameserver().isA(vjtype, FLOAT_VALUE))
		return plus(f, FloatValueCast(vj));

	if (silent) throw SilentException();

	throw RuntimeException(TRACE_INFO,
		"Expecting NumberNode or FloatValue!");
}

/// Scalar subtraction
ValuePtr opencog::minus(double f, const ValuePtr& vj, bool silent)
{
	Type vjtype = vj->get_type();

	// Are they numbers? If so, perform vector (pointwise) subtraction.
	if (NUMBER_NODE == vjtype)
		return minus(f, NumberNodeCast(vj));

	if (nameserver().isA(vjtype, FLOAT_VALUE))
		return minus(f, FloatValueCast(vj));

	if (silent) throw SilentException();

	throw RuntimeException(TRACE_INFO,
		"Expecting NumberNode or FloatValue!");
}

/// Scalar multiplication
ValuePtr opencog::times(double f, const ValuePtr& vj, bool silent)
{
	Type vjtype = vj->get_type();

	// Are they numbers? If so, perform vector (pointwise) multiplication.
	if (NUMBER_NODE == vjtype)
		return times(f, NumberNodeCast(vj));

	if (nameserver().isA(vjtype, FLOAT_VALUE))
		return times(f, FloatValueCast(vj));

	if (silent) throw SilentException();

	throw RuntimeException(TRACE_INFO,
		"Expecting NumberNode or FloatValue!");
}

/// Scalar division
ValuePtr opencog::divide(double f, const ValuePtr& vj, bool silent)
{
	Type vjtype = vj->get_type();

	// Are they numbers? If so, perform vector (pointwise) division.
	if (NUMBER_NODE == vjtype)
		return divide(f, NumberNodeCast(vj));

	if (nameserver().isA(vjtype, FLOAT_VALUE))
		return divide(f, FloatValueCast(vj));

	if (silent) throw SilentException();

	throw RuntimeException(TRACE_INFO,
		"Expecting NumberNode or FloatValue!");
}

// ============================================================

/// Vector (point-wise) addition
ValuePtr opencog::plus(const ValuePtr& vi, const ValuePtr& vj, bool silent)
{
	Type vitype = vi->get_type();
	Type vjtype = vj->get_type();

	// Are they numbers? If so, perform vector (pointwise) addition.
	if (NUMBER_NODE == vitype and NUMBER_NODE == vjtype)
		return plus(NumberNodeCast(vi), NumberNodeCast(vj));

	if (NUMBER_NODE == vitype and nameserver().isA(vjtype, FLOAT_VALUE))
	{
		NumberNodePtr nn(NumberNodeCast(vi));
		if (1 == nn->size())
			return plus(nn->get_value(), FloatValueCast(vj));
		return plus(nn, FloatValueCast(vj));
	}

	if (nameserver().isA(vitype, FLOAT_VALUE) and NUMBER_NODE == vjtype)
	{
		NumberNodePtr nn(NumberNodeCast(vj));
		if (1 == nn->size())
			return plus(nn->get_value(), FloatValueCast(vi));
		return plus(nn, FloatValueCast(vi));
	}

	if (nameserver().isA(vitype, FLOAT_VALUE) and
		 nameserver().isA(vjtype, FLOAT_VALUE))
		return plus(FloatValueCast(vi), FloatValueCast(vj));

	if (silent) throw SilentException();

	throw RuntimeException(TRACE_INFO,
		"Expecting NumberNode or FloatValue!");
}

/// Vector (point-wise) subtraction
ValuePtr opencog::minus(const ValuePtr& vi, const ValuePtr& vj, bool silent)
{
	Type vitype = vi->get_type();
	Type vjtype = vj->get_type();

	// Are they numbers? If so, perform vector (pointwise) subtraction.
	if (NUMBER_NODE == vitype and NUMBER_NODE == vjtype)
		return minus(NumberNodeCast(vi), NumberNodeCast(vj));

	if (NUMBER_NODE == vitype and nameserver().isA(vjtype, FLOAT_VALUE))
	{
		NumberNodePtr nn(NumberNodeCast(vi));
		if (1 == nn->size())
			return minus(nn->get_value(), FloatValueCast(vj));
		return minus(nn, FloatValueCast(vj));
	}

	if (nameserver().isA(vitype, FLOAT_VALUE) and NUMBER_NODE == vjtype)
	{
		NumberNodePtr nn(NumberNodeCast(vj));
		if (1 == nn->size())
			return minus(FloatValueCast(vi), nn->get_value());
		return minus(FloatValueCast(vi), nn);
	}

	if (nameserver().isA(vitype, FLOAT_VALUE) and
		 nameserver().isA(vjtype, FLOAT_VALUE))
		return minus(FloatValueCast(vi), FloatValueCast(vj));

	if (silent) throw SilentException();

	throw RuntimeException(TRACE_INFO,
		"Expecting NumberNode or FloatValue!");
}

ValuePtr opencog::times(const ValuePtr& vi, const ValuePtr& vj, bool silent)
{
	Type vitype = vi->get_type();
	Type vjtype = vj->get_type();

	// Are they numbers? If so, perform vector (pointwise) multiplication.
	if (NUMBER_NODE == vitype and NUMBER_NODE == vjtype)
		return times(NumberNodeCast(vi), NumberNodeCast(vj));

	if (NUMBER_NODE == vitype and nameserver().isA(vjtype, FLOAT_VALUE))
		return times(NumberNodeCast(vi), FloatValueCast(vj));

	if (nameserver().isA(vitype, FLOAT_VALUE) and NUMBER_NODE == vjtype)
		return times(FloatValueCast(vi), NumberNodeCast(vj));

	if (nameserver().isA(vitype, FLOAT_VALUE) and
		 nameserver().isA(vjtype, FLOAT_VALUE))
		return times(FloatValueCast(vi), FloatValueCast(vj));

	if (silent) throw SilentException();

	throw RuntimeException(TRACE_INFO,
		"Expecting NumberNode or FloatValue!");
}

ValuePtr opencog::divide(const ValuePtr& vi, const ValuePtr& vj, bool silent)
{
	Type vitype = vi->get_type();
	Type vjtype = vj->get_type();

	// Are they numbers? If so, perform vector (pointwise) division.
	if (NUMBER_NODE == vitype and NUMBER_NODE == vjtype)
		return divide(NumberNodeCast(vi), NumberNodeCast(vj));

	if (NUMBER_NODE == vitype and nameserver().isA(vjtype, FLOAT_VALUE))
		return divide(NumberNodeCast(vi), FloatValueCast(vj));

	if (nameserver().isA(vitype, FLOAT_VALUE) and NUMBER_NODE == vjtype)
		return divide(FloatValueCast(vi), NumberNodeCast(vj));

	if (nameserver().isA(vitype, FLOAT_VALUE) and
		 nameserver().isA(vjtype, FLOAT_VALUE))
		return divide(FloatValueCast(vi), FloatValueCast(vj));

	if (silent) throw SilentException();

	throw RuntimeException(TRACE_INFO,
		"Expecting NumberNode or FloatValue!");
}

// ============================================================

DEFINE_NODE_FACTORY(NumberNode, NUMBER_NODE)
