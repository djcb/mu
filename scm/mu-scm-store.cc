/*
** Copyright (C) 2025-2026 Dirk-Jan C. Binnema <djcb@djcbsoftware.nl>
**
** This program is free software; you can redistribute it and/or modify it
** under the terms of the GNU General Public License as published by the
** Free Software Foundation; either version 3, or (at your option) any
** later version.
**
** This program is distributed in the hope that it will be useful,
** but WITHOUT ANY WARRANTY; without even the implied warranty of
** MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
** GNU General Public License for more details.
**
** You should have received a copy of the GNU General Public License
** along with this program; if not, write to the Free Software Foundation,
** Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301, USA.
**
*/

#include "mu-scm-types.hh"

#include <ranges>
#include <vector>

using namespace Mu;
using namespace Mu::Scm;

// types
namespace {
static SCM store_type;
static SCM default_store;
static bool initialized;
}

static const Store&
to_store(SCM scm, const char *func, int pos)
{
	if (!SCM_IS_A_P(scm, store_type))
		throw ScmError{ScmError::Id::WrongType, func, pos, scm, "store"};

	return *reinterpret_cast<Store*>(scm_foreign_object_ref(scm, 0));
}

static SCM
subr_cc_store_alist(SCM store_scm)
{
	return guarded_subr([&]()->SCM {
		constexpr auto func{"cc-store-alist"};

		SCM alist{SCM_EOL};
		const auto& conf{to_store(store_scm, func, 1).config()};

		using MuConfig = Mu::Config;
		using Type = MuConfig::Type;

		for (const auto& prop: Mu::Config::properties) {

			// don't expose internal/system values
			if (any_of(prop.flags & (MuConfig::Flags::Internal|MuConfig::Flags::System)))
				continue;

			const auto str{conf.as_display_string(prop)};
			const auto name{make_symbol(mu_format("{}{}", prop.name,
							      prop.type == Type::Boolean ? "?" : ""))};
			const auto val = std::invoke([&]() {
				switch (prop.type) {
				case Type::Number:
					return to_scm(MuConfig::decode<Type::Number>(str));
				case Type::Boolean:
					return to_scm(MuConfig::decode<Type::Boolean>(str));
				case Type::Timestamp:
					return to_scm(MuConfig::decode<Type::Timestamp>(str));
				case Type::Path:
					return to_scm(MuConfig::decode<Type::Path>(str));
				case Type::String:
					return to_scm(MuConfig::decode<Type::String>(str));
				case Type::StringList:
					return to_scm(MuConfig::decode<Type::StringList>(str));
				default:
					throw ScmError{func, "unsupported property type"};
				}
			});

			alist = scm_acons(name, val, alist);
		}

		return scm_reverse_x(alist, SCM_EOL);
	});
}

static SCM
subr_cc_store_mcount(SCM store_scm)
{
	return guarded_subr([&]()->SCM {
		return to_scm(to_store(store_scm, "cc-store-mcount", 1).size());
	});
}

static SCM
subr_cc_store_cfind(SCM store_scm, SCM pattern_scm, SCM personal_scm, SCM after_scm, SCM max_results_scm)
{
	return guarded_subr([&]()->SCM {

		constexpr auto func{"cc-store-cfind"};

		const auto pattern{from_scm<std::string>(pattern_scm, func, 2)};
		const auto personal{from_scm<bool>(personal_scm, func, 3)};
		const auto after{from_scm_with_default(after_scm, int64_t{0}, func, 4)};
		// 0 means "unlimited"
		const auto maxnum{from_scm_with_default(max_results_scm, size_t{0}, func, 5)};

		// collect the contacts first, and only then convert them; so we
		// don't call into Guile (which may exit non-locally) from the
		// callback.
		std::vector<Contact> contacts;
		const auto res = to_store(store_scm, func, 1).contacts_cache().for_each(
			[&](const auto& contact)->bool {
				contacts.emplace_back(contact);
				return true;
			}, pattern, personal, after, maxnum);
		if (!res)
			throw ScmError{ScmError::Id::WrongArg, func, 2, pattern_scm, "pattern"};

		SCM contacts_scm{SCM_EOL};
		for (const auto& contact: contacts | std::views::reverse)
			contacts_scm = scm_cons(to_scm(contact), contacts_scm);

		return contacts_scm;
	});
}

static Field::Id
to_sort_field_id(SCM field, const char *func, int pos)
{
	if (scm_is_false(field))
		return Field::Id::Date;

	const auto sym{from_scm<std::string>(scm_symbol_to_string(field), func, pos)};
	if (const auto field_opt{field_from_name(sym)};
	    !field_opt || !field_opt->is_sortable())
		throw ScmError{ScmError::Id::WrongArg, func, pos, field, "sort-field"};
	else
		return field_opt->id;
}

static SCM
subr_cc_store_mfind(SCM store_scm, SCM query_scm, SCM related_scm, SCM skip_dups_scm,
	  SCM sort_field_scm, SCM reverse_scm, SCM max_results_scm)
{
	return guarded_subr([&]()->SCM {

		constexpr auto func{"cc-store-mfind"};

		const auto& store{to_store(store_scm, func, 1)};
		const auto query{from_scm<std::string>(query_scm, func, 2)};
		const auto related(from_scm<bool>(related_scm, func, 3));
		const auto skip_dups(from_scm<bool>(skip_dups_scm, func, 4));

		if (!scm_is_false(sort_field_scm) && !scm_is_symbol(sort_field_scm))
			throw ScmError{ScmError::Id::WrongType, func, 5, sort_field_scm,
				"#f or sort-field-symbol"};

		const auto sort_field_id = to_sort_field_id(sort_field_scm, func, 5);
		const auto reverse(from_scm<bool>(reverse_scm, func, 6));

		// 0 means "unlimited"
		const auto maxnum{from_scm_with_default(max_results_scm, size_t{0}, func, 7)};

		const QueryFlags qflags = QueryFlags::SkipUnreadable |
			(skip_dups ? QueryFlags::SkipDuplicates : QueryFlags::None) |
			(related ? QueryFlags::IncludeRelated: QueryFlags::None ) |
			(reverse ? QueryFlags::Descending : QueryFlags::None);

		// collect the plists while holding the lock, but do not call
		// into Guile until we've released it (and the query results);
		// Guile may exit non-locally (e.g., on a decoding error),
		// which would skip the unlocking and the destructors.
		std::vector<std::string> plists;
		{
			std::lock_guard lock{store.lock()};
			const auto qres{store.run_query(query, sort_field_id, qflags, maxnum)};
			if (!qres)
				throw ScmError{ScmError::Id::WrongArg, func, 2, query_scm, "query"};

			plists.reserve(qres->size());
			for (auto it{qres->begin()}; it != qres->end(); ++it) {
				const auto doc{it.document()};
				if (!doc)
					continue; // e.g., removed since the query ran
				if (auto plist{doc->get_data()}; !plist.empty())
					plists.emplace_back(std::move(plist));
			}
		}

		// cons in reverse order, so the list is in the right order.
		SCM msgs{SCM_EOL};
		for (const auto& plist: plists | std::views::reverse)
			msgs = scm_cons(to_scm(plist), msgs);

		return msgs;
	});
}

static SCM
subr_cc_store_is_personal(SCM store_scm, SCM address_scm)
{
	return guarded_subr([&]()->SCM {

		constexpr auto func{"cc-store-is-personal"};
		const auto& store{to_store(store_scm, func, 1)};
		const auto& address{from_scm<std::string>(address_scm, func, 2)};

		return to_scm(store.contacts_cache().is_personal(address));
	});
}


static SCM
subr_cc_store_all_labels(SCM store_scm)
{
	return guarded_subr([&]()->SCM {

		constexpr auto func{"cc-store-all-labels"};
		const auto& store{to_store(store_scm, func, 1)};

		const auto label_map{store.label_map()};

		SCM labels{SCM_EOL};
		for (const auto& [label, _n]: label_map)
			labels = scm_cons(to_scm(label), labels);

		return scm_reverse_x(labels, SCM_EOL);
	});
}


static void
init_subrs()
{
#pragma GCC diagnostic push
#pragma GCC diagnostic ignored "-Wcast-function-type"
	scm_c_define_gsubr("cc-store-mfind", 7/*req*/, 0/*opt*/, 0/*rst*/,
			   reinterpret_cast<scm_t_subr>(subr_cc_store_mfind));
	scm_c_define_gsubr("cc-store-mcount", 1/*req*/, 0/*opt*/, 0/*rst*/,
			   reinterpret_cast<scm_t_subr>(subr_cc_store_mcount));
	scm_c_define_gsubr("cc-store-cfind", 5/*req*/, 0/*opt*/, 0/*rst*/,
			   reinterpret_cast<scm_t_subr>(subr_cc_store_cfind));
	scm_c_define_gsubr("cc-store-alist", 1/*req*/, 0/*opt*/, 0/*rst*/,
			   reinterpret_cast<scm_t_subr>(subr_cc_store_alist));
	scm_c_define_gsubr("cc-store-is-personal", 2/*req*/, 0/*opt*/, 0/*rst*/,
			   reinterpret_cast<scm_t_subr>(subr_cc_store_is_personal));
	scm_c_define_gsubr("cc-store-all-labels", 1/*req*/, 0/*opt*/, 0/*rst*/,
			   reinterpret_cast<scm_t_subr>(subr_cc_store_all_labels));
#pragma GCC diagnostic pop
}

void
Mu::Scm::init_store(const Store& store)
{
	if (initialized)
		return;

	store_type = scm_make_foreign_object_type(
		make_symbol("store"),
		scm_list_1(make_symbol("data")),
		{});// no finalizer

	default_store = scm_make_foreign_object_1(
		store_type, const_cast<Store*>(&store));
	scm_c_define("%cc-default-store", default_store);

	init_subrs();

	initialized = true;
}

SCM
Mu::Scm::to_scm(const Contact& contact)
{
	static SCM email{make_symbol("email")};
	static SCM name{make_symbol("name")};

	SCM alist = scm_acons(email, to_scm(contact.email), SCM_EOL);
	if (!contact.name.empty())
		alist = scm_acons(name, to_scm(contact.name), alist);

	return alist;
}
