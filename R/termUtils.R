# Helpers for model hierarchy (argument 'hierarchy') and grouped terms
# (argument 'group') in stepwise()
#
# A candidate is a term label of the formula (e.g. "x1", "x1:x2", "x1:A") or
# a group label, which joins the member terms with "+" (e.g. "x1+x2+x1:x2").
# Group labels contain no spaces because the subset tables separate the terms
# of a model by spaces.
#
# @author Junhui Li

## does a term label (or one variable of it) refer to a factor-like variable
isFactorLike <- function(piece, data) {
	z <- if (piece %in% colnames(data)) data[[piece]] else tryCatch(eval(str2lang(piece), data, parent.frame()), error = function(e) NULL)
	is.factor(z) || is.character(z) || is.logical(z)
}

splitTerm <- function(term) {
	strsplit(term, ":", fixed = TRUE)[[1]]
}

## margins of one term that have to be in the model before the term can enter:
## the terms obtained by dropping one variable, where dropping a numeric
## variable always gives a required margin (otherwise the fit of the term
## depends on the origin of that variable), and dropping a factor gives a
## required margin only in a term without numeric variables (factor x factor
## interactions follow the usual hierarchy; a numeric variable whose factor
## partner is dropped is spanned by the term itself, e.g. x1 by x1:A)
requiredMargins <- function(term, data) {
	pieces <- splitTerm(term)
	if (length(pieces) < 2) return(character(0))
	is_fac <- vapply(pieces, isFactorLike, logical(1), data = data)
	drop_ok <- !is_fac | all(is_fac)
	margins <- vapply(which(drop_ok), function(i) paste(pieces[-i], collapse = ":"), character(1))
	unname(canonicalTerm(unique(margins)))
}

## member terms (canonical) of a term or group label
labelMembers <- function(label, groups) {
	if (!is.null(groups) && label %in% names(groups)) canonicalTerm(groups[[label]]) else canonicalTerm(label)
}

## replace grouped terms of x_name by their group label; returns the new term
## vector and the named list of groups (label -> member terms as in x_name)
applyGroups <- function(x_name, group, include) {
	if (is.null(group) || length(group) == 0) return(list(x_name = x_name, groups = NULL))
	if (is.character(group)) group <- list(group)
	if (!is.list(group) || !all(vapply(group, is.character, logical(1)))) {
		stop("'group' should be a list of character vectors, e.g. list(c('x1', 'x2', 'x1:x2')).")
	}
	canon_x <- canonicalTerm(x_name)
	canon_inc <- if (is.null(include)) character(0) else canonicalTerm(include)
	used <- character(0)
	groups <- list()
	for (g in group) {
		g <- unique(g)
		cg <- canonicalTerm(g)
		if (!all(cg %in% canon_x)) {
			stop("every term in 'group' must be a term of the formula; not found: ", paste(g[!cg %in% canon_x], collapse = ", "))
		}
		if (any(cg %in% used)) {
			stop("a term can belong to only one group: ", paste(g[cg %in% used], collapse = ", "))
		}
		used <- c(used, cg)
		in_inc <- cg %in% canon_inc
		if (any(in_inc) && !all(in_inc)) {
			stop("either all or none of the terms of a group can be in 'include': ", paste(g, collapse = ", "))
		}
		if (all(in_inc) || length(cg) < 2) next
		## member spelling and order as in the formula
		members <- x_name[canon_x %in% cg]
		groups[[paste(members, collapse = "+")]] <- members
	}
	if (length(groups) == 0) return(list(x_name = x_name, groups = NULL))
	new_x <- character(0)
	for (i in seq_along(x_name)) {
		hit <- vapply(groups, function(m) x_name[i] %in% m, logical(1))
		if (!any(hit)) {
			new_x <- c(new_x, x_name[i])
		} else {
			lab <- names(groups)[hit]
			if (x_name[i] == groups[[lab]][1]) new_x <- c(new_x, lab)
		}
	}
	list(x_name = new_x, groups = groups)
}

## everything the selection steps need to know about the terms
buildTermInfo <- function(x_name, include, data, hierarchy, groups) {
	labels <- unique(c(include, x_name))
	members <- lapply(labels, labelMembers, groups = groups)
	names(members) <- labels
	margins <- lapply(labels, function(lab) {
		m <- unique(unlist(lapply(members[[lab]], requiredMargins, data = data)))
		setdiff(m, members[[lab]])
	})
	names(margins) <- labels
	info <- list(hierarchy = hierarchy, groups = groups, members = members, margins = margins)
	if (hierarchy != "none") {
		all_members <- unique(unlist(members))
		missing <- lapply(labels, function(lab) setdiff(margins[[lab]], all_members))
		names(missing) <- labels
		bad <- lengths(missing) > 0
		if (any(bad)) {
			stop("hierarchy = '", hierarchy, "' needs every lower-order term to be in the formula; missing: ",
				paste(sprintf("%s for %s", vapply(missing[bad], paste, character(1), collapse = ", "), labels[bad]), collapse = "; "))
		}
		if (length(include) > 0) {
			inc_members <- unique(unlist(members[include]))
			need <- setdiff(unique(unlist(margins[include])), inc_members)
			if (length(need) > 0) {
				stop("hierarchy = '", hierarchy, "': the lower-order terms of the terms in 'include' must be in 'include' too; add: ", paste(need, collapse = ", "))
			}
		}
	}
	info
}

## candidates that may enter ("add") or leave ("remove") the current model
## without breaking the hierarchy
eligibleCandidates <- function(add_or_remove, x_test, x_in_model, include, term_info) {
	if (is.null(term_info) || term_info$hierarchy == "none" || length(x_test) == 0) return(x_test)
	in_model <- c(include, x_in_model)
	in_members <- unique(unlist(term_info$members[in_model]))
	if (add_or_remove == "add") {
		ok <- vapply(x_test, function(t) all(term_info$margins[[t]] %in% in_members), logical(1))
	} else {
		ok <- vapply(x_test, function(t) {
			others <- setdiff(in_model, t)
			needed <- unique(unlist(term_info$margins[others]))
			!any(term_info$members[[t]] %in% needed)
		}, logical(1))
	}
	x_test[ok]
}

## is a set of terms (one subset model) hierarchical
isHierarchical <- function(terms_in, term_info) {
	if (is.null(term_info) || term_info$hierarchy == "none") return(TRUE)
	in_members <- unique(unlist(term_info$members[terms_in]))
	all(unique(unlist(term_info$margins[terms_in])) %in% in_members)
}

## map the coefficients of a fitted model to the term (or group) labels they
## belong to; 'labels' are the candidate labels of the model
coefTermLabels <- function(fit, coef_names, labels, groups) {
	mm <- tryCatch(model.matrix(fit), error = function(e) NULL)
	if (is.null(mm)) return(coef_names)
	assign <- attr(mm, "assign")
	tl <- attr(terms(fit), "term.labels")
	col_term <- ifelse(assign == 0, "(Intercept)", tl[pmax(assign, 1)])
	names(col_term) <- colnames(mm)
	out <- ifelse(coef_names %in% names(col_term), col_term[coef_names], coef_names)
	canon_out <- canonicalTerm(out)
	for (lab in labels) {
		mem <- labelMembers(lab, groups)
		out[canon_out %in% mem] <- lab
	}
	unname(out)
}
