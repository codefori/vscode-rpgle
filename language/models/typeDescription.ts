import Declaration from "./declaration";

/** Keywords that define the data type of a field */
const DATA_TYPES = [
	`CHAR`, `VARCHAR`, `GRAPH`, `VARGRAPH`, `UCS2`, `VARUCS2`,
	`INT`, `UNS`, `PACKED`, `ZONED`, `BINDEC`, `FLOAT`,
	`IND`, `DATE`, `TIME`, `TIMESTAMP`, `POINTER`, `OBJECT`,
];

/** Data types whose length can be adjusted with LIKE(name : +n) */
const ADJUSTABLE_TYPES = [`CHAR`, `VARCHAR`, `GRAPH`, `VARGRAPH`, `UCS2`, `VARUCS2`, `PACKED`, `ZONED`, `BINDEC`];

/** How far LIKE/LIKEDS chains are followed, to stop on circular definitions */
const MAX_DEPTH = 10;

export interface TypeDescription {
	/** The data type after following LIKE, e.g. `char(10)` */
	type?: string;
	/** The definitions followed through LIKE to find the data type, in order */
	via: Declaration[];
	/** For LIKEDS/LIKEREC: the structure or record format it is based on */
	structure?: Declaration;
	/** The file the field (or the LIKEREC record format) belongs to */
	file?: Declaration;
	/** The record format the field (or the LIKEREC structure) comes from */
	recordFormat?: Declaration;
}

/**
 * Finds a definition by name. Qualified names (`ds.field`) are resolved through the subfields.
 */
function findQualified(name: string, lookup: (name: string) => Declaration | undefined): Declaration | undefined {
	const [first, ...rest] = name.split(`.`).map(part => part.trim());
	let current = lookup(first);

	for (const part of rest) {
		current = current?.subItems.find(sub => sub.name.toUpperCase() === part.toUpperCase());
	}

	return current;
}

/** Splits a keyword value like `name : +2` or `fmt : *KEY` in its parts */
function keywordParts(value: string | boolean | undefined): string[] {
	return typeof value === `string` ? value.split(`:`).map(part => part.trim()) : [];
}

/** Returns the data type keyword of `def`, e.g. `char(10)` */
function dataType(def: Declaration, adjustment = 0): string | undefined {
	const key = Object.keys(def.keyword).find(keyword => DATA_TYPES.includes(keyword.toUpperCase()));
	if (!key) return;

	const value = def.keyword[key];
	if (typeof value !== `string`) {
		return key.toLowerCase();
	}

	let parameters = value;
	if (adjustment !== 0 && ADJUSTABLE_TYPES.includes(key.toUpperCase())) {
		const [length, ...others] = value.split(`:`);
		if (/^\s*\d+\s*$/.test(length)) {
			parameters = [Number(length) + adjustment, ...others].join(`:`);
		}
	}

	return `${key.toLowerCase()}(${parameters})`;
}

/** Finds the file and record format containing `field`, or the record format named `name` */
function findInFiles(files: Declaration[], match: (recordFormat: Declaration) => boolean) {
	for (const file of files) {
		const recordFormat = file.subItems.find(match);
		if (recordFormat) {
			return { file, recordFormat };
		}
	}
}

/**
 * Describes the data type of a definition, following LIKE, LIKEDS and LIKEREC
 * to the definitions they are based on.
 * @param def The definition to describe
 * @param lookup Finds a definition by name, in the scope where `def` is declared
 * @param files The files whose record formats can be referenced
 */
export function describeType(def: Declaration, lookup: (name: string) => Declaration | undefined, files: Declaration[] = []): TypeDescription {
	const description: TypeDescription = { via: [] };
	let current = def;
	let adjustment = 0;

	for (let depth = 0; depth < MAX_DEPTH; depth++) {
		const keywords = current.keyword;

		// LIKE of a data structure is a character field as long as the structure
		if (current !== def && current.type === `struct`) break;

		if (keywords[`LIKEREC`]) {
			const [recordName] = keywordParts(keywords[`LIKEREC`]);
			const found = findInFiles(files, recordFormat => recordFormat.name.toUpperCase() === recordName?.toUpperCase());
			if (found) {
				description.structure = found.recordFormat;
				description.file = found.file;
				description.recordFormat = found.recordFormat;
			}
			break;
		}

		if (keywords[`LIKEDS`]) {
			const [structureName] = keywordParts(keywords[`LIKEDS`]);
			description.structure = structureName ? findQualified(structureName, lookup) : undefined;
			break;
		}

		const type = dataType(current, adjustment);
		if (type) {
			description.type = type;
			break;
		}

		const [likeName, likeAdjustment] = keywordParts(keywords[`LIKE`]);
		if (!likeName) break;

		const next = findQualified(likeName, lookup);
		if (!next || next === current || description.via.includes(next)) break;

		if (likeAdjustment && /^[+-]\s*\d+$/.test(likeAdjustment)) {
			adjustment += Number(likeAdjustment.replace(/\s/g, ``));
		}

		description.via.push(next);
		current = next;
	}

	// A field of a file, possibly reached through LIKE
	if (!description.file) {
		for (const field of [def, ...description.via]) {
			const found = findInFiles(files, recordFormat => recordFormat.subItems.includes(field));
			if (found) {
				description.file = found.file;
				description.recordFormat = found.recordFormat;
				break;
			}
		}
	}

	return description;
}
