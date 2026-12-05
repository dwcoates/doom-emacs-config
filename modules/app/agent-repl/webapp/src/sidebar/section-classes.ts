/**
 * The classes the rail's four sections are drawn with.
 *
 * A LEAF MODULE, importing nothing, because modules evaluate these names at
 * their top level (band-fit.ts's `SECTION_REGIONS`, section-resize.ts's
 * `SECTION_ORDER`) and the sidebar's modules import one another in cycles: a
 * module that imports nothing is never in a cycle, so its names are always
 * defined when anything reads them.
 */
export const OPEN_SECTION_CLASS = "open-section";
export const BACKLOG_SECTION_CLASS = "backlog-section";
export const MERGED_SECTION_CLASS = "merged-section";
export const MERGE_QUEUE_SECTION_CLASS = "merge-queue-section";
