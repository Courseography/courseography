import type { NodeStatus } from "./graphState"

/**
 * Accessible names and descriptions for the graph's SVG, read out by screen readers.
 *
 * Names are set with `aria-label` rather than SVG `<title>` elements, because browsers
 * show a `<title>` as a hover tooltip over everything inside the element it labels.
 * Descriptions go in an SVG `<desc>`, which is automatically its parent's description.
 */
export const GRAPH_A11Y_TEXT = {
  /** Used when the graph has no name, e.g. on the Generate page */
  defaultGraphName: "Prerequisite graph",
  graphDescriptionAreas: "Courses are shown as boxes, grouped into labelled areas",
  graphDescriptionArrows:
    "Arrows point from each course to the courses that require it as a prerequisite.",
  regionsGroup: "Course areas",
  nodesGroup: "Courses",
  infoBoxLabelPrefix: "More information about",
  /** Descriptions of a course node's status, which the graph shows only visually */
  nodeStatusDescriptions: {
    active: "Selected, all prerequisites satisfied",
    overridden: "Selected, some prerequisites missing",
    takeable: "Not selected, all prerequisites satisfied",
    inactive: "Not selected, some prerequisites missing",
  },
  /** Descriptions of a hybrid node's status, based on the courses in its text */
  hybridStatusDescriptions: {
    active: "Course(s) selected",
    inactive: "Course(s) missing",
  },
} as const

/**
 * Returns the accessible name of the graph SVG, e.g. "Computer Science prerequisite graph".
 * @param graphName The name of the displayed graph, if any
 */
export function getGraphA11yName(graphName?: string | null): string {
  return graphName
    ? `${graphName} prerequisite graph`
    : GRAPH_A11Y_TEXT.defaultGraphName
}

/**
 * Returns the accessible name of a course or hybrid node: its text as shown on the
 * graph. A node's text can be split over several lines, e.g. "MAT224H1/" and
 * "MAT247H1", so the lines are joined back together.
 * @param textLines The lines of text shown on the node, in order
 */
export function getNodeA11yLabel(textLines: string[]): string {
  return textLines.join("")
}

/**
 * Returns the accessible name of a course's Info button, e.g. "More information about
 * CSC236H1".
 * @param courseLabel The course's text as shown on its node
 */
export function getInfoBoxA11yLabel(courseLabel: string): string {
  return `${GRAPH_A11Y_TEXT.infoBoxLabelPrefix} ${courseLabel}`
}

/**
 * Returns the accessible description of a course node's status, e.g. "Selected, some
 * prerequisites missing".
 * @param status The course's status, as computed from its selection and prerequisites
 */
export function getNodeA11yDescription(status: NodeStatus): string {
  return GRAPH_A11Y_TEXT.nodeStatusDescriptions[status]
}

/**
 * Returns the accessible description of a hybrid node's status, e.g. "Course(s) missing".
 * A hybrid node is active when the courses in its text are selected.
 * @param status The hybrid node's status, as computed from the selected courses
 */
export function getHybridA11yDescription(status: NodeStatus): string {
  return status === "active"
    ? GRAPH_A11Y_TEXT.hybridStatusDescriptions.active
    : GRAPH_A11Y_TEXT.hybridStatusDescriptions.inactive
}

/** Number of area names given as examples in the graph's description */
const MAX_EXAMPLE_AREAS = 2

/**
 * Returns the accessible description of the graph SVG. When the graph has area labels,
 * the first couple are given as examples, e.g. "…grouped into labelled areas, such as
 * Mathematics and Statistics, and Introductory Courses. Arrows point…".
 * @param areaLabels The text of the graph's area labels, in the order they're rendered
 */
export function getGraphA11yDescription(areaLabels: string[] = []): string {
  const examples = [
    ...new Set(
      areaLabels
        .map(label => label.trim())
        // Skip empty labels and continuation lines of a label split over two lines,
        // e.g. "and Computer Graphics" after "Human-Computer Interaction"
        .filter(label => label !== "" && !/^\p{Ll}/u.test(label))
    ),
  ].slice(0, MAX_EXAMPLE_AREAS)

  // A comma before "and" keeps area names that contain "and" apart when read aloud
  const areas =
    examples.length > 0
      ? `${GRAPH_A11Y_TEXT.graphDescriptionAreas}, such as ${examples.join(", and ")}.`
      : `${GRAPH_A11Y_TEXT.graphDescriptionAreas}.`

  return `${areas} ${GRAPH_A11Y_TEXT.graphDescriptionArrows}`
}
