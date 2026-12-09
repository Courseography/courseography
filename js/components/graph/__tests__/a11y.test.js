import {
  getGraphA11yDescription,
  getGraphA11yName,
  getInfoBoxA11yLabel,
  getNodeA11yDescription,
  getNodeA11yLabel,
  GRAPH_A11Y_TEXT,
} from "../a11y"

describe("getNodeA11yLabel", () => {
  it("uses a single line of text as is", () => {
    expect(getNodeA11yLabel(["CSC236H1"])).toBe("CSC236H1")
  })

  it("joins text split over several lines", () => {
    expect(getNodeA11yLabel(["MAT224H1/", "MAT247H1"])).toBe("MAT224H1/MAT247H1")
    expect(getNodeA11yLabel(["CSC318/418/", "301/384"])).toBe("CSC318/418/301/384")
  })
})

describe("getNodeA11yDescription", () => {
  it.each([
    ["active", "Selected, all prerequisites satisfied"],
    ["overridden", "Selected, some prerequisites missing"],
    ["takeable", "Not selected, all prerequisites satisfied"],
    ["inactive", "Not selected, some prerequisites missing"],
  ])("describes the %s status", (status, description) => {
    expect(getNodeA11yDescription(status)).toBe(description)
  })
})

describe("getInfoBoxA11yLabel", () => {
  it("builds the label from the course's text", () => {
    expect(getInfoBoxA11yLabel("CSC236H1")).toBe("More information about CSC236H1")
  })
})

describe("getGraphA11yName", () => {
  it("names the graph after the displayed graph", () => {
    expect(getGraphA11yName("Computer Science")).toBe(
      "Computer Science prerequisite graph"
    )
  })

  it.each([null, undefined, ""])(
    "uses a default name when the graph name is %p",
    name => {
      expect(getGraphA11yName(name)).toBe(GRAPH_A11Y_TEXT.defaultGraphName)
    }
  )
})

describe("getGraphA11yDescription", () => {
  const arrows = GRAPH_A11Y_TEXT.graphDescriptionArrows

  it("gives the first two area labels as examples", () => {
    // The Computer Science graph's area labels, in render order
    const csLabels = [
      "Mathematics and Statistics",
      "Introductory Courses",
      "Theory of Computing",
      "Artificial Intelligence",
      "Software Engineering",
      "Computer Systems",
      "Human-Computer Interaction",
      "and Computer Graphics",
      "Scientific Computing",
    ]
    expect(getGraphA11yDescription(csLabels)).toBe(
      "Courses are shown as boxes, grouped into labelled areas, such as " +
        `Mathematics and Statistics, and Introductory Courses. ${arrows}`
    )
  })

  it("gives a single example when the graph has one area label", () => {
    expect(getGraphA11yDescription(["Theory of Computing"])).toBe(
      "Courses are shown as boxes, grouped into labelled areas, such as " +
        `Theory of Computing. ${arrows}`
    )
  })

  it.each([
    ["no area labels (e.g. the Statistics graph)", []],
    ["no argument", undefined],
    ["only blank labels", ["", "   "]],
  ])("leaves out the examples when there are %s", (_case, labels) => {
    expect(getGraphA11yDescription(labels)).toBe(
      `Courses are shown as boxes, grouped into labelled areas. ${arrows}`
    )
  })

  it("skips continuation lines of labels split over two lines", () => {
    expect(
      getGraphA11yDescription(["Human-Computer Interaction", "and Computer Graphics"])
    ).toBe(
      "Courses are shown as boxes, grouped into labelled areas, such as " +
        `Human-Computer Interaction. ${arrows}`
    )
  })

  it("keeps labels that start with a number", () => {
    expect(getGraphA11yDescription(["300-level Courses"])).toContain(
      "such as 300-level Courses."
    )
  })

  it("trims labels and skips duplicates", () => {
    expect(
      getGraphA11yDescription([
        " Theory of Computing ",
        "Theory of Computing",
        "Systems",
      ])
    ).toContain("such as Theory of Computing, and Systems.")
  })
})
