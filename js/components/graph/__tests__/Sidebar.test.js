import React from "react"
import { within, waitFor, cleanup, render, screen } from "@testing-library/react"
import Sidebar from "../Sidebar"
import TestSidebar from "./TestSidebar"
import TestContainer from "./TestContainer"
import { userEvent } from "@testing-library/user-event"

describe("Sidebar", () => {
  it("should match shallow snapshot", async () => {
    const sidebar = await TestSidebar.build()
    expect(sidebar).toMatchSnapshot()
  })

  it("Pressing on the sidebar button should open it", async () => {
    const user = userEvent.setup()
    const sidebar = await TestSidebar.build()
    expect(sidebar.getByTestId("test-toggle").classList.contains("collapsed")).toBe(
      true
    )
    expect(sidebar.getByTestId("test-toggle").classList.contains("expanded")).toBe(
      false
    )
    await user.click(sidebar.getByTestId("test-sidebar-button"))
    expect(sidebar.getByTestId("test-toggle").classList.contains("collapsed")).toBe(
      false
    )
    expect(sidebar.getByTestId("test-toggle").classList.contains("expanded")).toBe(true)
  })

  it("exposes the sidebar button's name and expanded state", async () => {
    const user = userEvent.setup()
    const sidebar = await TestSidebar.build()
    const button = sidebar.getByRole("button", { name: "Course sidebar" })
    expect(button.getAttribute("aria-expanded")).toBe("false")
    expect(button.getAttribute("aria-controls")).toBe("sidebar-dropdown")
    await user.click(button)
    expect(button.getAttribute("aria-expanded")).toBe("true")
  })

  it("opens the sidebar when Enter is pressed on the focused sidebar button", async () => {
    const user = userEvent.setup()
    const sidebar = await TestSidebar.build()
    sidebar.getByRole("button", { name: "Course sidebar" }).focus()
    await user.keyboard("{Enter}")
    expect(sidebar.getByTestId("test-toggle").classList.contains("expanded")).toBe(true)
  })

  it("Clicking a graph button should increase the FCE Count", async () => {
    const user = userEvent.setup()
    const container = await TestContainer.build()
    expect(container.getByText("FCE Count: 0.0")).toBeDefined()
    await user.click(container.getByTestId("aaa100"))
    expect(container.getByText("FCE Count: 0.5")).toBeDefined()
    await user.click(container.getByTestId("aaa101"))
    expect(container.getByText("FCE Count: 1.0")).toBeDefined()
    await user.click(container.getByTestId("aaa101"))
    expect(container.getByText("FCE Count: 0.5")).toBeDefined()
  })

  it("Should increment FCE count corretly for year and half year courses", async () => {
    const user = userEvent.setup()
    const container = await TestContainer.build()
    const aaa401h1 = container.getByTestId("aaa401h1")
    const aaa402h1 = container.getByTestId("aaa402h1")
    const aaa403y1 = container.getByTestId("aaa403y1")
    const aaa404y1 = container.getByTestId("aaa404y1")

    expect(container.getByText("FCE Count: 0.0")).toBeDefined()
    await user.click(aaa401h1)
    expect(container.getByText("FCE Count: 0.5")).toBeDefined()
    await user.click(aaa403y1)
    expect(container.getByText("FCE Count: 1.5")).toBeDefined()
    await user.click(aaa404y1)
    expect(container.getByText("FCE Count: 2.5")).toBeDefined()
    await user.click(aaa402h1)
    expect(container.getByText("FCE Count: 3.0")).toBeDefined()
  })

  it("Should decrement FCE count correctly for year and half year courses", async () => {
    const user = userEvent.setup()
    const container = await TestContainer.build()
    const aaa401h1 = container.getByTestId("aaa401h1")
    const aaa403y1 = container.getByTestId("aaa403y1")

    await user.click(aaa401h1)
    await user.click(aaa403y1)

    await user.click(aaa401h1)
    expect(container.getByText("FCE Count: 1.0")).toBeDefined()
    await user.click(aaa403y1)
    expect(container.getByText("FCE Count: 0.0")).toBeDefined()
  })

  it("Refreshing the page should still count the number of credits correctly", async () => {
    const user = userEvent.setup()
    const container = await TestContainer.build()
    const aaa401h1 = container.getByTestId("aaa401h1")
    const aaa403y1 = container.getByTestId("aaa403y1")
    await user.click(aaa401h1)
    await user.click(aaa403y1)
    expect(container.getByText("FCE Count: 1.5")).toBeDefined()

    cleanup()

    const refreshedContainer = await TestContainer.build()
    expect(refreshedContainer.getByText("FCE Count: 1.5")).toBeDefined()
  })

  it("Clicking a graph button adds and removes the course to the Selected Courses", async () => {
    const user = userEvent.setup()
    const container = await TestContainer.build()
    await user.click(container.getByTestId("aaa100"))
    const sidebar = await TestSidebar.build()
    expect(sidebar.getByTestId("test AAA100")).toBeDefined()
    await user.click(container.getByTestId("aaa100"))
    expect(sidebar.queryByTestId("test AAA100")).toBeNull()
  })

  it("Clicking graph buttons add and remove the courses to the Selected Courses", async () => {
    const user = userEvent.setup()
    const container = await TestContainer.build()
    await user.click(container.getByTestId("aaa100"))
    await user.click(container.getByTestId("aaa303"))
    const sidebar = await TestSidebar.build()
    expect(sidebar.getByTestId("test AAA100")).toBeDefined()
    expect(sidebar.getByTestId("test AAA303")).toBeDefined()
    await user.click(container.getByTestId("aaa100"))
    await user.click(container.getByTestId("aaa303"))
    expect(sidebar.queryByTestId("test AAA100")).toBeNull()
    expect(sidebar.queryByTestId("test AAA303")).toBeNull()
  })

  it("Clicking the `x` button next to a selected course removes that course from the Selected Courses", async () => {
    const user = userEvent.setup()
    const container = await TestContainer.build()
    await user.click(container.getByTestId("aaa100"))
    const sidebar = await TestSidebar.build()
    expect(sidebar.getByTestId("test AAA100")).toBeDefined()

    const targetElement = within(sidebar.getByTestId("test AAA100")).getByText("X")
    await user.click(targetElement)
    expect(sidebar.queryByTestId("test AAA100")).toBeNull()
  })

  it("Clicking the `x` button for a 'composite` selected course removes that course from the Selected Courses", async () => {
    const user = userEvent.setup()
    const container = await TestContainer.build()
    await user.click(container.getByTestId("aaa100"))
    const sidebar = await TestSidebar.build()
    expect(sidebar.getByTestId("test AAA100")).toBeDefined()
    const targetElement = within(sidebar.getByTestId("test AAA100")).getByText("X")
    await user.click(targetElement)
    expect(sidebar.queryByTestId("test AAA100")).toBeNull()
  })

  it("Clicking the `x` buttons next to selected courses removes those courses from the Selected Courses", async () => {
    const user = userEvent.setup()
    const container = await TestContainer.build()
    await user.click(container.getByTestId("aaa100"))
    await user.click(container.getByTestId("aaa303"))
    const sidebar = await TestSidebar.build()
    expect(sidebar.getByTestId("test AAA100")).toBeDefined()
    expect(sidebar.getByTestId("test AAA303")).toBeDefined()
    let targetElement = within(sidebar.getByTestId("test AAA100")).getByText("X")
    await user.click(targetElement)
    expect(sidebar.queryByTestId("test AAA100")).toBeNull()
    targetElement = within(sidebar.getByTestId("test AAA303")).getByText("X")
    await user.click(targetElement)
    expect(sidebar.queryByTestId("test AAA303")).toBeNull()
  })

  it("Clicking on a course-link (amongst the Selected Courses) opens the corresponding course info modal ", async () => {
    const user = userEvent.setup()
    const container = await TestContainer.build()
    const sidebar = await TestSidebar.build()
    await user.click(container.getByTestId("aaa100")) // activates AAA100 as a "selected course"
    expect(sidebar.getByTestId("test AAA100")).toBeDefined()
    await user.click(within(sidebar.getByTestId("test AAA100")).getByText("AAA100")) // clicking the course text link
    await waitFor(() => {
      expect(container.queryByText(/AAA Thinking/)).toBeDefined()
    })
  })

  it("Clicking the reset selections clears the Selected Courses and resets FCE", async () => {
    const user = userEvent.setup()
    const container = await TestContainer.build()
    await user.click(container.getByTestId("aaa100"))
    await user.click(container.getByTestId("test-reset"))
    expect(container.getByText("FCE Count: 0.0")).toBeDefined()
    const sidebar = await TestSidebar.build()
    expect(sidebar.queryByTestId("test AAA100")).toBeNull()
  })

  it("Searching in the Search bar yields the correct result", async () => {
    const user = userEvent.setup()
    const sidebar = await TestSidebar.build()
    const input = sidebar.getByTestId("test-search-bar")
    await user.click(input)
    await user.tripleClick(input)
    await user.keyboard("AAA100")
    expect(input.value).toBe("AAA100")
  })

  it("Search bar dropdown is only rendered to DOM once an input is recognized", async () => {
    const user = userEvent.setup()
    const sidebar = await TestSidebar.build()
    expect(sidebar.queryByTestId("test-searchDropdown")).toBeNull()
    const input = sidebar.getByTestId("test-search-bar")
    await user.click(input)
    await user.tripleClick(input)
    await user.keyboard("AAA100")
    expect(input.value).toBe("AAA100")
    expect(sidebar.queryByTestId("test-searchDropdown")).toBeDefined()
  })

  // it('Clicking an item from the Search bar updates FCE count and adds it to the active courses', async () => {
  //   const sidebar = await TestSidebar.build();
  //   const input = sidebar.getByTestId('test-search-bar');
  //   fireEvent.change(input, { target: { value: 'AAA100' } });
  //   const container = await TestContainer.build();
  //   expect(container.getByText("FCE Count: 0.0")).toBeDefined();
  //   const liArr = sidebar.getAllByLabelText('test-li');
  //   expect(liArr[0].textContent).toBe('AAA100');
  //   fireEvent.click(liArr[0]);
  //   expect(container.getByText("FCE Count: 0.5")).toBeDefined();
  //   expect(sidebar.getByTestId("test aaa100")).toBeDefined();
  //   fireEvent.click(sidebar.getByTestId("test-search-AAA100"));
  //   expect(sidebar.queryByTestId("test aaa100")).toBeNull();
  //   expect(container.getByText("FCE Count: 0.0")).toBeDefined();
  // });
})

describe("Sidebar remove buttons", () => {
  const renderWithSelectedCourse = () => {
    const xClick = jest.fn()
    const courseClick = jest.fn()
    render(
      <Sidebar
        fceCount={0.5}
        activeCourses={new Set(["CSC108H1"])}
        courses={[["csc108h1", "CSC108H1"]]}
        xClick={xClick}
        courseClick={courseClick}
      />
    )
    return { xClick, courseClick }
  }

  it("names each remove button after its course", () => {
    renderWithSelectedCourse()
    expect(screen.getByRole("button", { name: "Remove CSC108H1" }).textContent).toBe(
      "X"
    )
  })

  it("removes the course when clicked, without also clicking the course", async () => {
    const user = userEvent.setup()
    const { xClick, courseClick } = renderWithSelectedCourse()
    await user.click(screen.getByRole("button", { name: "Remove CSC108H1" }))
    expect(xClick).toHaveBeenCalledTimes(1)
    expect(xClick).toHaveBeenCalledWith("csc108h1")
    expect(courseClick).not.toHaveBeenCalled()
  })

  it.each([
    ["Enter", "{Enter}"],
    ["Space", " "],
  ])(
    "removes the course when %s is pressed on the focused button",
    async (_keyName, key) => {
      const user = userEvent.setup()
      const { xClick, courseClick } = renderWithSelectedCourse()
      screen.getByRole("button", { name: "Remove CSC108H1" }).focus()
      await user.keyboard(key)
      expect(xClick).toHaveBeenCalledTimes(1)
      expect(xClick).toHaveBeenCalledWith("csc108h1")
      expect(courseClick).not.toHaveBeenCalled()
    }
  )
})

describe("Sidebar course buttons", () => {
  const renderSidebar = () => {
    const courseClick = jest.fn()
    const handledOn = []
    const sidebarItemClick = jest.fn(event => {
      handledOn.push(event.currentTarget)
    })
    render(
      <Sidebar
        fceCount={0.5}
        activeCourses={new Set(["CSC108H1"])}
        courses={[
          ["csc108h1", "CSC108H1"],
          ["csc148h1", "CSC148H1"],
        ]}
        courseClick={courseClick}
        sidebarItemClick={sidebarItemClick}
      />
    )
    return { courseClick, sidebarItemClick, handledOn }
  }

  const search = async (user, query) => {
    await user.type(screen.getByTestId("test-search-bar"), query)
  }

  it("names each selected course's button after the course's information", () => {
    renderSidebar()
    expect(
      screen.getByRole("button", { name: "More information about CSC108H1" })
        .textContent
    ).toBe("CSC108H1")
  })

  it("shows each selected course's full name when hovering over its button", () => {
    renderSidebar()
    expect(
      screen
        .getByRole("button", { name: "More information about CSC108H1" })
        .getAttribute("title")
    ).toBe("CSC108H1")
  })

  it.each([
    ["Enter", "{Enter}"],
    ["Space", " "],
  ])(
    "opens a selected course's information when %s is pressed on its button",
    async (_keyName, key) => {
      const user = userEvent.setup()
      const { courseClick } = renderSidebar()
      screen.getByRole("button", { name: "More information about CSC108H1" }).focus()
      await user.keyboard(key)
      expect(courseClick).toHaveBeenCalledTimes(1)
      expect(courseClick).toHaveBeenCalledWith("csc108h1")
    }
  )

  it("shows each search result as a button with whether its course is selected", async () => {
    const user = userEvent.setup()
    renderSidebar()
    await search(user, "CSC")
    expect(
      screen.getByRole("button", { name: "CSC108H1" }).getAttribute("aria-pressed")
    ).toBe("true")
    expect(
      screen.getByRole("button", { name: "CSC148H1" }).getAttribute("aria-pressed")
    ).toBe("false")
  })

  it.each([
    ["Enter", "{Enter}"],
    ["Space", " "],
  ])(
    "selects a search result when %s is pressed on its button",
    async (_keyName, key) => {
      const user = userEvent.setup()
      const { sidebarItemClick, handledOn } = renderSidebar()
      await search(user, "CSC148")
      screen.getByRole("button", { name: "CSC148H1" }).focus()
      await user.keyboard(key)
      expect(sidebarItemClick).toHaveBeenCalledTimes(1)
      expect(handledOn[0].tagName).toBe("LI")
      expect(handledOn[0].getAttribute("data-node-id")).toBe("csc148h1")
    }
  )
})
