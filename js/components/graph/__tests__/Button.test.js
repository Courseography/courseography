import React from "react"
import Button from "../Button"
import { render, screen, act } from "@testing-library/react"
import userEvent from "@testing-library/user-event"

describe("Button", () => {
  it("should match snapshot", async () => {
    const buttonText = "Reset"
    const buttonProps = {
      divId: "reset-button",
      text: buttonText,
      disabled: true,
    }
    await act(async () => render(<Button {...buttonProps} />))
    const buttonElement = screen.getByText(buttonText)
    expect(buttonElement).toMatchSnapshot()
  })

  it("uses ariaLabel as the button's accessible name", () => {
    render(<Button ariaLabel="Zoom in" />)
    expect(screen.getByRole("button", { name: "Zoom in" })).not.toBeNull()
  })

  it("calls onClick when clicked with the mouse", async () => {
    const user = userEvent.setup()
    const onClick = jest.fn()
    render(<Button text="Go" onClick={onClick} />)
    await user.click(screen.getByRole("button", { name: "Go" }))
    expect(onClick).toHaveBeenCalledTimes(1)
  })

  it.each(["{Enter}", " "])(
    "calls onClick when %s is pressed on the focused button",
    async key => {
      const user = userEvent.setup()
      const onClick = jest.fn()
      render(<Button text="Go" onClick={onClick} />)
      screen.getByRole("button", { name: "Go" }).focus()
      await user.keyboard(key)
      expect(onClick).toHaveBeenCalledTimes(1)
    }
  )
})
