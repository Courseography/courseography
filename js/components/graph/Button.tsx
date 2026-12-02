import React from "react"

interface ButtonProps {
  divId?: string
  mouseDown?: () => void
  onClick?: React.MouseEventHandler<HTMLButtonElement>
  mouseUp?: () => void
  onMouseEnter?: () => void
  onMouseLeave?: () => void
  disabled?: boolean
  ariaLabel?: string
  text?: string
  children?: React.ReactNode
}

export default function Button({
  divId,
  mouseDown,
  onClick,
  mouseUp,
  onMouseEnter,
  onMouseLeave,
  disabled,
  ariaLabel,
  text,
  children,
}: ButtonProps) {
  return (
    <button
      id={divId}
      className="graph-control-button"
      onMouseDown={mouseDown}
      onClick={onClick}
      onMouseUp={mouseUp}
      onMouseEnter={onMouseEnter}
      onMouseLeave={onMouseLeave}
      disabled={disabled}
      aria-label={ariaLabel}
    >
      {text}
      {children}
    </button>
  )
}
