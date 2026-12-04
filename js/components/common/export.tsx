import React, { useEffect, useImperativeHandle, useState } from "react"
import ReactModal from "react-modal"
import type { SelectedLecture } from "../grid/types"

if (document.getElementById("nav-export")) {
  ReactModal.setAppElement("#nav-export")
}

export interface ExportModalHandle {
  getImage: () => void
}

interface ExportModalProps {
  page?: string
  session?: string
  context?: string
  open?: boolean
  onRequestClose?: () => void
  ref?: React.Ref<ExportModalHandle>
}

export function ExportModal({
  page,
  session,
  open,
  onRequestClose,
  ref,
}: ExportModalProps) {
  const [data, setData] = useState("")
  const [error, setError] = useState("")
  const [calendarError, setCalendarError] = useState("")
  const [pdfError, setPdfError] = useState("")
  const [otherSession, setOtherSession] = useState("Spring")
  const [imageSession, setImageSession] = useState("")

  const getGraphImage = () => {
    const necessaryLS: Record<string, string | null> = {}
    for (const elem in localStorage) {
      if (!Object.prototype.hasOwnProperty.call(localStorage, elem)) {
        continue
      }

      if (
        elem.substring(0, 3).match(/^[a-zA-Z]+$/) &&
        elem.substring(3, 6).match(/^\d+$/)
      ) {
        if (document.getElementById(elem)) {
          necessaryLS[elem] = localStorage.getItem(elem)
        }
      } else {
        necessaryLS[elem] = localStorage.getItem(elem)
      }
    }

    const JsonLocalStorageObj = JSON.stringify(necessaryLS)
    $.ajax({
      url: "/image",
      data: { JsonLocalStorageObj: JsonLocalStorageObj },
      success: function (data: string) {
        setData("data:image/png;base64," + data)
        setError("")
      },
      error: function () {
        setData("")
        setError("The graph image could not be generated. Please try again.")
      },
    })
  }

  const getGridImage = (session: string) => {
    const formattedSession = session.charAt(0).toUpperCase() + session.slice(1)
    const allCourses: SelectedLecture[] =
      JSON.parse(localStorage.getItem("selectedLectures") ?? "null") || []
    const courseData = allCourses.map(
      data => `${data.courseCode.split(" ")[0]}-${data.lectureCode}-${data.session}`
    )
    $.ajax({
      url: "/timetable-image",
      data: { session: formattedSession, courses: courseData.join("_") },
      success: function (data: string) {
        setData("data:image/png;base64," + data)
        setError("")
        setImageSession(formattedSession)
        setOtherSession(formattedSession === "Fall" ? "Spring" : "Fall")
      },
      error: function () {
        setData("")
        setError("The timetable image could not be generated. Please try again.")
      },
    })
  }

  const toggleSession = () => {
    getGridImage(otherSession)
  }

  const getImage = () => {
    if (page === "graph") {
      getGraphImage()
    } else {
      // `session` is expected to always be provided on this code path.
      getGridImage(session!)
    }
  }

  useImperativeHandle(ref, () => ({ getImage }))

  // Fetch a fresh image each time the modal is opened
  useEffect(() => {
    if (open) {
      setCalendarError("")
      setPdfError("")
      getImage()
    }
  }, [open])

  if (page === "graph") {
    return (
      <ReactModal
        className="modal-class"
        overlayClassName="overlay"
        isOpen={open ?? false}
        onRequestClose={onRequestClose}
      >
        <GraphImage
          data={data}
          error={error}
          pdfError={pdfError}
          setPdfError={setPdfError}
        />
      </ReactModal>
    )
  } else {
    return (
      <ReactModal
        className="modal-class"
        overlayClassName="overlay"
        isOpen={open ?? false}
        onRequestClose={onRequestClose}
      >
        <GridImage
          data={data}
          session={imageSession}
          error={error}
          calendarError={calendarError}
          setCalendarError={setCalendarError}
          pdfError={pdfError}
          setPdfError={setPdfError}
          toggleSession={toggleSession}
        />
      </ReactModal>
    )
  }
}

function getCalendar(setCalendarError: (error: string) => void) {
  const allCourses: SelectedLecture[] =
    JSON.parse(localStorage.getItem("selectedLectures") ?? "null") || []
  const courseData = allCourses.map(
    data => `${data.courseCode.split(" ")[0]}-${data.lectureCode}-${data.session}`
  )
  $.ajax({
    type: "post",
    url: "/calendar",
    data: { courses: courseData.join("_") },
    success: function (data: string) {
      const dataURI = "data:text/calendar;charset=utf8," + escape(data)
      const downloadLink = document.createElement("a")
      downloadLink.href = dataURI
      downloadLink.download = "timetable.ics"
      document.body.appendChild(downloadLink)
      downloadLink.click()
      document.body.removeChild(downloadLink)
      setCalendarError("")
    },
    error: function () {
      setCalendarError("The calendar file could not be generated. Please try again.")
    },
  })
}

function getPDF(setPdfError: (error: string) => void) {
  const necessaryLS: Record<string, string | null> = {}
  for (const elem in localStorage) {
    if (!Object.prototype.hasOwnProperty.call(localStorage, elem)) {
      continue
    }

    if (
      elem.substring(0, 3).match(/^[a-zA-Z]+$/) &&
      elem.substring(3, 6).match(/^\d+$/)
    ) {
      if (document.getElementById(elem)) {
        necessaryLS[elem] = localStorage.getItem(elem)
      }
    } else {
      necessaryLS[elem] = localStorage.getItem(elem)
    }
  }

  const allCourses: SelectedLecture[] =
    JSON.parse(localStorage.getItem("selectedLectures") ?? "null") || []
  const courseData = allCourses.map(
    data => `${data.courseCode.split(" ")[0]}-${data.lectureCode}-${data.session}`
  )

  $.ajax({
    url: "/timetable-pdf",
    data: {
      courses: courseData.join("_"),
      JsonLocalStorageObj: JSON.stringify(necessaryLS),
    },
    success: function (data: string) {
      const dataURI = "data:application/pdf;base64," + data
      const downloadLink = document.createElement("a")
      downloadLink.href = dataURI
      downloadLink.download = "timetable.pdf"
      document.body.appendChild(downloadLink)
      downloadLink.click()
      document.body.removeChild(downloadLink)
      setPdfError("")
    },
    error: function () {
      setPdfError("The PDF could not be generated. Please try again.")
    },
  })
}

interface ExportErrorProps {
  error: string
}

function ExportError({ error }: ExportErrorProps) {
  if (!error) {
    return null
  }
  return (
    <p className="export-error" role="alert">
      {error}
    </p>
  )
}

interface GraphImageProps {
  data: string
  error: string
  pdfError: string
  setPdfError: (error: string) => void
}

function GraphImage({ data, error, pdfError, setPdfError }: GraphImageProps) {
  return (
    <div>
      <div className="modal-header">Export</div>
      <div className="modal-body">
        <a onClick={() => getPDF(setPdfError)} href="#">
          Download PDF
        </a>
        <ExportError error={pdfError} />
        <ExportError error={error} />
        <div>
          {data && (
            <img id="post-image" src={data} alt="Exported image of your course graph" />
          )}
        </div>
      </div>
    </div>
  )
}

interface GridImageProps {
  data: string
  session: string
  error: string
  calendarError: string
  setCalendarError: (error: string) => void
  pdfError: string
  setPdfError: (error: string) => void
  toggleSession: () => void
}

function GridImage({
  data,
  session,
  error,
  calendarError,
  setCalendarError,
  pdfError,
  setPdfError,
  toggleSession,
}: GridImageProps) {
  return (
    <div>
      <div className="modal-header">Export</div>
      <div className="modal-body">
        <a onClick={() => getCalendar(setCalendarError)} href="#">
          Download timetable as ICS
        </a>
        <br />
        <ExportError error={calendarError} />
        <a onClick={() => getPDF(setPdfError)} href="#">
          Download PDF
        </a>
        <ExportError error={pdfError} />
        <ExportError error={error} />
        <div>
          {data && (
            <img
              id="post-image"
              src={data}
              alt={`Exported image of your ${session} timetable`}
            />
          )}
        </div>
        <button
          type="button"
          className="btn btn-primary"
          id="switch-session-button"
          onClick={toggleSession}
        >
          Switch Sessions
        </button>
      </div>
    </div>
  )
}
