import { useRef, useState, type ChangeEvent, type FormEvent } from "react";
import { router } from "@inertiajs/react";
import type { AttachmentDto } from "../generated/types.ts";
import type { PostId } from "../generated/scalars.ts";
import { useErrorBag, useTopLevelErrors } from "../lib/pageHelpers.ts";

export interface AttachmentPanelProps {
  postId: PostId;
  attachments: AttachmentDto[];
  uploadUrl: string;
}

function formatByteSize(size: bigint): string {
  return `${String(size)} bytes`;
}

export function AttachmentPanel({
  postId,
  attachments,
  uploadUrl,
}: AttachmentPanelProps) {
  void postId;
  const [selectedFile, setSelectedFile] = useState<File | null>(null);
  const [visibility, setVisibility] = useState<"team" | "private">("team");
  const [uploading, setUploading] = useState(false);
  const fileInputRef = useRef<HTMLInputElement | null>(null);

  const bagErrors = useErrorBag("attachmentUpload");
  const topErrors = useTopLevelErrors();
  const fileError = bagErrors.file ?? topErrors.file;
  const visibilityError = bagErrors.visibility ?? topErrors.visibility;

  function onFileChange(event: ChangeEvent<HTMLInputElement>) {
    setSelectedFile(event.target.files?.[0] ?? null);
  }

  function submitUpload(event: FormEvent) {
    event.preventDefault();
    const formData = new FormData();
    if (selectedFile) {
      formData.append("file", selectedFile);
    }
    formData.append("visibility", visibility);
    setUploading(true);
    router.post(uploadUrl, formData, {
      forceFormData: true,
      errorBag: "attachmentUpload",
      preserveScroll: true,
      onSuccess: () => {
        setSelectedFile(null);
        if (fileInputRef.current) {
          fileInputRef.current.value = "";
        }
      },
      onFinish: () => {
        setUploading(false);
      },
    });
  }

  function deleteAttachment(att: AttachmentDto) {
    router.delete(att.delete_url, {
      preserveScroll: true,
    });
  }

  return (
    <section className="cm-card" data-testid="attachments-panel">
      <h2>Attachments</h2>

      <form onSubmit={submitUpload} data-testid="attachment-upload-form" noValidate>
        <div className="cm-field">
          <label htmlFor="attachment-file" className="cm-label">
            Upload file (PDF, PNG, JPEG, WebP, or UTF-8 text)
          </label>
          <input
            ref={fileInputRef}
            id="attachment-file"
            data-testid="input-attachment-file"
            type="file"
            className="cm-input"
            onChange={onFileChange}
          />
          {fileError && (
            <p role="alert" className="cm-field-errors" data-testid="error-attachment-file">
              {fileError}
            </p>
          )}
        </div>

        <div className="cm-field">
          <label htmlFor="attachment-visibility" className="cm-label">
            Visibility
          </label>
          <select
            id="attachment-visibility"
            value={visibility}
            onChange={(ev) => setVisibility(ev.target.value as "team" | "private")}
            data-testid="input-attachment-visibility"
            className="cm-input"
          >
            <option value="team">Team</option>
            <option value="private">Private</option>
          </select>
          {visibilityError && (
            <p role="alert" className="cm-field-errors" data-testid="error-attachment-visibility">
              {visibilityError}
            </p>
          )}
        </div>

        <div className="cm-actions">
          <button
            type="submit"
            className="cm-btn cm-btn-primary"
            disabled={uploading}
            data-testid="submit-attachment"
          >
            Upload attachment
          </button>
        </div>
      </form>

      {attachments.length === 0 ? (
        <p className="cm-post-meta" data-testid="attachments-empty">
          No attachments yet.
        </p>
      ) : (
        <ul className="cm-post-list" data-testid="attachments-list">
          {attachments.map((att) => (
            <li key={att.id} className="cm-post-item" data-attachment-id={att.id}>
              <div>
                <strong>{att.original_filename}</strong>
                <div className="cm-post-meta">
                  {att.mime_type} | {formatByteSize(att.byte_size)} | {att.visibility.kind}
                </div>
              </div>
              <div className="cm-actions">
                <a
                  href={att.download_url}
                  className="cm-btn cm-btn-secondary"
                  data-testid="attachment-download"
                >
                  Download
                </a>
                <button
                  type="button"
                  className="cm-btn cm-btn-secondary"
                  data-testid="attachment-delete"
                  onClick={() => deleteAttachment(att)}
                >
                  Delete
                </button>
              </div>
            </li>
          ))}
        </ul>
      )}
    </section>
  );
}
