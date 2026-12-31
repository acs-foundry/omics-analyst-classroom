export function ErrorBox({ error }: { error: string | null }) {
  if (!error) return null;
  return (
    <div role="alert" className="mt-3 rounded-xl border border-bad/40 bg-bad/10 px-3 py-2 text-sm text-bad">
      {error}
    </div>
  );
}

export function Help({ children }: { children: React.ReactNode }) {
  return <p className="mb-4 rounded-xl border border-line bg-elevated/60 px-3 py-2 text-sm text-muted">{children}</p>;
}
