import { Alert, Button, Stack } from '@mantine/core';
import { IconAlertCircle, IconRefresh } from '@tabler/icons-react';
import { errorText } from './errorText';

// The red "could not be loaded" state of a page without data: one wording,
// the readable server message and always a way to try again. A failed
// refresh with data on screen uses the yellow banner of the page instead.
export function QueryError({ title, error, onRetry, retrying }: {
  title: string;
  error: unknown;
  onRetry: () => void;
  retrying?: boolean;
}) {
  return (
    <Alert icon={<IconAlertCircle size="1rem" />} title={title} color="red">
      <Stack gap="xs" align="flex-start">
        <span>{errorText(error)}</span>
        <Button size="xs" variant="default" leftSection={<IconRefresh size={14} />} loading={retrying} onClick={onRetry}>Retry</Button>
      </Stack>
    </Alert>
  );
}
