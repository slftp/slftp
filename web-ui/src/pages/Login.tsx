import React, { useState, type CSSProperties } from 'react';
import { useNavigate } from 'react-router-dom';
import {
  TextInput,
  Button,
  Card,
  Stack,
  Title,
  Text,
  Alert,
  Box,
  Group,
  Image,
  ThemeIcon,
} from '@mantine/core';
import {
  IconLock,
  IconLogin,
  IconKey,
  IconAlertCircle,
  IconShieldLock,
} from '@tabler/icons-react';
import { setApiToken } from '../api/client';
import { useIsFlat } from '../context/ThemeContext';

const Login: React.FC = () => {
  const [apiKey, setApiKey] = useState('');
  const [error, setError] = useState('');
  const [isLoading, setIsLoading] = useState(false);
  const navigate = useNavigate();
  const flat = useIsFlat();

  const handleSubmit = async (e: React.FormEvent) => {
    e.preventDefault();
    setIsLoading(true);

    if (!apiKey.trim()) {
      setError('Enter an API key');
      setIsLoading(false);
      return;
    }

    await new Promise(resolve => setTimeout(resolve, 500));
    setApiToken(apiKey);
    navigate('/');
  };

  // Flat themes: the plain sign-in with the slftp emblem as a medallion under
  // a soft light from above (--stage-light, index.css).
  if (flat) {
    return (
      <Box
        style={{
          minHeight: '100vh',
          display: 'flex',
          alignItems: 'center',
          justifyContent: 'center',
          padding: 24,
          background: 'radial-gradient(ellipse 60% 55% at 50% 0%, var(--stage-light), transparent 72%), var(--bg-page)',
        }}
      >
        <Stack gap="xl" w="100%" maw={380}>
          <Stack align="center" gap="md">
            <Image
              src="/slftp.png"
              alt="Soulless FTP"
              w={112}
              h={112}
              radius={999}
              fit="cover"
              style={{ boxShadow: '0 0 0 1px var(--border-strong), 0 0 0 6px var(--bg-page), 0 0 0 7px var(--border), var(--shadow-lg)' }}
            />
            <Title order={3} ta="center" style={{ color: 'var(--text-primary)' }}>
              Soulless FTP
            </Title>
          </Stack>

          <Card padding="xl" radius="lg">
            <form onSubmit={handleSubmit}>
              <Stack gap="lg">
                <Text size="sm" c="dimmed" ta="center">
                  Sign in with your API key.
                </Text>

                {error && (
                  <Alert icon={<IconAlertCircle size={16} />} color="red" variant="light" radius="md">
                    {error}
                  </Alert>
                )}

                <TextInput
                  label="API key"
                  type="password"
                  value={apiKey}
                  onChange={(e) => {
                    setApiKey(e.target.value);
                    setError('');
                  }}
                  leftSection={<IconKey size={16} stroke={1.5} />}
                  size="md"
                  radius="md"
                  autoComplete="current-password"
                />

                <Button
                  type="submit"
                  size="md"
                  radius="md"
                  loading={isLoading}
                  leftSection={<IconLogin size={18} stroke={1.5} />}
                  fullWidth
                >
                  Sign in
                </Button>

                <Text size="xs" c="dimmed" ta="center">
                  The key is in <Text span ff="monospace" size="xs" c="var(--text-secondary)">slftp.ini</Text> under the <Text span ff="monospace" size="xs" c="var(--text-secondary)">[api]</Text> section.
                </Text>
              </Stack>
            </form>
          </Card>
        </Stack>
      </Box>
    );
  }

  // Vision: glass card on the animated background.
  const bgGradient = 'linear-gradient(135deg, #0f1729 0%, #1e293b 50%, #1e3a8a 100%)';
  const orbGradient1 = 'radial-gradient(circle, rgba(67, 24, 255, 0.2) 0%, transparent 60%)';
  const orbGradient2 = 'radial-gradient(circle, rgba(0, 212, 255, 0.15) 0%, transparent 60%)';
  const cardBg = 'linear-gradient(127.09deg, rgba(30, 41, 59, 0.95) 19.41%, rgba(40, 49, 71, 0.9) 76.65%)';
  const cardShadow = '0 24px 64px rgba(0, 0, 0, 0.5), 0 0 80px rgba(67, 24, 255, 0.15)';
  const primaryGradient = 'linear-gradient(135deg, #4318ff 0%, #868cff 100%)';
  const primaryGlow = '0 8px 32px rgba(67, 24, 255, 0.5)';
  const primaryGlowHover = '0 12px 32px rgba(67, 24, 255, 0.6)';
  const accentColor = '#868cff';
  const accentColor2 = '#00d4ff';

  return (
    <Box
      style={{
        minHeight: '100vh',
        display: 'flex',
        alignItems: 'center',
        justifyContent: 'center',
        background: bgGradient,
        position: 'relative',
        overflow: 'hidden',
      }}
    >
      {/* Animated Background Elements */}
      <Box
        style={{
          position: 'absolute',
          top: '-20%',
          left: '-10%',
          width: '50%',
          height: '50%',
          background: orbGradient1,
          borderRadius: '50%',
          filter: 'blur(80px)',
        }}
        className="vision-login-orb"
      />
      <Box
        style={{
          position: 'absolute',
          bottom: '-20%',
          right: '-10%',
          width: '50%',
          height: '50%',
          background: orbGradient2,
          borderRadius: '50%',
          filter: 'blur(80px)',
        }}
        className="vision-login-orb is-reverse"
      />
      <Box
        style={{
          position: 'absolute',
          top: '50%',
          left: '50%',
          transform: 'translate(-50%, -50%)',
          width: '80%',
          height: '80%',
          background: 'radial-gradient(ellipse at center, rgba(5, 21, 63, 0.5) 0%, transparent 70%)',
          filter: 'blur(60px)',
        }}
      />

      {/* Grid Pattern Overlay */}
      <Box
        style={{
          position: 'absolute',
          inset: 0,
          backgroundImage: `
            linear-gradient(rgba(255, 255, 255, 0.02) 1px, transparent 1px),
            linear-gradient(90deg, rgba(255, 255, 255, 0.02) 1px, transparent 1px)
          `,
          backgroundSize: '60px 60px',
          pointerEvents: 'none',
        }}
      />

      <Card
        padding="xl"
        radius="xl"
        className="vision-login-card"
        style={{
          width: '100%',
          maxWidth: '420px',
          background: cardBg,
          backdropFilter: 'blur(20px)',
          border: '1px solid rgba(255, 255, 255, 0.1)',
          boxShadow: cardShadow,
          position: 'relative',
          zIndex: 1,
        }}
      >
        <form onSubmit={handleSubmit}>
          <Stack gap="lg">
            {/* Logo & Title */}
            <Stack align="center" gap="md">
              <Image
                src="/slftp.png"
                alt="Soulless FTP"
                w={88}
                h={88}
                radius="xl"
                className="vision-login-emblem"
                style={{ boxShadow: primaryGlow }}
              />

              <Box ta="center">
                <Title
                  order={3}
                  style={{
                    background: 'linear-gradient(135deg, #fff 0%, #a0aec0 100%)',
                    WebkitBackgroundClip: 'text',
                    WebkitTextFillColor: 'transparent',
                    marginBottom: '4px',
                  }}
                >
                  Welcome Back
                </Title>
                <Text size="sm" c="dimmed">
                  Sign in to access your dashboard
                </Text>
              </Box>
            </Stack>

            {/* Error Alert */}
            {error && (
              <Alert
                icon={<IconAlertCircle size="1rem" />}
                color="red"
                radius="md"
                variant="light"
                styles={{
                  root: {
                    background: 'rgba(255, 77, 77, 0.1)',
                    border: '1px solid rgba(255, 77, 77, 0.3)',
                  },
                }}
              >
                {error}
              </Alert>
            )}

            {/* API Key Input */}
            <TextInput
              label="API Key"
              placeholder="Enter your API key"
              type="password"
              value={apiKey}
              onChange={(e) => {
                setApiKey(e.target.value);
                setError('');
              }}
              leftSection={<IconShieldLock size="1rem" color="#718096" />}
              size="md"
              radius="md"
              styles={{
                label: {
                  color: '#a0aec0',
                  fontWeight: 600,
                  marginBottom: '8px',
                },
                input: {
                  background: 'rgba(6, 11, 40, 0.6)',
                  border: '1px solid rgba(255, 255, 255, 0.1)',
                  color: '#fff',
                },
              }}
            />

            {/* Login Button */}
            <Button
              type="submit"
              size="md"
              radius="md"
              loading={isLoading}
              leftSection={<IconLogin size="1.2rem" />}
              fullWidth
              className="hv-lift"
              style={{ '--hv-shadow': primaryGlowHover, '--hv-lift': 'translateY(-2px)' } as CSSProperties}
              styles={{
                root: {
                  background: primaryGradient,
                  boxShadow: primaryGlow,
                  transition: 'all 0.3s ease',
                },
              }}
            >
              Sign In
            </Button>

            {/* Info Box */}
            <Alert
              radius="md"
              styles={{
                root: {
                  background: 'rgba(0, 212, 255, 0.05)',
                  border: '1px solid rgba(0, 212, 255, 0.2)',
                },
              }}
            >
              <Group gap="xs">
                <ThemeIcon
                  size="sm"
                  radius="sm"
                  style={{
                    background: 'rgba(0, 212, 255, 0.2)',
                  }}
                >
                  <IconLock size="0.8rem" color={accentColor2} />
                </ThemeIcon>
                <Text size="xs" c="dimmed" style={{ flex: 1 }}>
                  The API key can be found in your <Text span fw={600} c={accentColor}>slftp.ini</Text> configuration file under the [api] section.
                </Text>
              </Group>
            </Alert>
          </Stack>
        </form>
      </Card>
    </Box>
  );
};

export default Login;
