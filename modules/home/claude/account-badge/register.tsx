import type { Register } from 'claude-code'

export const register: Register = on => {
  on('ui.render', { component: 'SessionMode' }, async ($, e, next) => {
    const { Box, Text } = $.ui.resolve(e)

    return (
      <Box gap={1}>
        {await next(e)}
        <Text bold color="black" backgroundColor="@color@">
          {' @label@ '}
        </Text>
      </Box>
    )
  })
}
