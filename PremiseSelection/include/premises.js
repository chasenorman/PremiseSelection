import * as React from 'react'
import { useRpcSession, InteractiveMessageData } from '@leanprover/infoview'

const h = React.createElement

export default function (props) {
    const rs = useRpcSession()
    const [premises, setPremises] = React.useState(null)
    const [status, setStatus] = React.useState('')
    const [progress, setProgress] = React.useState('')

    React.useEffect(() => {
        if (!props.task && !props.goals.length) return
        let stopped = false
        async function recvLoop() {
            const task = props.task ?? await rs.call('PremiseSelection.premisesAt', { ...props, goal: props.goals[0] })
            rs.call('PremiseSelection.getPremises', task)
                .then(p => stopped || setPremises(p), e => setStatus(String(e.message || e)))
            while (!stopped) {
                const msg = await rs.call('Canonical2.recv', props.pipe)
                if ('status' in msg) setStatus(msg.status)
                if ('progress' in msg) setProgress(msg.progress)
            }
        }
        recvLoop()
        return () => { stopped = true }
    }, [props.goals[0]?.mvarId])

    if (!props.task && !props.goals.length) return null

    if (premises === null) {
        return h('div', { style: { margin: '20px' } },
            h('div', null, status || 'Selecting premises…'),
            progress !== '' && h('div', { style: { height: '4px', marginTop: '8px',
                backgroundColor: 'rgba(128, 128, 128, 0.2)' } },
                h('div', { style: { width: `${progress}%`, height: '100%', backgroundColor: 'currentColor' } })))
    }

    return h('div', { style: { margin: '20px' } },
        premises.length === 0 && 'No premises.',
        premises.map((s, i) => h('div', { key: i },
            h(InteractiveMessageData, { msg: s.decl }),
            h('span', { style: { opacity: 0.5, marginLeft: '12px' } }, s.score.toFixed(2)))))
}
