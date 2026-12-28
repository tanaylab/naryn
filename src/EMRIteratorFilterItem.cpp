#include "EMRDb.h"
#include "EMRIdsIterator.h"
#include "EMRIteratorFilterItem.h"
#include "EMRTimesIterator.h"
#include "naryn.h"

const char *EMRIteratorFilterItem::OP_NAMES[NUM_OPS] = { "NONE", "OR", "AND" };

bool EMRIteratorFilterItem::is_passed_node(const EMRPoint &point)
{
    if (m_op == OR) {
        EMRTimeStamp::Hour hour = point.timestamp.hour();

        // Call is_passed only if point is greater or equal to child's jumpto. This is not only an optimization: a filter
        // with "not" has already moved its iterator to jumpto, and cannot tell whether an earlier point passes.
        // The id of a filter that has ended is -1, which is larger than any other id.
        if (((point.id > m_child[0]->m_jumpto.id ||
             (point.id == m_child[0]->m_jumpto.id && hour >= m_child[0]->m_jumpto.timestamp.hour())) && m_child[0]->is_passed(point)) ||
            ((point.id > m_child[1]->m_jumpto.id ||
             (point.id == m_child[1]->m_jumpto.id && hour >= m_child[1]->m_jumpto.timestamp.hour())) && m_child[1]->is_passed(point)))
            return true;

        m_jumpto = m_child[0]->m_jumpto < m_child[1]->m_jumpto ? m_child[0]->m_jumpto : m_child[1]->m_jumpto;
        return false;
    }

    if (m_op == AND) {
        bool passed[2] = { m_child[0]->is_passed(point), m_child[1]->is_passed(point) };

        if (passed[0] && passed[1])
            return true;

        if (passed[0])
            m_child[0]->m_jumpto.init(point.id, EMRTimeStamp(point.timestamp.hour(), (EMRTimeStamp::Refcount)-1));

        if (passed[1])
            m_child[1]->m_jumpto.init(point.id, EMRTimeStamp(point.timestamp.hour(), (EMRTimeStamp::Refcount)-1));

        int idx = m_child[0]->m_jumpto < m_child[1]->m_jumpto ? 1 : 0;

        while (1) {
            if (m_child[0]->m_jumpto == m_child[1]->m_jumpto || m_child[idx]->m_jumpto.id == (unsigned)-1 || m_child[1 - idx]->is_passed(m_child[idx]->m_jumpto)) {
                m_jumpto = m_child[idx]->m_jumpto;
                return false;
            }
            idx = 1 - idx;
        }
    }

    return false;
}

bool EMRIteratorFilterItem::is_passed_leaf(const EMRPoint &point)
{
    //        ITERATOR POINT
    //              *
    //              |        +sshift         +eshift
    //              ------------------------------
    //                          |                |
    //                          v                v
    //                          ******************
    //                           FILTER INTERVAL

    EMRTimeStamp::Hour point_hour = point.timestamp.hour();

    if (m_is_not) {
        if (m_true_upto.id > point.id || (m_true_upto.id == point.id && m_true_upto.timestamp.hour() > point_hour))
            return true;

        m_is_not = false;

        bool res = is_passed_leaf(point);

        if (res) {
            // the final answer is FALSE => set jumpto

            if (m_keepref)
                // if keepref is TRUE stay at the same time: other references with identical time might pass the filter
                m_jumpto.init(point.id, EMRTimeStamp(point_hour, (EMRTimeStamp::Refcount)-1));
            else {
                // if keepref is FALSE => find the next point that passes the filter, i.e. is_passed returns false when m_is_not is inversed.
                // Last is_passed returned true => we found P' within the filter interval. The filter interval of the point we seek should not
                // include P' (otherwise is_passed will again return true).
                // The first point which filter interval does not contain P' is at P+1-sshift
                // (it would be translated to a filter interval of [P+1, P+1-sshift+eshift])
                unsigned id = m_itr->point().id;

                while (1) {
                    int hour;

                    if (dynamic_cast<EMRTimesIterator *>(m_itr))
                        hour = ((EMRTimesIterator *)m_itr)->cur_interval().etime + 1 - m_sshift;
                    else
                        hour = (int)m_itr->point().timestamp.hour() + 1 - m_sshift;

                    if (hour > m_etime || dynamic_cast<EMRIdsIterator *>(m_itr)) {
                        unsigned id_idx = g_db->id2idx(id) + 1;
                        if (id_idx >= g_db->num_ids()) {
                            m_jumpto = EMRPoint();
                            break;
                        }
                        id = g_db->id(id_idx);
                        hour = m_stime;
                    }
                    if (!is_passed_leaf(EMRPoint(id, EMRTimeStamp(hour, (EMRTimeStamp::Refcount)-1)))) {
                        m_jumpto.init(id, EMRTimeStamp(hour, (EMRTimeStamp::Refcount)-1));
                        break;
                    }
                }
            }
        } else {
            m_true_upto = m_jumpto;
            m_jumpto = point;
        }

        m_is_not = true;
        return !res;
    }

    int sinterv = (int)point_hour + m_sshift;
    int einterv = (int)point_hour + m_eshift;

    auto is_ref_passed = [&]() {
        if (point.timestamp.refcount() == EMRTimeStamp::NA_REFCOUNT || m_refs[EMRTimeStamp::NA_REFCOUNT] || m_refs[point.timestamp.refcount()])
            return true;
        m_jumpto.init(point.id, EMRTimeStamp(point_hour, EMRTimeStamp::NA_REFCOUNT));
        return false;
    };

    if (m_refs.any() && m_refs_point.id == point.id && m_refs_point.timestamp.hour() == point_hour)
        return is_ref_passed();

    if (m_itr_started) {
        if (m_itr->isend())
            return filtered_end();
    } else {
        m_itr_started = true;

        if (m_etime + m_eshift < 0 || m_stime + m_sshift > (int)EMRTimeStamp::MAX_HOUR)
            return filtered_end();

        m_itr->begin();

        // current point exceeds filter interval
        if (!m_itr->isend() && (m_itr->point().id > point.id || (m_itr->point().id == point.id && (int)m_itr->point().timestamp.hour() > einterv)))
            return filtered_next();
    }

    // current point precedes filter interval => jump to the beginning of filter interval
    if (m_itr->point().id < point.id || (m_itr->point().id == point.id && (int)m_itr->point().timestamp.hour() < sinterv)) {
        if (!m_itr->next(EMRPoint(point.id, EMRTimeStamp(max(sinterv, 0), (EMRTimeStamp::Refcount)-1))))
            return filtered_end();
    }

    // current point exceeds filter interval
    if (m_itr->point().id > point.id || (int)m_itr->point().timestamp.hour() > einterv)
        return filtered_next();

    // now current point falls within the filter interval: need only to check that references match

    if (!m_keepref)
        return true;

    m_refs_point = m_itr->point();
    m_refs.reset();
    do
        m_refs.set(m_itr->point().timestamp.refcount());
    while (m_itr->next() && m_itr->point().id == point.id && m_itr->point().timestamp.hour() == point_hour);

    return is_ref_passed();
}

void EMRIteratorFilterItem::debug_print(int depth)
{
    if (is_leaf()) {
        vemsg("%*sNOT:     %d\n", depth * 2, "", m_is_not);
        vemsg("%*sSSHIFT:  %d\n", depth * 2, "", m_sshift);
        vemsg("%*sESHIFT:  %d\n", depth * 2, "", m_eshift);
        vemsg("%*sKEEPREF: %d\n", depth * 2, "", m_keepref);
        vemsg("%*s%s\n", depth * 2, "", m_itr->tostr().c_str());
    } else
        vemsg("%*s%s\n", depth * 2, "", OP_NAMES[m_op]);
}

